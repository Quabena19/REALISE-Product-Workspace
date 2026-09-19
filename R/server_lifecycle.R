# Sourced into the server function: each browser session has its own state.
checkpoint <- function() {
  if (!is.null(isolate(restoring()))) return(FALSE)
  result <- tryCatch(write_autosave(isolate(current_session()),
                    file.path(machine_directory(), "recovery")), error = function(e) e)
  old <- isolate(recovery())
  if (inherits(result, "error")) {
    recovery(list(time = old$time, path = old$path, error = result$message))
    return(FALSE)
  }
  recovery(list(time = format_utc(), path = result, error = ""))
  TRUE
}

output$recovery_status <- renderUI({
  status <- recovery()
  if (!is.null(restoring())) return(div(class = "recovery-warning", "Restoring interview inputs; saving is paused."))
  if (nzchar(status$error)) return(div(class = "recovery-error", role = "alert",
    "RECOVERY SAVE FAILED: ", status$error, " Last success: ", status$time,
    ". Download the JSON before closing this window."))
  div(class = "recovery-ok", if (!is.null(final_record())) "FINAL — responses locked. " else "DRAFT. ",
      if (nzchar(status$time)) paste("Local recovery saved", status$time) else "Local recovery starts after a session code is entered.")
})
outputOptions(output, "recovery_status", suspendWhenHidden = FALSE)
output$identity_summary <- renderUI({
  m <- identity()
  tagList(p(strong("Session UUID: "), tags$code(m$session_uuid)),
          p("Last saved revision: ", m$save_revision, ". Use one operator per interview; never edit the same JSON concurrently."))
})
output$setup_status <- renderUI({
  settings()
  path <- configured_interview_directory()
  s <- interview_directory_status(path)
  div(class = paste("save-destination", s$status), strong(s$message),
      p("Local file write does not confirm cloud synchronization. Verify the saved revision in Box online."),
      p("Local recovery folder: ", tags$code(file.path(machine_directory(), "recovery"))))
})

observeEvent(input$choose_box, {
  if (.Platform$OS.type != "windows") {
    showNotification("Paste the full local folder path into the field.", type = "message"); return()
  }
  selected <- utils::choose.dir(default = input$box_directory %||% "", caption = "Select Interview_files")
  if (!is.na(selected)) updateTextInput(session, "box_directory", value = selected)
})
observeEvent(input$save_settings, {
  result <- tryCatch(save_machine_config(input$box_directory, clean_text(input$facilitator_initials)[1]),
                     error = function(e) e)
  if (inherits(result, "error")) showNotification(result$message, type = "error")
  else {
    settings(result)
    showNotification("Computer settings saved. Confirm that this is the correct shared study folder.", type = "message")
  }
})

refresh_recovery <- function() {
  paths <- list.files(file.path(machine_directory(), "recovery"),
                      pattern = "^recovery_.*\\.json$", full.names = TRUE, recursive = TRUE)
  paths <- paths[order(file.info(paths)$mtime, decreasing = TRUE)]
  labels <- vapply(paths, function(path) {
    tryCatch({ d <- jsonlite::read_json(path); paste(d$metadata$session_code, d$metadata$last_updated_at_utc,
                paste0("r", d$metadata$save_revision), basename(dirname(path))) },
              error = function(e) paste("Unreadable —", basename(path)))
  }, character(1))
  recovery_paths(paths)
  updateSelectInput(session, "recovery_file", choices = c("Select a snapshot" = "", stats::setNames(paths, labels)))
}
observeEvent(input$refresh_recovery, refresh_recovery())
session$onFlushed(refresh_recovery, once = TRUE)

queue_resume <- function(path) {
  parsed <- tryCatch(read_interview(path), error = function(e) e)
  if (inherits(parsed, "error")) { showNotification(parsed$message, type = "error"); return() }
  pending_resume(parsed)
  showModal(modalDialog(title = "Resume this interview?",
    p("Code: ", parsed$data$metadata$session_code),
    p("The current screen will be saved as a local recovery snapshot first. The selected file is never overwritten."),
    if (parsed$legacy) p("v0.3 file: a UUID will be assigned; review all recovered fields before resaving."),
    if (parsed$was_final) p("This is a FINAL record. Reopening creates a draft revision; record the reason before saving."),
    footer = tagList(modalButton("Cancel"), actionButton("confirm_resume", "Resume as draft")), easyClose = FALSE))
}
observeEvent(input$resume_uploaded, {
  if (is.null(input$resume_json)) { showNotification("Select a JSON file first.", type = "warning"); return() }
  queue_resume(input$resume_json$datapath)
})
observeEvent(input$resume_local, {
  if (!input$recovery_file %in% recovery_paths()) { showNotification("Select a recovery snapshot.", type = "warning"); return() }
  queue_resume(input$recovery_file)
})

observeEvent(input$confirm_resume, {
  parsed <- pending_resume()
  req(parsed)
  if (!checkpoint()) { showNotification("Cannot preserve the current screen. Download its JSON first and resolve the recovery error.", type = "error"); return() }
  removeModal()
  values <- parsed$inputs
  values$facilitator_initials <- settings()$facilitator_id %||% ""
  restoring(values)
  final_record(NULL)
  session$sendCustomMessage("workspaceLock", FALSE)
  identity(parsed$identity)
  n_products(parsed$n_products)
  resumed_final(parsed$was_final)
  last_saved("")
  updateTextInput(session, "revision_reason", value = "")
  updateTextAreaInput(session, "finalization_note", value = "")
  updateCheckboxInput(session, "final_acknowledged", value = FALSE)
  specs <- input_specs()
  for (id in names(specs)) {
    value <- values[[id]]
    switch(specs[[id]]$type,
      numeric = updateNumericInput(session, id, value = value),
      date = updateDateInput(session, id, value = as.Date(value)),
      checkbox = updateCheckboxInput(session, id, value = value),
      group = {
        # Component choices update reactively after custom names are restored.
        if (!grepl("^product_components_", id)) updateCheckboxGroupInput(session, id, selected = value)
      },
      select = updateSelectInput(session, id, selected = value),
      radio = updateRadioButtons(session, id, selected = value),
      updateTextInput(session, id, value = value))
  }
  updateNavbarPage(session, "main_nav", selected = "start")
})

# Do not save a partly restored form. All expected values must return from the browser.
observe({
  target <- restoring()
  if (is.null(target)) return()
  actual <- capture_inputs(input)
  equal <- vapply(names(target), function(id) {
    a <- actual[[id]]; b <- target[[id]]
    if (input_specs()[[id]]$type == "group") return(setequal(a, b))
    isTRUE(all.equal(a, b, check.attributes = FALSE))
  }, logical(1))
  if (all(equal)) {
    restoring(NULL)
    showNotification("Interview restored as a draft. Confirm your facilitator ID and review the recovered responses.", type = "message")
  }
})

save_revision <- function(status) {
  if (!is.null(final_record())) { showNotification("This record is finalized. Resume its JSON to create a correction revision.", type = "warning"); return() }
  if (!is.null(restoring())) { showNotification("Wait for input restoration to finish.", type = "warning"); return() }
  if (isTRUE(resumed_final()) && !nonempty(input$revision_reason)) {
    showNotification("Enter the reason for revising the finalized interview on Start.", type = "error"); return()
  }
  # Local recovery remains useful even when Box is unavailable. Its failure is visible.
  checkpoint()
  result <- tryCatch({
    data <- prepare_revision(isolate(current_session()), status, input$finalization_note,
                              isTRUE(input$final_acknowledged))
    path <- save_interview_files(data)
    list(data = data, path = path)
  }, error = function(e) e)
  if (inherits(result, "error")) { showNotification(result$message, type = "error", duration = NULL); return() }
  m <- result$data$metadata
  updated <- isolate(identity())
  for (field in c("save_revision", "save_id", "parent_save_id", "assigned_session_code")) updated[[field]] <- m[[field]]
  identity(updated)
  last_saved(result$path)
  if (status == "final") {
    final_record(result$data)
    session$sendCustomMessage("workspaceLock", TRUE)
  }
  checkpoint()
  showNotification(paste(toupper(status), "revision", m$save_revision,
    "written: JSON, 11 CSV tables, validation report and completion manifest. Verify sync in Box online."), type = "message", duration = 12)
}
observeEvent(input$save_checkpoint, save_revision("draft"))
observeEvent(input$finalize_interview, save_revision("final"))
observe({
  invalidateLater(APP_CONFIG$autosave_seconds * 1000, session)
  if (nonempty(isolate(input$session_code)) && is.null(isolate(restoring()))) checkpoint()
})

observeEvent(input$new_interview, {
  showModal(modalDialog(title = "Start a new interview?",
    p("A local recovery copy will be saved, then all fields will reset and a new UUID will be created. Save to Box first if this interview is complete."),
    footer = tagList(modalButton("Cancel"), actionButton("confirm_new", "Save recovery and start new"))))
})
observeEvent(input$confirm_new, {
  if (checkpoint()) session$reload()
  else showNotification("Recovery failed. Download the current JSON before closing or resetting.", type = "error")
})

# Retain prior input for recovery, but clearly flag changes that affect applicability.
for (i in seq_len(APP_CONFIG$maximum_product_count)) local({
  id <- i
  previous <- NULL
  observeEvent(list(input[[paste0("product_outcome_", id)]], input[[paste0("product_priority_", id)]]), {
    now <- c(input[[paste0("product_outcome_", id)]], as.character(input[[paste0("product_priority_", id)]]))
    if (!is.null(previous) && nzchar(previous[1]) && !identical(now, previous) && is.null(isolate(restoring())))
      showNotification(paste0("Product ", id, " changed: prior entries are retained for review. Only fields applicable to the current outcome and priority are exported. Review Sections 4-6 before confirming."),
                       type = "warning", duration = NULL)
    previous <<- now
  }, ignoreInit = FALSE)
})
