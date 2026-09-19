verify_bundle <- function(directory) {
  marker <- file.path(directory, "COMPLETE.json")
  if (!file.exists(marker)) stop("Incomplete bundle: COMPLETE.json is missing.", call. = FALSE)
  manifest <- jsonlite::read_json(marker, simplifyVector = FALSE)
  paths <- names(manifest$files)
  if (length(paths) != 13L || !all(basename(paths) == paths) || !"session.json" %in% paths)
    stop("Invalid completion manifest.", call. = FALSE)
  if (!all(file.exists(file.path(directory, paths)))) stop("Bundle files are missing (or not yet synced).", call. = FALSE)
  expected <- vapply(manifest$files, as.character, character(1))
  actual <- unname(tools::md5sum(file.path(directory, paths)))
  if (!identical(unname(expected), actual)) stop("Bundle checksum mismatch (or sync still in progress).", call. = FALSE)
  invisible(TRUE)
}

# Never edits source interviews. Ambiguous finals require an explicit owner selection.
aggregate_interviews <- function(root, output, selections_file = NULL) {
  if (!dir.exists(root)) stop("The interview folder is unavailable.", call. = FALSE)
  if (dir.exists(output) && length(list.files(output, all.files = TRUE, no.. = TRUE)))
    stop("Choose a new/empty QC output folder; existing reports will not be overwritten.", call. = FALSE)
  files <- sort(list.files(root, pattern = "^session\\.json$", full.names = TRUE, recursive = TRUE))
  issues <- list(); records <- list(); inventory <- list()
  flag <- function(path, code, detail) {
    issues[[length(issues) + 1L]] <<- list(path = path, issue = code, detail = detail)
  }
  for (path in files) {
    item <- tryCatch({
      verify_bundle(dirname(path))
      parsed <- read_interview(path)
      if (parsed$legacy) stop("Legacy file requires review and resave in the current release.")
      data <- assemble_session_data(parsed$inputs, parsed$n_products,
                                    parsed$identity$session_started_at_utc, identity = parsed$identity)
      data$metadata <- parsed$data$metadata
      # Compare the canonical scientific record to the recovery snapshot before pooling.
      canonical <- canonical_to_inputs(parsed$data)
      rebuilt <- assemble_session_data(canonical, parsed$n_products, data$metadata$session_started_at_utc)
      if (!isTRUE(all.equal(data$products, rebuilt$products, check.attributes = FALSE)))
        stop("Canonical product record and recovery snapshot disagree.")
      data
    }, error = function(e) e)
    if (inherits(item, "error")) { flag(path, "unreadable_or_incomplete", item$message); next }
    m <- item$metadata
    v <- validate_session_data(item)
    inventory[[length(inventory) + 1L]] <- list(path = normalizePath(path, winslash = "/"),
      session_uuid = m$session_uuid, session_code = m$session_code, save_id = m$save_id,
      save_revision = m$save_revision, status = m$record_status, facilitator_id = m$facilitator_id,
      errors = v$error_count, warnings = v$warning_count)
    records[[path]] <- item
    if (v$error_count > 0L) flag(path, "validation_errors", paste(v$errors, collapse = " | "))
    if (v$warning_count > 0L) flag(path, "validation_warnings", paste(v$warnings, collapse = " | "))
    if (!identical(m$app_version, APP_CONFIG$app_version) ||
        !identical(m$instrument_version, APP_CONFIG$instrument_version) ||
        !identical(m$schema_version, APP_CONFIG$schema_version))
      flag(path, "unexpected_version", "App, instrument or schema differs from the current study release.")
  }
  inv <- bind_rows_base(inventory, c("path", "session_uuid", "session_code", "save_id", "save_revision",
                                    "status", "facilitator_id", "errors", "warnings"))
  selections <- if (!is.null(selections_file)) utils::read.csv(selections_file, colClasses = "character") else NULL
  if (!is.null(selections) && (!all(c("session_uuid", "save_id") %in% names(selections)) || anyDuplicated(selections$session_uuid)))
    stop("Selections must contain one session_uuid and save_id per session.", call. = FALSE)
  chosen <- character()
  for (id in unique(inv$session_uuid)) {
    rows <- inv[inv$session_uuid == id, , drop = FALSE]
    finals <- rows[rows$status == "final", , drop = FALSE]
    codes <- unique(rows$session_code)
    collision <- any(vapply(codes, function(code) length(unique(inv$session_uuid[inv$session_code == code])) > 1L, logical(1)))
    if (collision || length(codes) != 1L) {
      flag(rows$path[1], "identity_conflict", "Session code maps to multiple UUIDs or the UUID has multiple codes; resolve before pooling.")
      next
    }
    if (!nrow(finals)) { flag(rows$path[1], "draft_only", "No finalized revision."); next }
    if (anyDuplicated(rows$save_revision)) flag(rows$path[1], "revision_conflict", "Repeated revision number; possible parallel editing.")
    if (nrow(finals) > 1L) {
      requested <- if (!is.null(selections)) selections$save_id[selections$session_uuid == id] else character()
      flag(rows$path[1], "multiple_finals", "Owner must select the authoritative save_id; files are not automatically deduplicated.")
      if (length(requested) != 1L || sum(finals$save_id == requested) != 1L) next
      finals <- finals[finals$save_id == requested, , drop = FALSE]
    }
    if (any(rows$save_revision > finals$save_revision)) flag(finals$path, "newer_draft", "A later draft exists; review before analysis.")
    original_path <- names(records)[match(finals$save_id, vapply(records, function(d) d$metadata$save_id, character(1)))]
    m <- records[[original_path]]$metadata
    if (finals$errors > 0L || m$app_version != APP_CONFIG$app_version || m$instrument_version != APP_CONFIG$instrument_version) next
    chosen <- c(chosen, original_path)
  }
  dir.create(output, recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(inv, file.path(output, "inventory.csv"), row.names = FALSE, na = "")
  qc <- bind_rows_base(issues, c("path", "issue", "detail"))
  utils::write.csv(qc, file.path(output, "qc_issues.csv"), row.names = FALSE, na = "")
  pooled <- lapply(records[chosen], session_to_tables)
  if (length(pooled)) for (table in names(pooled[[1]])) {
    joined <- do.call(rbind, lapply(pooled, `[[`, table))
    utils::write.csv(joined, file.path(output, paste0("master_", table, ".csv")), row.names = FALSE, na = "", fileEncoding = "UTF-8")
  }
  utils::write.csv(inv[inv$save_id %in% vapply(records[chosen], function(d) d$metadata$save_id, character(1)), , drop = FALSE],
                   file.path(output, "included_records.csv"), row.names = FALSE)
  writeLines(c(paste("Interview files found:", length(files)), paste("Final sessions pooled:", length(chosen)),
               paste("QC issues:", nrow(qc)), "Review inventory.csv and qc_issues.csv before analysis."),
             file.path(output, "QC_SUMMARY.txt"))
  invisible(list(inventory = inv, issues = qc, included = chosen))
}
