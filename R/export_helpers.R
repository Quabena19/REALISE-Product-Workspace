configured_interview_directory <- function(config = APP_CONFIG) {
  envvar <- clean_text(config$interview_directory_envvar)[1]
  override <- if (nzchar(envvar)) Sys.getenv(envvar, unset = "") else ""
  selected <- if (nzchar(clean_text(override)[1])) {
    clean_text(override)[1]
  } else {
    clean_text(read_machine_config()$interview_directory %||% config$interview_directory)[1]
  }

  gsub("\\\\", "/", path.expand(selected))
}

interview_directory_status <- function(path) {
  path <- clean_text(path)[1]
  if (!nzchar(path)) {
    return(list(
      status = "unavailable",
      message = "No interview output directory is configured.",
      path = path
    ))
  }

  if (dir.exists(path)) {
    if (file.access(path, mode = 2L) == 0L) {
      return(list(
        status = "ready",
        message = "The interview folder is available and writable.",
        path = path
      ))
    }
    return(list(
      status = "unavailable",
      message = "The interview folder exists but is not writable.",
      path = path
    ))
  }

  parent <- dirname(path)
  if (dir.exists(parent) && file.access(parent, mode = 2L) == 0L) {
    return(list(
      status = "creatable",
      message = "The Interview_files folder will be created when the first interview is saved.",
      path = path
    ))
  }

  list(
    status = "unavailable",
    message = paste(
      "The WashU Box parent folder is unavailable.",
      "Confirm that Box is running and that the configured path is correct."
    ),
    path = path
  )
}

ensure_interview_directory <- function(path) {
  status <- interview_directory_status(path)
  if (identical(status$status, "unavailable")) {
    stop(status$message, " Configured path: ", status$path, call. = FALSE)
  }

  if (identical(status$status, "creatable")) {
    created <- dir.create(path, recursive = FALSE, showWarnings = FALSE)
    if (!isTRUE(created) && !dir.exists(path)) {
      stop("The interview output folder could not be created: ", path, call. = FALSE)
    }
  }

  normalized <- normalizePath(path, winslash = "/", mustWork = TRUE)
  if (file.access(normalized, mode = 2L) != 0L) {
    stop("The interview output folder is not writable: ", normalized, call. = FALSE)
  }
  normalized
}

write_session_json <- function(data, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  staged <- tempfile(".realise-write-", tmpdir = dirname(path), fileext = ".json")
  on.exit(if (file.exists(staged)) unlink(staged), add = TRUE)
  jsonlite::write_json(
    data,
    path = staged,
    auto_unbox = TRUE,
    pretty = TRUE,
    na = "null",
    null = "null",
    digits = NA
  )
  jsonlite::read_json(staged, simplifyVector = FALSE)
  # Fresh autosave/revision names require no overwrite. Settings use a recoverable backup.
  backup <- NULL
  if (file.exists(path)) {
    backup <- tempfile(".previous-", tmpdir = dirname(path))
    if (!file.rename(path, backup)) stop("Could not preserve the previous file: ", path, call. = FALSE)
  }
  if (!file.rename(staged, path)) {
    if (!is.null(backup)) file.rename(backup, path)
    stop("Could not commit JSON file: ", path, call. = FALSE)
  }
  if (!is.null(backup)) unlink(backup)
  invisible(normalizePath(path, winslash = "/", mustWork = TRUE))
}

write_session_tables <- function(data, directory) {
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  tables <- session_to_tables(data)

  for (table_name in names(tables)) {
    output_path <- file.path(directory, paste0(table_name, ".csv"))
    utils::write.csv(
      tables[[table_name]],
      file = output_path,
      row.names = FALSE,
      na = "",
      fileEncoding = "UTF-8"
    )
  }

  invisible(normalizePath(directory, winslash = "/", mustWork = TRUE))
}

write_validation_report <- function(validation, path) {
  lines <- c(
    paste0("Status: ", validation$status),
    paste0("Errors: ", validation$error_count),
    paste0("Warnings: ", validation$warning_count),
    "",
    "ERRORS",
    if (length(validation$errors) == 0L) "None" else paste0("- ", validation$errors),
    "",
    "WARNINGS",
    if (length(validation$warnings) == 0L) "None" else paste0("- ", validation$warnings)
  )
  writeLines(lines, con = path, useBytes = TRUE)
  invisible(path)
}

save_session_bundle <- function(data, root_directory, config = APP_CONFIG) {
  if (!valid_uuid(data$metadata$save_id)) data <- prepare_revision(data, "draft")
  session_stem <- safe_file_stem(data$metadata$session_code)
  session_root <- file.path(root_directory, paste0(session_stem, "_", data$metadata$session_uuid))
  if (!dir.exists(session_root)) dir.create(session_root, recursive = FALSE, showWarnings = FALSE)
  directory_stem <- paste0(sprintf("r%04d", data$metadata$save_revision), "_",
                           data$metadata$record_status, "_", data$metadata$save_id)
  session_directory <- file.path(session_root, directory_stem)
  created <- dir.create(session_directory, recursive = FALSE, showWarnings = FALSE)
  if (!isTRUE(created) || !dir.exists(session_directory)) {
    stop("The interview subfolder could not be created: ", session_directory, call. = FALSE)
  }

  # Incomplete bundles remain available for recovery and are rejected by aggregation.
  write_session_json(data, file.path(session_directory, "session.json"))
  write_session_tables(data, session_directory)
  write_validation_report(
    validate_session_data(data, config),
    file.path(session_directory, "validation_report.txt")
  )

  expected_files <- c(
    "session.json",
    paste0(names(session_to_tables(data)), ".csv"),
    "validation_report.txt"
  )
  missing_files <- expected_files[!file.exists(file.path(session_directory, expected_files))]
  if (length(missing_files) > 0L) {
    stop(
      "The interview save was incomplete. Missing files: ",
      paste(missing_files, collapse = ", "),
      call. = FALSE
    )
  }

  checksums <- as.list(unname(tools::md5sum(file.path(session_directory, expected_files))))
  names(checksums) <- expected_files
  write_session_json(list(save_id = data$metadata$save_id, files = checksums,
                          completed_at_utc = format_utc()), file.path(session_directory, "COMPLETE.json"))
  normalizePath(session_directory, winslash = "/", mustWork = TRUE)
}

save_interview_files <- function(data, config = APP_CONFIG, root_directory = NULL) {
  if (is.null(root_directory)) {
    root_directory <- configured_interview_directory(config)
  }
  root_directory <- ensure_interview_directory(root_directory)
  save_session_bundle(data, root_directory, config)
}

write_autosave <- function(data, root_directory, keep = APP_CONFIG$recovery_generations) {
  if (!valid_uuid(data$metadata$session_uuid)) stop("Invalid autosave session UUID.", call. = FALSE)
  directory <- file.path(root_directory, data$metadata$session_uuid)
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  path <- file.path(directory, paste0("recovery_", format(Sys.time(), "%Y%m%dT%H%M%OS6", tz = "UTC"),
                                     "_", uuid::UUIDgenerate(use.time = FALSE), ".json"))
  written <- write_session_json(data, path)
  snapshots <- list.files(directory, pattern = "^recovery_.*\\.json$", full.names = TRUE)
  snapshots <- snapshots[order(file.info(snapshots)$mtime, snapshots, decreasing = TRUE)]
  if (length(snapshots) > keep) unlink(snapshots[seq.int(keep + 1L, length(snapshots))])
  written
}

create_export_zip <- function(data, zipfile, config = APP_CONFIG) {
  export_directory <- tempfile(pattern = "realise_export_")
  dir.create(export_directory, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(export_directory, recursive = TRUE, force = TRUE), add = TRUE)

  write_session_json(data, file.path(export_directory, "session.json"))
  write_session_tables(data, export_directory)
  write_validation_report(
    validate_session_data(data, config),
    file.path(export_directory, "validation_report.txt")
  )

  files <- list.files(export_directory, full.names = FALSE)
  zip::zipr(zipfile = zipfile, files = files, root = export_directory)
  invisible(zipfile)
}
