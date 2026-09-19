source(file.path("R", "runtime.R"))
require_study_runtime()
for (file in c("config.R", file.path("R", c("constants.R", "helpers.R", "lifecycle.R",
               "data_model.R", "export_helpers.R", "aggregation.R")))) source(file)
args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 2L) stop(
  'Usage: Rscript aggregate_interviews.R "Box/Interview_files" "new_QC_output_folder" [selections.csv]',
  call. = FALSE)
result <- aggregate_interviews(args[1], args[2], if (length(args) >= 3L) args[3] else NULL)
message(length(result$included), " final sessions pooled; ", nrow(result$issues), " QC issues. Review the report before analysis.")
