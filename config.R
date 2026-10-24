APP_CONFIG <- list(
  app_title = "REALISE Product Workspace",
  app_version = "0.5.0",
  schema_version = "2.5.0",
  instrument_revision = "Scenario-specific control length, follow-up, encounters and total treatment duration (2026-10-23)",
  default_product_count = 3L,
  minimum_product_target = 3L,
  maximum_product_count = 5L,
  autosave_seconds = 30L,
  local_data_directory = "data",
  interview_directory = paste0(
    "C:/Users/fasci/Box/HIV Cure Research Preferences Study/",
    "REALISE_R01_Funded/Expert_Elicitation/Interview_files"
  ),
  interview_directory_envvar = "REALISE_INTERVIEW_DIR"
)
