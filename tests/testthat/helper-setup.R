project_root <- Sys.getenv("REALISE_PROJECT_ROOT", unset = "")
if (!nzchar(project_root)) {
  stop("REALISE_PROJECT_ROOT is not set. Run tests through tests/testthat.R.", call. = FALSE)
}

source(file.path(project_root, "config.R"), local = FALSE)
source(file.path(project_root, "R", "constants.R"), local = FALSE)
source(file.path(project_root, "R", "helpers.R"), local = FALSE)
source(file.path(project_root, "R", "lifecycle.R"), local = FALSE)
source(file.path(project_root, "R", "data_model.R"), local = FALSE)
source(file.path(project_root, "R", "export_helpers.R"), local = FALSE)
source(file.path(project_root, "R", "aggregation.R"), local = FALSE)

make_mock_input <- function() {
  list(
    session_code = "EXP-TEST-001",
    interview_date = as.Date("2026-09-16"),
    facilitator_initials = "IK",
    expertise_applies = c("hiv_cure_basic_science", "clinical_translational"),
    expertise_primary = "hiv_cure_basic_science",
    years_experience = 12,
    regions_worked = "Sub-Saharan Africa; North America",
    component_expertise = c("bnab", "therapeutic_vaccines"),
    missing_components = "no",
    product_label_1 = "Combination A",
    product_components_1 = c("A", "F"),
    product_outcome_1 = "R",
    product_availability_1 = "11-20",
    product_setting_1 = "B",
    product_priority_1 = TRUE,
    p1_assessment_point_value = 24,
    p1_assessment_point_unit = "months",
    p1_remission_success_type = "numeric",
    p1_remission_success_duration_value = 24,
    p1_remission_success_duration_unit = "months",
    p1_remission_threshold = "<50 copies/mL or below the assay limit of detection",
    product_label_2 = "Gene strategy",
    product_components_2 = "G",
    product_outcome_2 = "E",
    product_availability_2 = ">20",
    product_setting_2 = "H",
    product_priority_2 = TRUE,
    product_label_3 = "Immune combination",
    product_components_3 = c("F", "J"),
    product_outcome_3 = "B",
    product_availability_3 = "11-20",
    product_setting_3 = "B",
    product_priority_3 = TRUE,
    p1_prob_remission_p5 = 20,
    p1_prob_remission_p50 = 50,
    p1_prob_remission_p95 = 80,
    p1_duration_p5_type = "numeric",
    p1_duration_p5_value = 12,
    p1_duration_p5_unit = "months",
    p1_duration_p50_type = "numeric",
    p1_duration_p50_value = 3,
    p1_duration_p50_unit = "years",
    p1_duration_p95_type = "permanent",
    p1_duration_p95_unit = "years",
    p2_prob_eradication_p5 = 5,
    p2_prob_eradication_p50 = 20,
    p2_prob_eradication_p95 = 45,
    p3_prob_eradication_p5 = 2,
    p3_prob_eradication_p50 = 10,
    p3_prob_eradication_p95 = 30,
    p3_prob_remission_p5 = 15,
    p3_prob_remission_p50 = 45,
    p3_prob_remission_p95 = 75
  )
}
