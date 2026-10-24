OPENING_SCRIPT <- c(
  "Thank you for taking part in our study.",
  "We seek to examine how the characteristics and implementation of plausible future HIV cure products could influence clinical outcomes and population-level HIV dynamics, alongside current and emerging antiretroviral therapy.",
  "We are asking experts, like yourself, to define plausible future HIV cure products and characterize key areas of uncertainty, including product attributes, intended cure outcomes and probability of success.",
  "Your best estimates will help project the long-term impacts of future HIV cure products. We do not expect certainty or consensus.",
  "You may revise an answer, skip any question, or stop at any time. Please do not share proprietary, confidential, trade-secret, or other information that you are not authorized to disclose."
)

WORKING_TERMS <- list(
  Component = "An individual therapeutic mechanism, intervention, procedure, or other building block.",
  Product = "A complete candidate cure regimen. A product may contain one component or a defined combination of components, including any essential delivery or conditioning procedures.",
  Eradication = "Absence of replication-competent HIV such that viral rebound is not expected without antiretroviral therapy.",
  `ART-free viral control` = "Sustained control of plasma HIV RNA without antiretroviral therapy.",
  `Routine clinical availability` = "Availability outside an early-phase research trial for routine clinical use in the setting assumed by the expert."
)

COMPONENT_LIBRARY <- data.frame(
  code = LETTERS[1:10],
  component = c(
    "Broadly neutralizing antibodies (bNAbs)",
    "Vectored Immunotherapy",
    "Chimeric antigen receptor (CAR) T-cell therapy",
    "Latency-reversing agents (LRA)",
    "Reservoir-silencing approaches",
    "Therapeutic vaccines",
    "CRISPR-associated gene therapy",
    "Autologous stem-cell or T-cell modification targeting CCR5",
    "Targeted Activator of Cell Kill",
    "Immune modulators or stimulators"
  ),
  scope = c(
    "Direct exogenous administration, such as infusion or injection",
    "Gene or vector-based delivery of broadly neutralizing antibodies (bNAbs).",
    "Engineered autologous or allogeneic immune-cell approach",
    "Approaches intended to induce expression from latent HIV reservoirs",
    "Block-and-lock or related durable silencing approaches",
    "Vaccines intended to induce or strengthen therapeutic immune control",
    "Gene-editing approaches intended to remove, disable, or protect against HIV",
    "Ex vivo modification intended to create HIV-resistant cells",
    "TACK approach",
    "Other approaches intended to enhance immune control or clearance"
  ),
  stringsAsFactors = FALSE
)

HISTORICAL_EXPERTISE_AREAS <- c(
  "HIV cure basic science researcher" = "hiv_cure_basic_science",
  "HIV cure clinical trialist" = "hiv_cure_clinical_trialist",
  "Cell and gene therapy expert" = "cell_gene_therapy",
  "HIV immunology expert" = "hiv_immunology",
  "Therapeutic vaccine expert" = "therapeutic_vaccine",
  "Broadly neutralizing antibody expert" = "bnab_expert",
  "Latency-targeting / reservoir intervention expert" = "latency_reservoir_expert",
  "Clinical pharmacologist / drug-development scientist" = "clinical_pharmacology",
  "Biotechnology/pharmaceutical HIV cure product-development expert" = "industry_product_development",
  "Regulatory scientists with HIV/gene-cell therapy expertise" = "regulatory_gene_cell",
  "Other relevant expertise; please specify" = "other"
)

EXPERTISE_AREAS <- c(
  "HIV cure basic science" = "hiv_cure_basic_science",
  "HIV cure clinical trials" = "hiv_cure_clinical_trialist",
  "Cell and gene therapy" = "cell_gene_therapy",
  "HIV immunology" = "hiv_immunology",
  "Therapeutic vaccine" = "therapeutic_vaccine",
  "Broadly neutralizing antibody" = "bnab_expert",
  "Latency-targeting / reservoir intervention" = "latency_reservoir_expert",
  "Drug development" = "drug_development",
  "Regulatory affairs" = "regulatory_affairs",
  "Other relevant expertise; please specify" = "other"
)

COMPONENT_EXPERTISE_AREAS <- c(
  "Broadly neutralizing antibodies" = "bnab",
  "Therapeutic vaccines" = "therapeutic_vaccines",
  "Gene-editing approaches" = "gene_editing",
  "Gene- or vector-based delivery" = "gene_vector_delivery",
  "Cell or stem-cell therapies" = "cell_stem_cell",
  "Latency reversal or reservoir targeting" = "latency_reservoir",
  "Immune modulation" = "immune_modulation",
  "Product development, delivery, or scale-up" = "product_delivery_scaleup",
  "Cross-cutting expertise rather than a specific component" = "cross_cutting",
  "Other" = "other"
)

OUTCOME_CHOICES <- c(
  "Eradication of HIV" = "E",
  "ART-free viral control" = "R",
  "Unable to judge / uncertain" = "U"
)
DURABILITY_YEARS <- c(1L, 2L, 5L, 10L, 20L)
ESTIMATE_PERCENTILES <- c("p20", "p50", "p80")
SCENARIO_CHOICES <- c("Aspirational" = "aspirational", "Realistic" = "realistic")
LEGACY_ELIGIBILITY_DOMAIN_LABELS <- c(
  age = "Age considerations",
  viral_suppression = "Need for viral suppression",
  cd4 = "CD4 count",
  early_treatment = "Early treatment / acute HIV infection",
  pregnancy = "Pregnancy-related restrictions / desire for childbearing"
)
ELIGIBILITY_DOMAIN_LABELS <- c(age = "Age", viral_suppression = "Viral suppression",
  pregnancy = "Pregnancy/desire for pregnancy", other = "Other")
ELIGIBILITY_CHOICES <- list(
  age = c("Minors (<18 years)" = "minors", "18\u201365 years" = "adult_18_65", ">65 years" = "over_65", "Uncertain" = "uncertain"),
  viral_suppression = c("Suppressed" = "suppressed", "Unsuppressed" = "unsuppressed", "Uncertain" = "uncertain"),
  pregnancy = c("Yes" = "yes", "No" = "no", "Uncertain" = "uncertain")
)
AVAILABILITY_CHOICES <- c(
  "Within 10 years" = "0-10",
  "11\u201320 years" = "11-20",
  "More than 20 years" = ">20",
  "Not foreseeable" = "N",
  "Unable to judge" = "U"
)
MINIMUM_SETTING_CHOICES <- c(
  "Highly specialized referral center" = "referral",
  "Hospital-based specialty center" = "hospital",
  "Advanced ambulatory/day-treatment clinic" = "ambulatory",
  "Routine outpatient clinic" = "outpatient"
)
MINIMUM_SETTING_DESCRIPTIONS <- c(
  referral = "Requires capabilities such as apheresis and/or cell processing, specialized infusion services, advanced laboratory support, cold-chain or specialized product handling, specialist workforce, and ICU backup.",
  hospital = "Requires specialty infusion capability, trained clinical staff, laboratory monitoring, management of acute adverse events, and access to inpatient escalation, but does not require highly specialized facilities such as on-site cell processing or apheresis.",
  ambulatory = "Can be delivered without hospital admission but requires trained staff, appropriate product handling or storage, laboratory access, same-day observation, and emergency transfer capability.",
  outpatient = "Can be delivered in a standard HIV or ambulatory-care setting with minimal specialized infrastructure and no requirement for hospital-based monitoring."
)
IMMEDIATE_MONITORING_CHOICES <- c(
  "Same-day observation and discharge" = "same_day",
  "Overnight inpatient monitoring" = "overnight",
  "ICU-capable or ICU-level monitoring" = "icu",
  "Other" = "other", "Unable to judge" = "unable"
)
LONG_TERM_MONITORING_CHOICES <- c(
  "Routine HIV follow-up" = "routine",
  "Enhanced short-term follow-up for weeks to months" = "enhanced",
  "Structured specialized follow-up for 6\u201312 months" = "6_12_months",
  "Long-term specialized surveillance for multiple years" = "multiple_years",
  "Indefinite or lifelong surveillance" = "lifelong",
  "Other" = "other", "Unable to judge" = "unable"
)
BIOLOGICAL_ELIGIBILITY_CHOICES <- c(
  "Age" = "age",
  "Virally suppressed on ART" = "suppressed",
  "Virally unsuppressed" = "unsuppressed",
  "Acute HIV infection" = "acute",
  "Other" = "other",
  "No important biological eligibility restriction anticipated" = "none",
  "Unable to judge" = "unable"
)
DURATION_UNITS <- c("Weeks" = "weeks", "Months" = "months", "Years" = "years")
PERCENTILES <- c("p5", "p50", "p95")

SCENARIO_RESPONSE_KEYS <- c("pessimistic", "realistic", "optimistic")
SCENARIO_RESPONSE_LABELS <- c(pessimistic = "Pessimistic", realistic = "Realistic", optimistic = "Optimistic")
SCENARIO_RESPONSE_QUESTIONS <- list(
  art_free_control_length = list(label = "length of ART free control", question_id = "art_free_control_length",
    subsection = "3.2.3", unit = "years", min = 1, max = 20,
    categories = c(less_than_1 = "Less than 1 year", more_than_20 = "More than 20 years"), zero = FALSE),
  followup_frequency = list(label = "How frequent is follow-up required?", question_id = "delivery.followup_frequency",
    subsection = "3.5", unit = "months", min = 1, max = 12,
    categories = c(more_than_12 = "More than 12 months"), zero = FALSE),
  treatment_duration = list(label = "Total Duration of Treatment", question_id = "regimen.treatment_duration",
    subsection = "3.6", unit = "months", min = 1, max = 12,
    categories = c(below_1_month = "<1 month", above_12_months = ">12 months"), zero = FALSE),
  inpatient_admissions = list(label = "Number of inpatient admissions", question_id = "regimen.inpatient_admissions",
    subsection = "3.6", unit = "admissions", min = 1, max = 10,
    categories = c(more_than_10 = "More than 10"), zero = TRUE),
  outpatient_visits = list(label = "Number of outpatient treatment visits", question_id = "regimen.outpatient_visits",
    subsection = "3.6", unit = "visits", min = 1, max = 10,
    categories = c(more_than_10 = "More than 10"), zero = TRUE)
)
