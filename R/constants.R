COMPONENT_LIBRARY <- data.frame(
  code = LETTERS[1:10],
  component = c(
    "Broadly neutralizing antibodies",
    "Broadly neutralizing antibodies",
    "Chimeric antigen receptor T-cell therapy",
    "Latency-reversing agents",
    "Reservoir-silencing approaches",
    "Therapeutic vaccines",
    "CRISPR-associated gene therapy",
    "Autologous stem-cell or T-cell modification targeting CCR5",
    "Targeted Activator of Cell Kill",
    "Immune modulators or stimulators"
  ),
  scope = c(
    "Direct exogenous administration, such as infusion or injection",
    "Gene-based or vector-based delivery",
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

EXPERTISE_AREAS <- c(
  "HIV cure or basic science" = "hiv_cure_basic_science",
  "Clinical or translational research" = "clinical_translational",
  "HIV clinical care" = "hiv_clinical_care",
  "Industry or product development" = "industry_product_development",
  "Implementation or health-systems research" = "implementation_health_systems",
  "Mathematical modeling, HIV epidemiology, or health economics" = "modeling_epidemiology_economics",
  "Regulatory, policy, or product access" = "regulatory_policy_access",
  "Other relevant expertise" = "other"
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
  "Eradication" = "E",
  "ART-free viral remission" = "R",
  "Either outcome, depending on the recipient" = "B",
  "Unable to judge" = "U"
)

AVAILABILITY_CHOICES <- c(
  "Within 10 years" = "0-10",
  "11 to 20 years" = "11-20",
  "More than 20 years" = ">20",
  "Not foreseeable" = "N",
  "Unable to judge" = "U"
)

SETTING_CHOICES <- c(
  "Low- or middle-income setting" = "LM",
  "High-income setting" = "H",
  "Both setting groups" = "B"
)

CONDITION_FIELDS <- c(
  "Most important conditions identified spontaneously" = "open",
  "Target population and biological or clinical eligibility" = "target_population",
  "Viral suppression requirements" = "viral_suppression",
  "Preconditioning and co-interventions" = "preconditioning",
  "Comorbidities" = "comorbidities",
  "Required procedures and infrastructure" = "infrastructure"
)

MONITORING_DOMAINS <- c(
  "Plasma HIV RNA and virologic rebound" = "viral_load_rebound",
  "ART restart assessment" = "art_restart",
  "Product-related toxicity and safety" = "toxicity_safety",
  "CD4 count or other immune markers" = "cd4_immune_markers",
  "HIV resistance or reinfection" = "resistance_reinfection",
  "Specialist or procedure-specific follow-up" = "specialist_followup",
  "HIV prevention counseling or PrEP assessment after cure or remission" = "prevention_prep",
  "Other" = "other",
  "Unable to judge" = "unable"
)

MONITORING_PERIODS <- data.frame(
  key = c("month_1", "months_2_3", "months_4_6", "months_7_12", "years_2_5", "after_year_5"),
  label = c(
    "First month",
    "Months 2 to 3",
    "Months 4 to 6",
    "Months 7 to 12",
    "Years 2 to 5",
    "After year 5 or lifelong"
  ),
  stringsAsFactors = FALSE
)

DURATION_UNITS <- c(
  "Weeks" = "weeks",
  "Months" = "months",
  "Years" = "years"
)

PERCENTILES <- c("p5", "p50", "p95")

WORKING_TERMS <- list(
  Component = "An individual therapeutic mechanism, intervention, procedure, or other building block.",
  Product = paste(
    "A complete candidate cure regimen. A product may contain one component or a defined",
    "combination of components, including essential delivery or conditioning procedures."
  ),
  Eradication = paste(
    "Absence of replication-competent HIV such that viral rebound is not expected without",
    "antiretroviral therapy."
  ),
  `ART-free viral remission` = paste(
    "Sustained control of plasma HIV RNA without antiretroviral therapy."
  ),
  `Routine clinical availability` = paste(
    "Availability outside an early-phase research trial for routine clinical use in the",
    "healthcare setting assumed by the expert."
  )
)
