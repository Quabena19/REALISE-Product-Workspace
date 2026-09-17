facilitator_note <- function(...) {
  div(class = "facilitator-note facilitator-only", strong("Facilitator: "), ...)
}

section_header <- function(number, title, lead = NULL) {
  tagList(
    div(
      class = "section-kicker",
      paste0("Section ", number)
    ),
    h2(title, class = "section-title"),
    if (!is.null(lead)) p(lead, class = "section-lead")
  )
}

nav_footer <- function(previous_id = NULL, previous_label = NULL,
                       next_id = NULL, next_label = NULL) {
  div(
    class = "section-navigation",
    if (!is.null(previous_id)) {
      actionButton(previous_id, paste0("Back: ", previous_label), class = "btn btn-default")
    },
    span(class = "navigation-spacer"),
    if (!is.null(next_id)) {
      actionButton(next_id, paste0("Next: ", next_label), class = "btn btn-primary")
    }
  )
}

working_terms_ui <- function() {
  div(
    class = "term-grid",
    lapply(names(WORKING_TERMS), function(term) {
      div(
        class = "term-card",
        h4(term),
        p(WORKING_TERMS[[term]])
      )
    })
  )
}

component_library_ui <- function() {
  div(
    class = "component-grid",
    lapply(seq_len(nrow(COMPONENT_LIBRARY)), function(index) {
      div(
        class = "component-card",
        div(class = "component-code", COMPONENT_LIBRARY$code[[index]]),
        div(
          class = "component-copy",
          h4(COMPONENT_LIBRARY$component[[index]]),
          p(COMPONENT_LIBRARY$scope[[index]])
        )
      )
    })
  )
}

custom_component_row_ui <- function(index) {
  fluidRow(
    column(
      width = 4,
      textInput(
        paste0("custom_component_name_", index),
        label = paste0("Additional component ", LETTERS[10L + index]),
        placeholder = "Component name"
      )
    ),
    column(
      width = 8,
      textAreaInput(
        paste0("custom_component_description_", index),
        label = "Brief description",
        rows = 2,
        width = "100%"
      )
    )
  )
}

refinement_row_ui <- function(index) {
  fluidRow(
    column(
      width = 4,
      textInput(
        paste0("refinement_component_", index),
        label = if (index == 1L) "Component code or name" else NULL,
        placeholder = "For example, G"
      )
    ),
    column(
      width = 8,
      textAreaInput(
        paste0("refinement_description_", index),
        label = if (index == 1L) "Removal, relabeling, or refinement recommended" else NULL,
        rows = 2,
        width = "100%"
      )
    )
  )
}

product_editor_ui <- function(product_id) {
  div(
    class = "product-editor",
    div(
      class = "product-editor-header",
      div(
        span(class = "product-id-badge", paste0("P", product_id)),
        h3(paste0("Product ", product_id))
      ),
      checkboxInput(
        paste0("product_priority_", product_id),
        "Carry forward for detailed assessment",
        value = product_id <= 3L
      )
    ),
    fluidRow(
      column(
        width = 4,
        textInput(
          paste0("product_label_", product_id),
          "Short product label",
          placeholder = "Concise distinguishing label"
        )
      ),
      column(
        width = 8,
        uiOutput(paste0("product_components_ui_", product_id))
      )
    ),
    fluidRow(
      column(
        width = 4,
        selectInput(
          paste0("product_outcome_", product_id),
          "Intended cure outcome",
          choices = c("Choose an outcome" = "", OUTCOME_CHOICES),
          selected = ""
        )
      ),
      column(
        width = 4,
        selectInput(
          paste0("product_availability_", product_id),
          "Earliest routine clinical availability",
          choices = c("Choose a judgment" = "", AVAILABILITY_CHOICES),
          selected = ""
        )
      ),
      column(
        width = 4,
        selectInput(
          paste0("product_setting_", product_id),
          "Assumed healthcare setting",
          choices = c("Choose a setting" = "", SETTING_CHOICES),
          selected = ""
        )
      )
    )
  )
}

product_deep_dive_condition <- function(product_id) {
  paste0(
    "output.n_products >= ", product_id,
    " && input.product_priority_", product_id
  )
}

conditions_product_ui <- function(product_id) {
  prefix <- paste0("p", product_id, "_")
  outcome_input <- paste0("input.product_outcome_", product_id)

  div(
    class = "deep-dive-card",
    div(
      class = "deep-dive-header",
      span(class = "product-id-badge", paste0("P", product_id)),
      h3(textOutput(paste0("product_heading_conditions_", product_id), inline = TRUE))
    ),
    h4("Conditions required for intended effect and delivery"),
    facilitator_note("Ask the open question first. Use the structured probes only as needed."),
    textAreaInput(
      paste0(prefix, "condition_open"),
      "What conditions are most important for this product to achieve its intended effect and be delivered?",
      rows = 3,
      width = "100%"
    ),
    div(
      class = "field-grid two-column",
      textAreaInput(
        paste0(prefix, "condition_target_population"),
        "Target population and biological or clinical eligibility",
        rows = 3,
        width = "100%"
      ),
      textAreaInput(
        paste0(prefix, "condition_viral_suppression"),
        "Viral suppression requirements",
        rows = 3,
        width = "100%"
      ),
      textAreaInput(
        paste0(prefix, "condition_preconditioning"),
        "Preconditioning and co-interventions",
        rows = 3,
        width = "100%"
      ),
      textAreaInput(
        paste0(prefix, "condition_comorbidities"),
        "Comorbidities",
        rows = 3,
        width = "100%"
      ),
      textAreaInput(
        paste0(prefix, "condition_infrastructure"),
        "Required procedures and infrastructure",
        rows = 3,
        width = "100%"
      )
    ),
    h4("Operational outcome definition"),
    facilitator_note(
      "The assessment point below makes the probability-of-success estimand explicit. Confirm its use during the pilot."
    ),
    fluidRow(
      column(
        6,
        numericInput(
          paste0(prefix, "assessment_point_value"),
          "Assessment point after ART interruption",
          value = NA,
          min = 0,
          step = 1,
          width = "100%"
        )
      ),
      column(
        6,
        selectInput(
          paste0(prefix, "assessment_point_unit"),
          "Assessment-point unit",
          choices = DURATION_UNITS,
          selected = "months",
          width = "100%"
        )
      )
    ),
    conditionalPanel(
      condition = paste0(
        outcome_input, " == 'R' || ", outcome_input, " == 'B' || ", outcome_input, " == 'U'"
      ),
      div(
        class = "outcome-definition-block",
        h5("ART-free viral remission"),
        radioButtons(
          paste0(prefix, "remission_success_type"),
          "Minimum ART-free duration required to define initial success",
          choices = c(
            "Choose a response" = "",
            "Enter a duration" = "numeric",
            "Permanent or lifelong" = "permanent",
            "Unable to judge" = "unable"
          ),
          selected = "",
          inline = TRUE
        ),
        conditionalPanel(
          condition = paste0("input.", prefix, "remission_success_type == 'numeric'"),
          fluidRow(
            column(
              6,
              numericInput(
                paste0(prefix, "remission_success_duration_value"),
                "Duration",
                value = NA,
                min = 0,
                step = 1,
                width = "100%"
              )
            ),
            column(
              6,
              selectInput(
                paste0(prefix, "remission_success_duration_unit"),
                "Unit",
                choices = DURATION_UNITS,
                selected = "months",
                width = "100%"
              )
            )
          )
        ),
        numericInput(
          paste0(prefix, "remission_threshold"),
          "Plasma HIV RNA threshold for remission success, copies per mL",
          value = NA,
          min = 0,
          step = 1,
          width = "100%"
        )
      )
    ),
    conditionalPanel(
      condition = paste0(
        outcome_input, " == 'E' || ", outcome_input, " == 'B' || ", outcome_input, " == 'U'"
      ),
      div(
        class = "outcome-definition-block",
        h5("Eradication"),
        textAreaInput(
          paste0(prefix, "eradication_criterion"),
          "What observable criterion would establish eradication success?",
          rows = 3,
          width = "100%"
        )
      )
    )
  )
}

probability_block_ui <- function(product_id, outcome_key, outcome_label) {
  prefix <- paste0("p", product_id, "_prob_", outcome_key, "_")
  div(
    class = "estimate-block",
    h4(paste0(outcome_label, " probability")),
    p(
      "Among 100 eligible recipients who receive every component as intended and discontinue ART under the planned monitoring protocol, how many achieve this outcome?",
      class = "question-text"
    ),
    div(
      class = "percentile-inputs",
      numericInput(
        paste0(prefix, "p5"),
        "Pessimistic plausible (P5), %",
        value = NA,
        min = 0,
        max = 100,
        step = 1,
        width = "100%"
      ),
      numericInput(
        paste0(prefix, "p50"),
        "Best estimate (P50), %",
        value = NA,
        min = 0,
        max = 100,
        step = 1,
        width = "100%"
      ),
      numericInput(
        paste0(prefix, "p95"),
        "Optimistic plausible (P95), %",
        value = NA,
        min = 0,
        max = 100,
        step = 1,
        width = "100%"
      )
    ),
    uiOutput(paste0("probability_feedback_", product_id, "_", outcome_key))
  )
}

duration_entry_ui <- function(product_id, percentile, label) {
  prefix <- paste0("p", product_id, "_duration_", percentile, "_")
  div(
    class = "duration-entry",
    h5(label),
    selectInput(
      paste0(prefix, "type"),
      "Judgment type",
      choices = c(
        "Choose a response" = "",
        "Enter duration" = "numeric",
        "Permanent or lifelong" = "permanent",
        "Unable to judge" = "unable"
      ),
      selected = "",
      width = "100%"
    ),
    conditionalPanel(
      condition = paste0("input.", prefix, "type == 'numeric'"),
      numericInput(
        paste0(prefix, "value"),
        "Duration",
        value = NA,
        min = 0,
        step = 1,
        width = "100%"
      ),
      selectInput(
        paste0(prefix, "unit"),
        "Unit",
        choices = DURATION_UNITS,
        selected = "months",
        width = "100%"
      )
    )
  )
}

effectiveness_product_ui <- function(product_id) {
  outcome_input <- paste0("input.product_outcome_", product_id)
  prefix <- paste0("p", product_id, "_")

  div(
    class = "deep-dive-card",
    div(
      class = "deep-dive-header",
      span(class = "product-id-badge", paste0("P", product_id)),
      h3(textOutput(paste0("product_heading_effectiveness_", product_id), inline = TRUE))
    ),
    conditionalPanel(
      condition = paste0(outcome_input, " == 'E' || ", outcome_input, " == 'B'"),
      probability_block_ui(product_id, "eradication", "Eradication")
    ),
    conditionalPanel(
      condition = paste0(outcome_input, " == 'R' || ", outcome_input, " == 'B'"),
      probability_block_ui(product_id, "remission", "ART-free viral remission")
    ),
    conditionalPanel(
      condition = paste0(outcome_input, " == 'U' || ", outcome_input, " == ''"),
      div(
        class = "validation-message incomplete",
        paste(
          "A probability estimand is not shown because the intended outcome is unclassified.",
          "Return to Build products if the expert can specify eradication, remission, or both."
        )
      )
    ),
    conditionalPanel(
      condition = paste0(outcome_input, " == 'R' || ", outcome_input, " == 'B'"),
      div(
        class = "estimate-block",
        h4("Duration of ART-free viral remission"),
        p(
          "Among recipients who initially achieve the remission definition, estimate the time from ART discontinuation to confirmed loss of remission.",
          class = "question-text"
        ),
        div(
          class = "duration-grid",
          duration_entry_ui(product_id, "p5", "Pessimistic plausible (P5)"),
          duration_entry_ui(product_id, "p50", "Best estimate (P50)"),
          duration_entry_ui(product_id, "p95", "Optimistic plausible (P95)")
        ),
        uiOutput(paste0("duration_feedback_", product_id)),
        div(
          class = "field-grid two-column",
          textAreaInput(
            paste0(prefix, "rebound_pattern"),
            "Expected pattern of rebound risk over time",
            rows = 4,
            width = "100%"
          ),
          textAreaInput(
            paste0(prefix, "monitoring_stops"),
            "Model assumptions if monitoring stops while the recipient remains in remission",
            rows = 4,
            width = "100%"
          )
        ),
        facilitator_note(
          "Probe only as needed about viral load after rebound, infectiousness, ART restart, and whether risk becomes negligible."
        )
      )
    )
  )
}

monitoring_schedule_ui <- function(product_id) {
  header <- div(
    class = "schedule-row schedule-header",
    div("Time interval"),
    div("Monitoring or tests"),
    div("Minimum frequency"),
    div("Care setting"),
    div("Escalation, ART restart, or stopping rule")
  )

  rows <- lapply(seq_len(nrow(MONITORING_PERIODS)), function(row_index) {
    period_key <- MONITORING_PERIODS$key[[row_index]]
    prefix <- paste0("p", product_id, "_mon_", period_key, "_")
    div(
      class = "schedule-row",
      div(class = "schedule-period", MONITORING_PERIODS$label[[row_index]]),
      textAreaInput(paste0(prefix, "tests"), label = NULL, rows = 2, width = "100%"),
      textAreaInput(paste0(prefix, "frequency"), label = NULL, rows = 2, width = "100%"),
      textAreaInput(paste0(prefix, "setting"), label = NULL, rows = 2, width = "100%"),
      textAreaInput(paste0(prefix, "triggers"), label = NULL, rows = 2, width = "100%")
    )
  })

  div(class = "schedule-table", header, rows)
}

monitoring_product_ui <- function(product_id) {
  prefix <- paste0("p", product_id, "_")
  div(
    class = "deep-dive-card",
    div(
      class = "deep-dive-header",
      span(class = "product-id-badge", paste0("P", product_id)),
      h3(textOutput(paste0("product_heading_monitoring_", product_id), inline = TRUE))
    ),
    p(
      "Select the monitoring required for safe routine use, then specify the minimum clinically safe schedule.",
      class = "question-text"
    ),
    checkboxGroupInput(
      paste0(prefix, "monitoring_domains"),
      "Required monitoring domains",
      choices = MONITORING_DOMAINS,
      selected = character(0),
      inline = TRUE
    ),
    conditionalPanel(
      condition = paste0(
        "input.", prefix, "monitoring_domains && input.", prefix,
        "monitoring_domains.indexOf('other') >= 0"
      ),
      textInput(paste0(prefix, "monitoring_other"), "Other monitoring domain")
    ),
    facilitator_note(
      "Use routine clinical practice rather than an early-phase trial schedule. Seek exact frequencies where possible."
    ),
    monitoring_schedule_ui(product_id)
  )
}

quantile_feedback_ui <- function(validation) {
  status_class <- paste0("validation-message ", validation$status)
  if (validation$status != "valid") {
    return(div(class = status_class, validation$message))
  }

  values <- validation$values
  div(
    class = "quantile-feedback",
    div(class = status_class, validation$message),
    div(
      class = "interval-plot",
      div(
        class = "interval-range",
        style = sprintf(
          "left: %.2f%%; width: %.2f%%;",
          values[["p5"]],
          values[["p95"]] - values[["p5"]]
        )
      ),
      div(class = "interval-marker p5", style = sprintf("left: %.2f%%;", values[["p5"]])),
      div(class = "interval-marker p50", style = sprintf("left: %.2f%%;", values[["p50"]])),
      div(class = "interval-marker p95", style = sprintf("left: %.2f%%;", values[["p95"]]))
    ),
    div(
      class = "interval-labels",
      span("0"), span("25"), span("50"), span("75"), span("100%")
    )
  )
}

duration_feedback_ui <- function(validation) {
  div(
    class = paste0("validation-message ", validation$status),
    validation$message
  )
}
