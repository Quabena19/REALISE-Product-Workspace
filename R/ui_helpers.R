facilitator_note <- function(...) {
  div(class = "facilitator-note facilitator-only", strong("Facilitator: "), ...)
}

section_header <- function(number, title, lead = NULL) {
  tagList(
    div(class = "section-kicker", paste0("Section ", number)),
    h2(title, class = "section-title"),
    if (!is.null(lead)) p(lead, class = "section-lead")
  )
}

nav_footer <- function(previous_id = NULL, previous_label = NULL,
                       next_id = NULL, next_label = NULL) {
  div(
    class = "section-navigation",
    if (!is.null(previous_id)) actionButton(previous_id, paste0("Back: ", previous_label), class = "btn btn-default"),
    span(class = "navigation-spacer"),
    if (!is.null(next_id)) actionButton(next_id, paste0("Next: ", next_label), class = "btn btn-primary")
  )
}

working_terms_ui <- function() {
  div(class = "term-grid", lapply(names(WORKING_TERMS), function(term) {
    div(class = "term-card", h4(term), p(WORKING_TERMS[[term]]))
  }))
}

opening_script_ui <- function() {
  tagList(lapply(OPENING_SCRIPT, p))
}

component_library_ui <- function() {
  div(class = "component-grid", lapply(seq_len(nrow(COMPONENT_LIBRARY)), function(index) {
    div(class = "component-card",
        div(class = "component-code", COMPONENT_LIBRARY$code[[index]]),
        div(class = "component-copy", h4(COMPONENT_LIBRARY$component[[index]]), p(COMPONENT_LIBRARY$scope[[index]])))
  }))
}

custom_component_row_ui <- function(index) {
  fluidRow(
    column(4, textInput(paste0("custom_component_name_", index),
                       paste0("Additional component ", LETTERS[11L + index]), placeholder = "Component name")),
    column(8, textAreaInput(paste0("custom_component_description_", index), "Brief description", rows = 2, width = "100%"))
  )
}

refinement_row_ui <- function(index) {
  fluidRow(
    column(4, textInput(paste0("refinement_component_", index),
                       if (index == 1L) "Component code or name" else NULL, placeholder = "For example, G")),
    column(8, textAreaInput(paste0("refinement_description_", index),
                           if (index == 1L) "Brief description" else NULL, rows = 2, width = "100%"))
  )
}

product_outcome_condition <- function(product_id, outcome_code) {
  outcome_input <- paste0("input.product_outcome_", product_id)
  paste0(outcome_input, " == '", outcome_code, "'")
}

product_remission_condition <- function(product_id) {
  product_outcome_condition(product_id, "R")
}

component_administration_text_ui <- function(input_id, label, placeholder) {
  suggestions_id <- paste0(input_id, "_suggestions")
  control <- textInput(input_id, label, placeholder = placeholder, width = "100%")
  control <- htmltools::tagQuery(control)$find("input")$addAttrs(list = suggestions_id)$allTags()
  tagList(control, tags$datalist(id = suggestions_id, tags$option(value = "Not applicable")))
}

component_administration_rows_ui <- function(product_id) {
  # Hidden rows stay instantiated to preserve responses on deselection/navigation.
  codes <- c(COMPONENT_LIBRARY$code, LETTERS[12:14])
  lapply(codes, function(code) {
    conditionalPanel(
      condition = paste0("input.product_components_", product_id,
                         " && input.product_components_", product_id, ".indexOf('", code, "') >= 0"),
      div(class = "component-administration-row",
          textOutput(paste0("administration_label_", product_id, "_", code)),
          component_administration_text_ui(paste0("p", product_id, "_administrations_", code),
                                           "Number of administrations / doses / cycles / rounds",
                                           "For example, 2 cycles"),
          component_administration_text_ui(paste0("p", product_id, "_administration_timing_", code),
                                           "Administration timing / frequency / schedule",
                                           "For example, every 2 weeks for 6 weeks"))
    )
  })
}

product_editor_ui <- function(product_id) {
  prefix <- paste0("p", product_id, "_")
  div(
    class = "product-editor",
    id = paste0("product_editor_", product_id),
    div(class = "product-editor-header",
        div(span(class = "product-id-badge", paste0("P", product_id)),
            h3(textOutput(paste0("product_heading_", product_id), inline = TRUE)))),
    h4("3.1 Components", class = "product-question-title"),
    p("Select one or more components that make up the complete regimen.", class = "question-text"),
    uiOutput(paste0("product_components_ui_", product_id)),

    h4("3.2 Intended Outcome and Efficacy/Durability", class = "product-question-title"),
    p("What is the intended primary cure outcome of this product?", class = "question-text"),
    selectInput(paste0("product_outcome_", product_id), "Intended cure outcome",
                choices = c("Choose an outcome" = "", OUTCOME_CHOICES), selected = ""),
    conditionalPanel(
      condition = product_remission_condition(product_id),
      div(class = "viral-load-threshold-question",
          h5("3.2.1 Viral Load Threshold for ART-Free Viral Control"),
          textInput(paste0(prefix, "viral_load_threshold"),
                    "At what plasma HIV RNA level (copies/mL) would you define ART-free viral control for this product?",
                    width = "100%"))
    ),
    conditionalPanel(condition = product_outcome_condition(product_id, "E"),
                     outcome_assessment_ui(product_id, "eradication", "Eradication of HIV")),
    conditionalPanel(condition = product_remission_condition(product_id),
                     outcome_assessment_ui(product_id, "remission", "ART-free viral control")),

    h4("3.3 Biological Eligibility", class = "product-question-title"),
    p("Describe any relevant eligibility considerations. Write “No relevant restriction” or “Unable to judge”, or leave blank if unanswered.",
      class = "question-text"),
    lapply(names(ELIGIBILITY_DOMAIN_LABELS), function(domain) {
      textAreaInput(paste0(prefix, "eligibility_", domain), ELIGIBILITY_DOMAIN_LABELS[[domain]],
                    rows = 2, width = "100%")
    }),

    h4("3.4 Clinical Availability", class = "product-question-title"),
    p("What is the earliest timeframe in which you expect this product could become available for routine clinical use outside an early-phase research trial?",
      class = "question-text"),
    selectInput(paste0("product_availability_", product_id), "Earliest routine clinical availability",
                choices = c("Choose a judgment" = "", AVAILABILITY_CHOICES), selected = ""),

    h4("3.5 Delivery Setting and Monitoring", class = "product-question-title"),
    p("What is the minimum level of healthcare infrastructure required to safely deliver the complete product regimen?", class = "question-text"),
    div(class = "delivery-setting-descriptions", lapply(names(MINIMUM_SETTING_DESCRIPTIONS), function(label) {
      div(class = "delivery-setting-definition",
          h5(choice_label(label, MINIMUM_SETTING_CHOICES)),
          p(MINIMUM_SETTING_DESCRIPTIONS[[label]]))
    })),
    div(class = "minimum-delivery-choices",
        checkboxGroupInput(paste0(prefix, "minimum_setting"), "Minimum delivery setting — select all that apply",
                           choices = MINIMUM_SETTING_CHOICES, selected = character(0), width = "100%")),
    p("What level of observation is required after an administration of the product or one of its major components?", class = "question-text"),
    checkboxGroupInput(paste0(prefix, "immediate_monitoring"), "Immediate post-administration monitoring",
                       choices = IMMEDIATE_MONITORING_CHOICES, selected = character(0), width = "100%"),
    conditionalPanel(condition = paste0("input.", prefix, "immediate_monitoring && input.", prefix, "immediate_monitoring.indexOf('other') >= 0"),
                     textInput(paste0(prefix, "immediate_monitoring_other"), "Other — please specify")),
    p("After completion of the treatment regimen, what level of ongoing clinical surveillance is required specifically because of the product?", class = "question-text"),
    checkboxGroupInput(paste0(prefix, "long_term_monitoring"), "Long-term monitoring",
                       choices = LONG_TERM_MONITORING_CHOICES, selected = character(0), width = "100%"),
    conditionalPanel(condition = paste0("input.", prefix, "long_term_monitoring && input.", prefix, "long_term_monitoring.indexOf('other') >= 0"),
                     textInput(paste0(prefix, "long_term_monitoring_other"), "Other — please specify")),

    h4("3.6 Regimen Characterization", class = "product-question-title"),
    p("For this section, a regimen refers to the complete prescribed treatment course, including all required components, doses, treatment cycles or rounds, and treatment-related clinical encounters needed to complete the product.", class = "question-text"),
    h5("Component-specific administrations and schedules"),
    p("For each component of the product, describe the number of planned administrations, doses, cycles, or treatment rounds and their timing, frequency or schedule.", class = "question-text"),
    p("Enter a description or choose “Not applicable” for either field where appropriate.", class = "question-text"),
    component_administration_rows_ui(product_id),
    h5("Treatment-related healthcare encounters"),
    p("How many healthcare encounters are required to administer and complete the regimen itself?", class = "question-text"),
    p("Do not include routine or long-term surveillance visits after completion of the treatment regimen here; these are captured under Long-term monitoring.", class = "question-text"),
    div(class = "regimen-encounters percentile-inputs",
        textInput(paste0(prefix, "inpatient_admissions"), "Number of inpatient admissions", width = "100%"),
        textInput(paste0(prefix, "outpatient_visits"), "Number of outpatient treatment visits", width = "100%"))
  )
}

scenario_slider_ui <- function(input_id, label, denominator, unit = NULL) {
  range_id <- paste0(input_id, "_range")
  ticks_id <- paste0(input_id, "_ticks")
  div(
    id = input_id, class = "scenario-slider-input form-group", `data-answered` = "false", `data-unit` = unit,
    tags$label(`for` = range_id, class = "control-label", label),
    div(class = "scenario-slider-reading",
        tags$output(`for` = range_id, class = "scenario-slider-number", "Unanswered"),
        span(class = "scenario-slider-denominator", if (identical(unit, "percentage")) paste("% of", denominator) else paste("out of", denominator))),
    tags$input(id = range_id, class = "scenario-slider-control", type = "range",
               min = "0", max = "100", step = "5", value = "50", list = ticks_id,
               `aria-valuetext` = "Unanswered"),
    tags$datalist(id = ticks_id, lapply(seq(0, 100, 5), function(value) tags$option(value = value))),
    div(class = "scenario-slider-scale", span("0"), span("Steps of 5"), span("100")),
    tags$button(type = "button", class = "scenario-slider-clear", "Clear estimate")
  )
}

remission_denominator_question_ui <- function(denominator) {
  denominator_info <- sustained_control_denominator(denominator)
  number <- denominator_info$value
  tagList(
    if (identical(denominator_info$status, "valid")) {
      tagList(
        p("Based on your Realistic estimate in Section 3.2.2, ", strong(paste(number, "out of 100 treated individuals")),
          " are expected to initially achieve ART-free viral control.", class = "question-text"),
        p("Among these ", strong(paste(number, "initial responders")),
          ", what percentage would maintain sustained ART-free viral control at each follow-up time point?", class = "question-text")
      )
    } else {
      div(class = "validation-message invalid",
          if (identical(denominator_info$status, "required")) {
            "A denominator is required. Enter the Realistic initial-success estimate in Section 3.2.2 for this product."
          } else if (identical(denominator_info$status, "undefined")) {
            "The Realistic initial-success estimate is 0 out of 100. With no initial responders, sustained-control percentages are undefined."
          } else {
            "A valid denominator is required. The Realistic initial-success estimate in Section 3.2.2 must be a whole number greater than 0 and no more than 100."
          },
          p("Percentage responses are retained as drafts while the denominator is missing, zero or invalid."))
    },
    p("For each time point, please provide:", class = "question-text"),
    tags$ul(
      tags$li(strong("Aspirational: "), "The percentage expected to maintain ART-free viral control under optimistic but scientifically plausible conditions."),
      tags$li(strong("Realistic: "), "Your best estimate of the percentage expected to maintain ART-free viral control under realistic conditions.")
    ),
    p("For these estimates, follow-up time is measured from initial confirmation of viral control.", class = "question-text"),
    p("Each estimate represents the percentage of initial responders who have maintained uninterrupted ART-free viral control through that time point, not the percentage who lose control during that particular year.", class = "question-text")
  )
}

outcome_assessment_ui <- function(product_id, outcome_key, outcome_label) {
  prefix <- paste0("p", product_id, "_")
  outcome_name <- if (outcome_key == "eradication") "eradication" else "ART-free viral control"
  sustained_control <- identical(outcome_key, "remission")
  div(
    class = "outcome-assessment estimate-block",
    h4(outcome_label),
    div(
      class = "initial-success-question",
      h5("3.2.2 Probability of Initially Achieving the Intended Cure Outcome"),
      p("Imagine 100 eligible people receive the complete HIV cure regimen.", class = "question-text"),
      p("Of these 100 people, how many would initially achieve the intended cure outcome?", class = "question-text"),
      p("Please provide two estimates:", class = "question-text"),
      tags$ul(
        tags$li(strong("Aspirational: "), "The number who could achieve the outcome under optimistic but scientifically plausible conditions."),
        tags$li(strong("Realistic: "), "Your best estimate of the number expected to achieve the outcome under realistic conditions.")
      ),
      p("We are interested in your scientific judgment rather than certainty.", class = "question-text"),
      fluidRow(
        column(6, scenario_slider_ui(
          input_id = paste0(prefix, "initial_", outcome_key, "_aspirational"),
          label = paste0("Aspirational initial ", outcome_name, " success"),
          denominator = "100 treated recipients")),
        column(6, scenario_slider_ui(
          input_id = paste0(prefix, "initial_", outcome_key, "_realistic"),
          label = paste0("Realistic initial ", outcome_name, " success"),
          denominator = "100 treated recipients"))
      )
    ),
    div(
      class = "durability-question",
      h5(if (sustained_control) "3.2.3 Probability of Sustained ART-Free Viral Control Over Time" else
        "3.2.3 Probability of Losing the Intended Cure Outcome Over Time"),
      if (sustained_control) {
        uiOutput(paste0("remission_denominator_question_", product_id))
      } else {
        tagList(
          p("Now consider 100 people who initially achieved the intended cure outcome.", class = "question-text"),
          p("Over time, some may lose that outcome.", class = "question-text"),
          p("For each time point below, estimate how many of these 100 initial responders would have lost the intended outcome by that time.", class = "question-text"),
          p("For these estimates, follow-up time is measured from initial outcome confirmation.", class = "question-text"),
          p("Please provide:", class = "question-text"),
          tags$ul(
            tags$li(strong("Aspirational: "), "The number expected to lose the outcome under optimistic but scientifically plausible conditions."),
            tags$li(strong("Realistic: "), "Your best estimate of the number expected to lose the outcome under realistic conditions.")
          ),
          p("Each estimate should represent the total number who have lost the outcome by that time, not only those who experience failure during that particular year.", class = "question-text")
        )
      },
      lapply(DURABILITY_YEARS, function(year) {
        div(
          class = "durability-timepoint",
          h5(paste(if (sustained_control) "At" else "By", year, if (year == 1L) "year" else "years")),
          fluidRow(
            column(6, scenario_slider_ui(
              input_id = paste0(prefix, if (sustained_control) "sustained_" else "failure_", outcome_key, "_", year, "_aspirational"),
              label = if (sustained_control) "Aspirational (%)" else paste0("Aspirational loss of ", outcome_name),
              denominator = if (sustained_control) "initial responders" else "100 initial responders",
              unit = if (sustained_control) "percentage" else NULL)),
            column(6, scenario_slider_ui(
              input_id = paste0(prefix, if (sustained_control) "sustained_" else "failure_", outcome_key, "_", year, "_realistic"),
              label = if (sustained_control) "Realistic (%)" else paste0("Realistic loss of ", outcome_name),
              denominator = if (sustained_control) "initial responders" else "100 initial responders",
              unit = if (sustained_control) "percentage" else NULL))
          )
        )
      })
    ),
    uiOutput(paste0("probability_feedback_", product_id, "_", outcome_key))
  )
}
