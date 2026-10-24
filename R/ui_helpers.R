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

    h4("3.3 Clinical Eligibility", class = "product-question-title"),
    p("Who is likely to be eligible?", class = "question-text"),
    p("Select all eligible categories for Age and Viral suppression, or select Uncertain. Leave a question blank if unanswered.",
      class = "question-text"),
    div(class = "eligibility-exclusive", checkboxGroupInput(paste0(prefix, "eligibility_age"), "Age",
                       choices = ELIGIBILITY_CHOICES$age, selected = character(0))),
    div(class = "eligibility-exclusive", checkboxGroupInput(paste0(prefix, "eligibility_viral_suppression"), "Viral suppression",
                       choices = ELIGIBILITY_CHOICES$viral_suppression, selected = character(0))),
    radioButtons(paste0(prefix, "eligibility_pregnancy"),
                 "Pregnancy/desire for pregnancy: Would people who are pregnant or desire pregnancy be eligible?",
                 choices = ELIGIBILITY_CHOICES$pregnancy, selected = character(0)),
    p("Yes means likely eligible; No means unlikely eligible; Uncertain means unable to judge.", class = "help-block"),
    textAreaInput(paste0(prefix, "eligibility_other"), "Other eligibility considerations", rows = 2, width = "100%"),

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
    p("How frequent is follow-up required?", class = "question-text"),
    bounded_scenario_triplet_ui(product_id, "followup_frequency", 1L, 12L, "months",
                                c(more_than_12 = "More than 12 months"),
                                question_label = "How frequent is follow-up required?", display_prefix = "Every "),

    h4("3.6 Regimen Characterization", class = "product-question-title"),
    p("For this section, a regimen refers to the complete prescribed treatment course, including all required components, doses, treatment cycles or rounds, and treatment-related clinical encounters needed to complete the product.", class = "question-text"),
    h5("Total Duration of Treatment"),
    bounded_scenario_triplet_ui(product_id, "treatment_duration", 1L, 12L, "months",
                                c(below_1_month = "<1 month", above_12_months = ">12 months"),
                                question_label = "Total Duration of Treatment"),
    h5("Component-specific administrations and schedules"),
    p("For each component of the product, describe the number of planned administrations, doses, cycles, or treatment rounds and their timing, frequency or schedule.", class = "question-text"),
    p("Enter a description or choose “Not applicable” for either field where appropriate.", class = "question-text"),
    component_administration_rows_ui(product_id),
    h5("Treatment-related healthcare encounters"),
    p("How many healthcare encounters are required to administer and complete the regimen itself?", class = "question-text"),
    p("Do not include routine or long-term surveillance visits after completion of the treatment regimen here; these are captured under follow-up frequency.", class = "question-text"),
    h5("Number of inpatient admissions"),
    bounded_scenario_triplet_ui(product_id, "inpatient_admissions", 1L, 10L, "admissions",
                                c(more_than_10 = "More than 10"),
                                question_label = "Number of inpatient admissions", zero_label = "0 admissions"),
    h5("Number of outpatient treatment visits"),
    bounded_scenario_triplet_ui(product_id, "outpatient_visits", 1L, 10L, "visits",
                                c(more_than_10 = "More than 10"),
                                question_label = "Number of outpatient treatment visits", zero_label = "0 visits")
  )
}

bounded_scenario_triplet_ui <- function(product_id, question, minimum, maximum, unit,
                                        categories, question_label, zero_label = NULL, display_prefix = "") {
  scenarios <- c(pessimistic = "Pessimistic", realistic = "Realistic", optimistic = "Optimistic")
  div(class = "bounded-scenario-grid", lapply(names(scenarios), function(scenario) {
    input_id <- paste0("p", product_id, "_", question, "_", scenario)
    range_id <- paste0(input_id, "_range")
    accessible_label <- paste(question_label, scenarios[[scenario]], sep = ": ")
    div(
      id = input_id, class = "bounded-scenario-input form-group is-unanswered",
      `data-response-type` = "unanswered", `data-response-value` = "", `data-response-category` = "",
      `data-unit` = unit, `data-display-prefix` = display_prefix,
      tags$label(`for` = range_id, class = "control-label", scenarios[[scenario]]),
      div(class = "scenario-slider-reading",
          tags$output(`for` = range_id, class = "scenario-slider-number bounded-scenario-number", "Unanswered")),
      tags$input(id = range_id, class = "scenario-slider-control bounded-scenario-control", type = "range",
                 min = minimum, max = maximum, step = "1", value = round((minimum + maximum) / 2),
                 `aria-label` = accessible_label, `aria-valuetext` = "Unanswered"),
      div(class = "scenario-slider-scale", span(minimum), span(maximum)),
      div(class = "bounded-scenario-options",
          if (!is.null(zero_label)) {
            tags$label(class = "bounded-scenario-option-label",
                       tags$input(type = "checkbox", class = "bounded-scenario-option", `data-numeric-value` = "0",
                                  `aria-label` = paste(accessible_label, zero_label, sep = ": ")),
                       span(zero_label))
          },
          lapply(names(categories), function(category) {
            tags$label(class = "bounded-scenario-option-label",
                       tags$input(type = "checkbox", class = "bounded-scenario-option",
                                  `data-category` = category, `data-label` = categories[[category]],
                                  `aria-label` = paste(accessible_label, categories[[category]], sep = ": ")),
                       span(categories[[category]]))
          })),
      tags$button(type = "button", class = "scenario-slider-clear bounded-scenario-clear",
                  `aria-label` = paste("Clear response", accessible_label, sep = ": "), "Clear response")
    )
  }))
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
        p("Based on your P50 (Realistic/median) estimate in Section 3.2.2, ", strong(paste(number, "out of 100 treated individuals")),
          " are expected to initially achieve ART-free viral control.", class = "question-text"),
        p("Among these ", strong(paste(number, "initial responders")),
          ", what percentage would maintain sustained ART-free viral control at each follow-up time point?", class = "question-text")
      )
    } else {
      div(class = "validation-message invalid",
          if (identical(denominator_info$status, "required")) {
            "A denominator is required. Enter the P50 initial-success estimate in Section 3.2.2 for this product."
          } else if (identical(denominator_info$status, "undefined")) {
            "The P50 initial-success estimate is 0 out of 100. With no initial responders, sustained-control percentages are undefined."
          } else {
            "A valid denominator is required. The P50 initial-success estimate in Section 3.2.2 must be a whole number greater than 0 and no more than 100."
          },
          p("Percentage responses are retained as drafts while the denominator is missing, zero or invalid."))
    },
    percentile_explanation_ui(),
    p("All three percentiles use the same P50 initial-responder population. Changing P50 updates this population without rescaling your percentage estimates.", class = "question-text"),
    p("For these estimates, follow-up time is measured from initial confirmation of viral control.", class = "question-text"),
    p("Each estimate represents the percentage of initial responders who have maintained uninterrupted ART-free viral control through that time point, not the percentage who lose control during that particular year.", class = "question-text")
  )
}

percentile_labels <- function(loss = FALSE) {
  if (loss) c(p20 = "P20 — Lower loss estimate", p50 = "P50 — Median loss estimate", p80 = "P80 — Upper loss estimate") else
    c(p20 = "P20 — Pessimistic", p50 = "P50 — Realistic (median)", p80 = "P80 — Optimistic")
}

percentile_explanation_ui <- function(loss = FALSE) {
  labels <- percentile_labels(loss)
  tagList(
    p("Provide three estimates for the same quantity under the same assumptions:", class = "question-text"),
    tags$ul(
      tags$li(strong(paste0(labels[["p20"]], ": ")), "A 20% chance that the underlying value is at or below this estimate."),
      tags$li(strong(paste0(labels[["p50"]], ": ")), "A 50% chance that the underlying value is at or below this estimate."),
      tags$li(strong(paste0(labels[["p80"]], ": ")), "An 80% chance that the underlying value is at or below this estimate (20% above).")
    ),
    if (loss) p("Lower loss is more favorable; P80 represents greater loss than P20.", class = "question-text"),
    p("Expected order: P20 ≤ P50 ≤ P80. You may leave estimates unanswered or revise them at any time.", class = "question-text")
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
      percentile_explanation_ui(),
      p("We are interested in your scientific judgment rather than certainty.", class = "question-text"),
      fluidRow(lapply(ESTIMATE_PERCENTILES, function(percentile) {
        column(4, scenario_slider_ui(
          input_id = paste0(prefix, "initial_", outcome_key, "_", percentile),
          label = paste0(percentile_labels()[[percentile]], " initial ", outcome_name, " success"),
          denominator = "100 treated recipients"))
      }))
    ),
    if (sustained_control) {
      div(class = "remission-duration-question",
          h5("3.2.3 length of ART free control"),
          bounded_scenario_triplet_ui(product_id, "art_free_control_length", 1L, 20L, "years",
                                      c(less_than_1 = "Less than 1 year", more_than_20 = "More than 20 years"),
                                      question_label = "length of ART free control"))
    },
    div(
      class = "durability-question",
      h5(if (sustained_control) "3.2.4 Probability of Sustained ART-Free Viral Control Over Time" else
        "3.2.3 Probability of Losing the Intended Cure Outcome Over Time"),
      if (sustained_control) {
        uiOutput(paste0("remission_denominator_question_", product_id))
      } else {
        tagList(
          p("Now consider 100 people who initially achieved the intended cure outcome.", class = "question-text"),
          p("Over time, some may lose that outcome.", class = "question-text"),
          p("For each time point below, estimate how many of these 100 initial responders would have lost the intended outcome by that time.", class = "question-text"),
          p("For these estimates, follow-up time is measured from initial outcome confirmation.", class = "question-text"),
          percentile_explanation_ui(loss = TRUE),
          p("Each estimate should represent the total number who have lost the outcome by that time, not only those who experience failure during that particular year.", class = "question-text")
        )
      },
      lapply(DURABILITY_YEARS, function(year) {
        div(
          class = "durability-timepoint",
          h5(paste(if (sustained_control) "At" else "By", year, if (year == 1L) "year" else "years")),
          fluidRow(lapply(ESTIMATE_PERCENTILES, function(percentile) {
            column(4, scenario_slider_ui(
              input_id = paste0(prefix, if (sustained_control) "sustained_" else "failure_", outcome_key, "_", year, "_", percentile),
              label = paste0(percentile_labels(loss = !sustained_control)[[percentile]], if (sustained_control) " (%)" else ""),
              denominator = if (sustained_control) "initial responders" else "100 initial responders",
              unit = if (sustained_control) "percentage" else NULL))
          }))
        )
      })
    ),
    uiOutput(paste0("probability_feedback_", product_id, "_", outcome_key))
  )
}
