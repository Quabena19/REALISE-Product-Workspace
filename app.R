required_packages <- c("shiny", "jsonlite", "zip", "openxlsx")
missing_packages <- required_packages[!vapply(
  required_packages,
  requireNamespace,
  quietly = TRUE,
  FUN.VALUE = logical(1)
)]
if (length(missing_packages) > 0L) {
  stop(
    paste0(
      "Missing required packages: ", paste(missing_packages, collapse = ", "),
      ". Run source('install_packages.R') from the project directory, then restart the app."
    ),
    call. = FALSE
  )
}

library(shiny)

source("config.R", local = TRUE)
source(file.path("R", "constants.R"), local = TRUE)
source(file.path("R", "helpers.R"), local = TRUE)
source(file.path("R", "data_model.R"), local = TRUE)
source(file.path("R", "export_helpers.R"), local = TRUE)
source(file.path("R", "excel_export_helpers.R"), local = TRUE)
source(file.path("R", "recovery_helpers.R"), local = TRUE)
source(file.path("R", "ui_helpers.R"), local = TRUE)

options(shiny.maxRequestSize = 10 * 1024^2)

app_header <- tagList(
  tags$head(
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    includeCSS(file.path("www", "styles.css")),
    includeScript(file.path("www", "app.js"))
  ),
  div(
    class = "workspace-strip",
    div(
      class = "workspace-strip-inner",
      uiOutput("product_ribbon", container = div, class = "product-ribbon"),
      div(
        class = "mode-control",
        checkboxInput("screen_share_mode", "Screen-share mode", value = FALSE)
      )
    )
  )
)

ui <- navbarPage(
  title = "REALISE Workspace",
  id = "main_nav",
  header = app_header,
  fluid = TRUE,
  collapsible = TRUE,

  tabPanel(
    title = "Start",
    value = "start",
    div(
      class = "content-shell start-workspace",
      section_header(
        "0",
        "Interview setup",
        "Create a coded session and orient the expert to the purpose, working terms, and screen-sharing process."
      ),
      div(
        class = "panel-card",
        h3("Session details"),
        fluidRow(
          column(
            4,
            textInput(
              "session_code",
              "Coded session identifier",
              placeholder = "For example, EXP-001"
            ),
            p(
              "Use a study code rather than the expert's name.",
              class = "help-block"
            )
          ),
          column(
            4,
            dateInput(
              "interview_date",
              "Interview date",
              value = Sys.Date(),
              format = "yyyy-mm-dd",
              width = "100%"
            )
          ),
          column(
            4,
            textInput(
              "facilitator_initials",
              "Facilitator initials",
              placeholder = "Optional"
            )
          )
        )
      ),
      div(
        class = "panel-card opening-script",
        h3("Opening script"),
        opening_script_ui()
      ),
      div(
        class = "panel-card",
        h3("Declaration of financial and/or non-financial interests"),
        radioButtons("financial_interests", "",
                     choices = c("I have interests to disclose" = "has",
                                 "I have no interests to disclose" = "no"),
                     selected = character(0)),
        conditionalPanel(condition = "input.financial_interests == 'has'",
                         textAreaInput("financial_interests_details", "Interests to disclose", rows = 3, width = "100%"))
      ),
      div(
        class = "panel-card facilitator-only",
        h3("Restore a saved interview"),
        fileInput("restore_json", "Saved session or autosave JSON", accept = ".json"),
        uiOutput("restore_status")
      ),
      h3("Working terms"),
      working_terms_ui(),
      facilitator_note(
        "Keep the expert's wording visible, read each completed product back, and ask for confirmation before moving on."
      ),
      nav_footer(next_id = "next_start", next_label = "Expert profile")
    )
  ),

  tabPanel(
    title = "Profile",
    value = "profile",
    div(
      class = "content-shell profile-workspace",
      section_header(
        "1",
        "Expert profile",
        "Document the expert's relevant domains and professional experience."
      ),
      div(
        class = "panel-card",
        h3("Q1. Areas of expertise"),
        p("Which areas describe your relevant expertise? Select all that apply, then identify primary area(s)."),
        fluidRow(
          column(
            6,
            checkboxGroupInput(
              "expertise_applies",
              "Areas that apply",
              choices = EXPERTISE_AREAS,
              selected = character(0)
            )
          ),
          column(
            6,
            checkboxGroupInput(
              "expertise_primary",
              "Primary area or areas",
              choices = character(0),
              selected = character(0)
            )
          )
        ),
        conditionalPanel(
          condition = "input.expertise_applies && input.expertise_applies.indexOf('other') >= 0",
          textInput("expertise_other", "Other relevant expertise")
        )
      ),
      div(
        class = "panel-card",
        h3("Q2. Professional experience"),
        fluidRow(
          column(
            4,
            numericInput(
              "years_experience",
              "Years of cure-related professional experience",
              value = NA,
              min = 0,
              step = 1,
              width = "100%"
            )
          ),
          column(
            8,
            textAreaInput(
              "regions_worked",
              "Countries or geographic regions in which you have worked",
              rows = 3,
              width = "100%"
            )
          )
        )
      ),
      nav_footer(
        previous_id = "back_profile_start",
        previous_label = "Start",
        next_id = "next_profile_components",
        next_label = "Candidate components"
      )
    )
  ),

  tabPanel(
    title = "Components",
    value = "components",
    div(
      class = "content-shell",
      section_header(
        "2",
        "Review candidate components",
        "Review the preliminary component library, identify omissions, and record recommended refinements."
      ),
      facilitator_note("Keep the component library visible while discussing missing or overlapping categories."),
      p("A component is described as an individual therapeutic mechanism, intervention, procedure or other building block.", class = "question-text"),
      component_library_ui(),
      div(
        class = "panel-card component-review-questions",
        h3("Q4. Missing components"),
        radioButtons(
          "missing_components",
          "Are there any components missing from our list?",
          choices = c(
            "Yes" = "yes",
            "No" = "no",
            "Not sure" = "not_sure",
            "I don’t know" = "do_not_know"
          ),
          selected = character(0),
          inline = TRUE
        ),
        conditionalPanel(
          condition = "input.missing_components == 'yes'",
          h4("Q5. If yes, can you list and briefly describe these components?"),
          custom_component_row_ui(1),
          custom_component_row_ui(2),
          custom_component_row_ui(3)
        )
      ),
      div(
        class = "panel-card component-review-questions",
        h3("Q6. Components to remove, relabel, or refine"),
        p("Are there any components that should be removed, relabeled or refined? Please specify"),
        refinement_row_ui(1),
        refinement_row_ui(2),
        refinement_row_ui(3)
      ),
      nav_footer(
        previous_id = "back_components_profile",
        previous_label = "Expert profile",
        next_id = "next_components_products",
        next_label = "Build products"
      )
    )
  ),

  tabPanel(
    title = "Products",
    value = "products",
    div(
      class = "content-shell product-workspace",
      section_header("3", "Construction of Plausible Cure Products",
                     "Complete all questions for one product before moving to the next. Products 1–3 are the core set; Products 4–5 are optional."),
      p("A product is defined as a complete candidate HIV cure regimen. A product may consist of a single component or a defined combination of components that together constitute the complete treatment regimen.", class = "question-text"),
      p("Clinical availability refers to availability outside an early-phase research trial for routine clinical use under the conditions specified for the product.", class = "question-text"),
      p("You may propose as many distinct products as you consider plausible, but please aim to identify your three best candidate products. You may revise, add, or remove products at any point during the interview.", class = "question-text"),
      facilitator_note("Read each completed product back to the expert. Use the product ribbon to return to an earlier product."),
      uiOutput("current_product_label"),
      lapply(seq_len(APP_CONFIG$maximum_product_count), function(product_id) {
        conditionalPanel(condition = paste0("output.n_products >= ", product_id,
                                            " && output.active_product == ", product_id),
                         product_editor_ui(product_id))
      }),
      div(
        class = "product-controls",
        conditionalPanel(condition = "output.active_product > 1",
                         actionButton("previous_product", "Previous product", class = "btn btn-default")),
        conditionalPanel(condition = "output.active_product < output.n_products",
                         actionButton("next_product", "Next product", class = "btn btn-primary")),
        conditionalPanel(condition = "output.active_product >= 3 && output.n_products < 5",
                         actionButton("add_product", "Add Product", class = "btn btn-primary")),
        conditionalPanel(condition = "output.n_products > 3 && output.active_product == output.n_products",
                         actionButton("remove_product", "Remove last optional product", class = "btn btn-default")),
        uiOutput("product_count_status")
      ),
      nav_footer(previous_id = "back_products_components", previous_label = "Candidate components",
                 next_id = "next_products_review", next_label = "Closing and export")
    )
  ),
  tabPanel(
    title = "Review and export",
    value = "review",
    div(
      class = "content-shell",
      section_header(
        "4",
        "Closing assessment and export",
        "Record final reflections, review the products and validation messages, then save the complete session."
      ),
      div(
        class = "panel-card",
        h3("Closing remarks"),
        div(
          class = "closing-questions",
          textAreaInput(
            "closing_uncertain",
            "Q9. Which of your judgments today are most uncertain or most likely to change as evidence develops?",
            rows = 4,
            width = "100%"
          ),
          textAreaInput(
            "closing_missing",
            "Q10. Are there any important product characteristics, assumptions, or model inputs that we did not ask about but should consider?",
            rows = 4,
            width = "100%"
          ),
          textAreaInput(
            "closing_other",
            "Q11. Is there anything else you would like to add or revise before we close?",
            rows = 4,
            width = "100%"
          )
        ),
        p(strong("Thank you for your time"))
      ),
      h3("Product review"),
      uiOutput("review_products"),
      h3("Validation review"),
      uiOutput("validation_summary"),
      div(
        class = "review-card",
        h3("Save interview files"),
        p(
          paste(
            "Download one Excel workbook organized by questionnaire section to review the interview.",
            "The WashU Box save creates one timestamped interview folder containing the workbook,",
            "complete JSON record, consolidated and normalized CSV files, and a validation report."
          )
        ),
        p(
          "An incomplete interview may still be saved; any detected issues are recorded in the validation report.",
          class = "help-block"
        ),
        uiOutput("save_destination"),
        div(
          class = "export-controls",
          downloadButton("download_excel", "Download interview Excel workbook", class = "btn btn-primary"),
          actionButton(
            "save_checkpoint",
            "Save interview files to WashU Box",
            class = "btn btn-default"
          ),
          downloadButton("download_consolidated_csv", "Download consolidated interview CSV", class = "btn btn-default"),
          downloadButton("download_json", "Download complete JSON", class = "btn btn-default"),
          downloadButton("download_bundle", "Download CSV and JSON bundle", class = "btn btn-default")
        ),
        uiOutput("last_saved_path")
      ),
      nav_footer(
        previous_id = "back_review_products",
        previous_label = "Products"
      )
    )
  )
)

server <- function(input, output, session) {
  session_started_at <- reactiveVal(format_utc())
  n_products <- reactiveVal(APP_CONFIG$default_product_count)
  active_product <- reactiveVal(1L)
  legacy_session <- reactiveVal(NULL)
  restored_component_selections <- reactiveVal(list())
  restore_message <- reactiveVal("")
  last_saved <- reactiveVal("")

  output$n_products <- reactive(n_products())
  outputOptions(output, "n_products", suspendWhenHidden = FALSE)
  output$active_product <- reactive(active_product())
  outputOptions(output, "active_product", suspendWhenHidden = FALSE)

  go_to_product <- function(id, navigate = FALSE) {
    active_product(max(1L, min(n_products(), as.integer(id))))
    if (navigate) updateNavbarPage(session, "main_nav", selected = "products")
    session$sendCustomMessage("scrollToProduct", list(product_id = active_product()))
  }

  observeEvent(input$expertise_applies, {
    applies <- as.character(input$expertise_applies %||% character(0))
    primary <- isolate(as.character(input$expertise_primary %||% character(0)))
    remaining <- intersect(primary, applies)
    if (length(setdiff(primary, applies)) > 0L) {
      showNotification("Primary areas were removed because they are no longer selected as Applies.", type = "message")
    }
    updateCheckboxGroupInput(session, "expertise_primary",
                             choices = EXPERTISE_AREAS[unname(EXPERTISE_AREAS) %in% applies], selected = remaining)
  }, ignoreNULL = FALSE)

  component_choices_from_input <- function(values) {
    labels <- paste0(
      COMPONENT_LIBRARY$code,
      " - ",
      COMPONENT_LIBRARY$component,
      ifelse(
        duplicated(COMPONENT_LIBRARY$component) | duplicated(COMPONENT_LIBRARY$component, fromLast = TRUE),
        paste0(" (", COMPONENT_LIBRARY$scope, ")"),
        ""
      )
    )
    choices <- stats::setNames(COMPONENT_LIBRARY$code, labels)

    custom <- collect_custom_components(values)
    if (length(custom) > 0L) {
      for (item in custom) {
        label <- if (nonempty(item$component)) {
          paste0(item$code, " - ", item$component)
        } else {
          paste0(item$code, " - Unnamed expert-added component")
        }
        choices[[label]] <- item$code
      }
    }
    choices
  }
  component_choices <- reactive(component_choices_from_input(input))

  for (product_id in seq_len(APP_CONFIG$maximum_product_count)) {
    local({
      id <- product_id

      output[[paste0("product_components_ui_", id)]] <- renderUI({
        choices <- component_choices()
        component_id <- paste0("product_components_", id)
        pending <- restored_component_selections()
        selected <- if (component_id %in% names(pending)) pending[[component_id]] else
          isolate(input[[component_id]]) %||% character(0)
        selected <- intersect(as.character(selected), unname(choices))
        checkboxGroupInput(
          paste0("product_components_", id),
          "Component or components",
          choices = choices,
          selected = selected,
          inline = TRUE
        )
      })
      outputOptions(output, paste0("product_components_ui_", id), suspendWhenHidden = FALSE)
      observeEvent(input[[paste0("product_components_", id)]], {
        component_id <- paste0("product_components_", id)
        pending <- isolate(restored_component_selections())
        if (!is.null(pending[[component_id]]) &&
            setequal(as.character(input[[component_id]] %||% character(0)), pending[[component_id]])) {
          pending[[component_id]] <- NULL
          restored_component_selections(pending)
        }
      }, ignoreNULL = FALSE)

      output[[paste0("product_heading_", id)]] <- renderText(paste0("Product ", id))

      output[[paste0("remission_denominator_question_", id)]] <- renderUI({
        remission_denominator_question_ui(input[[paste0("p", id, "_initial_remission_p50")]])
      })

      for (outcome_key in c("eradication", "remission")) {
        local({
          outcome <- outcome_key
          output_id <- paste0("probability_feedback_", id, "_", outcome)
          output[[output_id]] <- renderUI({
            assessment <- collect_outcome_assessment(input, id, outcome)
            validation <- validate_outcome_assessment(assessment$initial_success,
                                                      if (outcome == "remission") assessment$conditional_sustained_control else
                                                        assessment$conditional_failure,
                                                      outcome = outcome,
                                                      denominator = if (outcome == "remission") assessment$initial_success$p50 else 100)
            messages <- c(validation$errors, validation$warnings)
            if (length(messages)) {
              div(class = "validation-message invalid",
                  tags$ul(lapply(messages, tags$li)))
            }
          })
        })
      }

      for (component_code in LETTERS[1:14]) {
        local({
          code <- component_code
          output[[paste0("administration_label_", id, "_", code)]] <- renderText({
            choices <- component_choices()
            label <- names(choices)[match(code, unname(choices))]
            if (length(label) && !is.na(label)) label else code
          })
          outputOptions(output, paste0("administration_label_", id, "_", code), suspendWhenHidden = FALSE)
        })
      }
      observeEvent(input[[paste0("select_product_", id)]], {
        if (id <= n_products()) {
          go_to_product(id, navigate = TRUE)
        }
      })
    })
  }

  output$product_ribbon <- renderUI({
    choices <- component_choices()
    cards <- lapply(seq_len(n_products()), function(product_id) {
      selected_components <- as.character(
        input[[paste0("product_components_", product_id)]] %||% character(0)
      )
      component_labels <- names(choices)[match(selected_components, unname(choices))]
      component_labels <- sub("^[A-Z] - ", "", component_labels)
      component_summary <- if (length(component_labels) == 0L) {
        "No components selected"
      } else {
        paste(component_labels, collapse = " + ")
      }
      outcome <- choice_label(input[[paste0("product_outcome_", product_id)]], OUTCOME_CHOICES)
      actionButton(
        paste0("select_product_", product_id),
        label = tagList(strong(paste0("P", product_id)),
                        span(component_summary, title = component_summary),
                        span(if (nzchar(outcome)) outcome else "Outcome not set")),
        class = if (product_id == active_product()) "ribbon-product active" else "ribbon-product",
        title = paste0("Edit Product ", product_id)
      )
    })
    tagList(cards)
  })

  output$current_product_label <- renderUI({
    id <- active_product()
    div(class = "current-product-indicator", strong(paste0("Currently editing Product ", id)))
  })
  output$product_count_status <- renderUI({
    span(class = "product-count-status", paste0(n_products(), " of 5 products; all receive the complete assessment."))
  })

  current_session <- reactive({
    assemble_session_data(
      input = input,
      n_products = n_products(),
      started_at = session_started_at(),
      config = APP_CONFIG,
      legacy_session = legacy_session()
    )
  })

  current_validation <- reactive({
    validate_session_data(current_session(), APP_CONFIG)
  })

  update_restored_input <- function(id, value, values) {
    if (identical(id, "interview_date")) {
      updateDateInput(session, id, value = as.Date(value))
    } else if (grepl("^product_components_[1-5]$", id)) {
      updateCheckboxGroupInput(session, id, choices = component_choices_from_input(values), selected = value)
    } else if (identical(id, "expertise_primary")) {
      applies <- as.character(values$expertise_applies %||% character(0))
      updateCheckboxGroupInput(session, id,
                               choices = EXPERTISE_AREAS[unname(EXPERTISE_AREAS) %in% applies],
                               selected = intersect(as.character(value), applies))
    } else if (identical(id, "expertise_applies") || grepl("_(minimum_setting|immediate_monitoring|long_term_monitoring|eligibility_age|eligibility_viral_suppression)$", id)) {
      updateCheckboxGroupInput(session, id, selected = value)
    } else if (id %in% c("financial_interests", "missing_components") || grepl("_eligibility_pregnancy$", id)) {
      updateRadioButtons(session, id, selected = value)
    } else if (grepl("^product_(outcome|availability)_[1-5]$", id)) {
      updateSelectInput(session, id, selected = value)
    } else if (id %in% unlist(lapply(seq_len(APP_CONFIG$maximum_product_count), scenario_response_input_ids), use.names = FALSE)) {
      session$sendInputMessage(id, list(value = value))
    } else if (id %in% unlist(lapply(seq_len(APP_CONFIG$maximum_product_count), outcome_draft_input_ids), use.names = FALSE)) {
      number <- safe_number(value)
      session$sendInputMessage(id, list(value = if (is.na(number)) NULL else number))
    } else if (identical(id, "years_experience")) {
      updateNumericInput(session, id, value = safe_number(value))
    } else if (id %in% c("financial_interests_details", "regions_worked", "closing_uncertain", "closing_missing", "closing_other") ||
               grepl("^(custom_component_description|refinement_description)_|_eligibility_other$", id)) {
      updateTextAreaInput(session, id, value = clean_text(value)[1])
    } else {
      updateTextInput(session, id, value = clean_text(value)[1])
    }
  }

  observeEvent(input$restore_json, {
    file <- input$restore_json
    if (is.null(file) || !nrow(file)) return()
    restored <- tryCatch(read_session_for_restore(file$datapath[[1]]), error = function(error) error)
    if (inherits(restored, "error")) {
      restore_message(paste("The interview could not be restored:", restored$message))
      showNotification(restore_message(), type = "error")
      return()
    }
    values <- restored$input_values
    component_ids <- grep("^product_components_[1-5]$", names(values), value = TRUE)
    restored_component_selections(values[component_ids])
    n_products(restored$n_products)
    active_product(1L)
    session_started_at(restored$started_at)
    legacy_session(restored$legacy_session)
    last_saved("")
    restore_message(paste(c("Interview restored. Review the answers before continuing.", restored$notes), collapse = " "))
    session$onFlushed(function() {
      for (id in names(values)) update_restored_input(id, values[[id]], values)
      # The catalogue can rerender after Q5 values arrive. Reapply selections with
      # the restored catalogue, and retain pending selections until acknowledged.
      session$onFlushed(function() {
        for (id in component_ids) update_restored_input(id, values[[id]], values)
        if (!is.null(values$expertise_primary)) update_restored_input("expertise_primary", values$expertise_primary, values)
      }, once = TRUE)
    }, once = TRUE)
    showNotification("Interview restored from JSON.", type = "message")
  })

  output$restore_status <- renderUI({
    message <- restore_message()
    if (nzchar(message)) p(message, class = "help-block")
  })

  output$review_products <- renderUI({
    data <- current_session()
    choices <- component_choices()
    cards <- lapply(data$products, function(product) {
      component_labels <- names(choices)[match(product$component_codes, unname(choices))]
      component_labels <- sub("^[A-Z] - ", "", component_labels)
      response <- function(value) if (any(nonempty(value))) paste(value, collapse = "; ") else "Unanswered"
      estimate <- function(value) {
        number <- safe_number(value)
        if (is.na(number)) "Unanswered" else as.character(number)
      }
      assessment_summaries <- lapply(product$outcome_assessments, function(assessment) {
        sustained_control <- identical(assessment$outcome, "remission")
        durability_rows <- if (sustained_control) assessment$conditional_sustained_control else assessment$conditional_failure
        div(class = "review-outcome",
            tags$dt(if (assessment$outcome == "eradication") "HIV eradication" else "ART-free viral control"),
            tags$dd(paste0("Initial success out of 100 treated recipients — ", paste(vapply(ESTIMATE_PERCENTILES, function(percentile) {
              paste0(toupper(percentile), ": ", estimate(assessment$initial_success[[percentile]]))
            }, character(1)), collapse = "; "))),
            if (sustained_control) {
              denominator <- sustained_control_denominator(assessment$initial_success$p50)
              tags$dd(if (identical(denominator$status, "required")) {
                "Sustained-control denominator required: the P50 initial-success estimate is unanswered."
              } else if (identical(denominator$status, "invalid")) {
                "Sustained-control denominator invalid: review the P50 initial-success estimate."
              } else if (identical(denominator$status, "undefined")) {
                "Sustained-control percentages are undefined: the P50 initial-success estimate is 0."
              } else {
                paste0("Sustained-control denominator: ", estimate(denominator$value),
                       " initial responders under the P50 initial-success estimate; all three percentiles use this population.")
              })
            },
            lapply(durability_rows, function(row) {
              tags$dd(paste0(if (sustained_control) "Sustained ART-free viral control at " else "Loss by ",
                            row$followup_years, if (sustained_control) " year(s) — " else
                              " year(s), out of 100 initial responders — ",
                            paste(vapply(ESTIMATE_PERCENTILES, function(percentile) {
                              paste0(toupper(percentile), if (sustained_control) " (%): " else ": ", estimate(row[[percentile]]))
                            }, character(1)), collapse = "; ")))
            }))
      })
      historical_summaries <- lapply(interview_historical_assessments(product), function(record) {
        assessment <- record$assessment
        source_schema <- record$source_schema_version %||% "unknown"
        keys <- interview_estimate_keys(source_schema)
        show_estimates <- function(values, percentage = FALSE) paste(vapply(keys, function(key) {
          label <- if (key %in% ESTIMATE_PERCENTILES) toupper(key) else if (key == "aspirational") "Aspirational" else "Realistic"
          paste0(label, if (percentage) " (%): " else ": ", estimate(values[[key]]))
        }, character(1)), collapse = "; ")
        fields <- intersect(c("conditional_sustained_control", "conditional_failure"), names(assessment))
        tagList(
          tags$dt(paste0("Historical ", if (identical(assessment$outcome, "remission")) "ART-free viral control" else "eradication",
                        " estimates (source schema ", source_schema, ")")),
          if ("initial_success" %in% names(assessment)) tags$dd(paste0("Original initial success out of 100 treated recipients — ",
                        show_estimates(assessment$initial_success))),
          lapply(fields, function(field) {
            context <- interview_durability_context(assessment, field, source_schema, record$time_origin)
            percentage <- identical(context$unit, "percentage")
            tagList(
              if (percentage) tags$dd(paste0("Original sustained-control denominator: ", estimate(context$denominator),
                " initial responders; status: ", context$denominator_status, ".")),
              lapply(assessment[[field]], function(row) tags$dd(paste0(
                if (percentage) "Original sustained control at " else if (identical(field, "conditional_failure"))
                  "Original cumulative loss out of 100 initial responders by " else "Original sustained count out of 100 initial responders at ",
                row$followup_years, " year(s) — ", show_estimates(row, percentage))))
            )
          })
        )
      })
      div(
        class = "review-product",
        h4(
          span(class = "product-id-badge", paste0("P", product$product_id)),
          paste0("Product ", product$product_id)
        ),
        tags$dl(
          tags$dt("Components"),
          tags$dd(if (length(component_labels) > 0L) paste(component_labels, collapse = "; ") else "Missing"),
          tags$dt("Outcome"),
          tags$dd(if (nonempty(product$outcome_label)) product$outcome_label else "Missing"),
          tags$dt("Availability"),
          tags$dd(if (nonempty(product$availability_label)) product$availability_label else "Missing"),
          tags$dt("Delivery"),
          tags$dd(collapse_values(vapply(as.character(product$delivery$minimum_setting),
                                        choice_label, character(1), choices = MINIMUM_SETTING_CHOICES))),
          tags$dt("Immediate post-administration monitoring"),
          tags$dd(response(vapply(as.character(product$delivery$immediate_monitoring),
                                  choice_label, character(1), choices = IMMEDIATE_MONITORING_CHOICES))),
          tags$dt("How frequent is follow-up required?"),
          tags$dd(scenario_triplet_label(product$delivery$followup_frequency, "followup_frequency")),
          if (identical(product$outcome_code, "R")) tagList(tags$dt("length of ART free control"),
            tags$dd(scenario_triplet_label(product$art_free_control_length, "art_free_control_length"))),
          assessment_summaries,
          historical_summaries,
          if ("remission" %in% vapply(product$outcome_assessments, function(item) item$outcome, character(1))) {
            tagList(tags$dt("Viral load threshold for ART-free viral control (copies/mL)"),
                    tags$dd(response(product$viral_load_threshold)))
          },
          lapply(names(ELIGIBILITY_DOMAIN_LABELS), function(domain) {
            values <- as.character(unlist(product$eligibility[[domain]], use.names = FALSE))
            labels <- if (domain %in% names(ELIGIBILITY_CHOICES)) vapply(values, choice_label, character(1), choices = ELIGIBILITY_CHOICES[[domain]]) else values
            tagList(tags$dt(paste("Clinical eligibility:", ELIGIBILITY_DOMAIN_LABELS[[domain]])), tags$dd(response(labels)))
          }),
          if (!is.null(product$historical_eligibility)) {
            original_eligibility <- product$historical_eligibility
            lapply(names(original_eligibility$eligibility), function(domain) tagList(
              tags$dt(paste0("Historical eligibility (schema ", original_eligibility$source_schema_version, "): ",
                if (domain %in% names(LEGACY_ELIGIBILITY_DOMAIN_LABELS)) LEGACY_ELIGIBILITY_DOMAIN_LABELS[[domain]] else domain)),
              tags$dd(response(original_eligibility$eligibility[[domain]]))))
          },
          tags$dt("Total Duration of Treatment"),
          tags$dd(scenario_triplet_label(product$regimen$treatment_duration, "treatment_duration")),
          lapply(product$regimen$component_administrations, function(item) {
            tagList(tags$dt(paste(item$component_code, item$component_name)),
                    tags$dd(paste("Administrations / doses / cycles / rounds:", response(item$number))),
                    tags$dd(paste("Timing / frequency / schedule:", response(item$administration_timing))))
          }),
          tags$dt("Treatment-related healthcare encounters"),
          tags$dd(paste("Inpatient admissions:", scenario_triplet_label(product$regimen$inpatient_admissions, "inpatient_admissions"))),
          tags$dd(paste("Outpatient treatment visits:", scenario_triplet_label(product$regimen$outpatient_visits, "outpatient_visits"))),
          if (!is.null(product$historical_questionnaire_responses)) {
            original <- product$historical_questionnaire_responses
            tagList(tags$dt(paste("Historical monitoring and encounters (schema", original$source_schema_version, ")")),
              tags$dd(paste("Long-term monitoring:", response(vapply(restore_vector(original$delivery$long_term_monitoring),
                choice_label, character(1), choices = LONG_TERM_MONITORING_CHOICES)))),
              tags$dd(response(original$delivery$long_term_monitoring_other)),
              tags$dd(paste("Inpatient admissions:", response(original$regimen$inpatient_admissions))),
              tags$dd(paste("Outpatient treatment visits:", response(original$regimen$outpatient_visits))))
          }
        )
      )
    })
    div(class = "review-product-grid", cards)
  })

  output$validation_summary <- renderUI({
    validation <- current_validation()
    heading <- switch(
      validation$status,
      ready = "Ready for final export",
      warnings = "Review recommended",
      errors = "Corrections required",
      "Validation review"
    )

    div(
      class = paste0("review-card validation-summary ", validation$status),
      h4(heading),
      if (length(validation$errors) > 0L) {
        tagList(
          strong(paste0("Errors (", validation$error_count, ")")),
          tags$ul(lapply(validation$errors, tags$li))
        )
      },
      if (length(validation$warnings) > 0L) {
        tagList(
          strong(paste0("Warnings (", validation$warning_count, ")")),
          tags$ul(lapply(validation$warnings, tags$li))
        )
      },
      if (validation$status == "ready") {
        p("No structural or coherence problems were detected in the entered data.")
      }
    )
  })

  output$last_saved_path <- renderUI({
    path <- last_saved()
    if (!nzchar(path)) {
      return(NULL)
    }
    p(class = "saved-path", strong("Last Box save: "), path)
  })

  output$save_destination <- renderUI({
    last_saved()
    path <- configured_interview_directory(APP_CONFIG)
    status <- interview_directory_status(path)
    status_label <- switch(
      status$status,
      ready = "Ready",
      creatable = "Ready to create",
      unavailable = "Unavailable",
      "Unknown"
    )

    div(
      class = paste0("save-destination facilitator-only ", status$status),
      div(strong("WashU Box destination")),
      tags$code(path),
      div(class = "destination-status", strong(paste0(status_label, ": ")), status$message)
    )
  })

  observeEvent(input$add_product, {
    if (active_product() < 3L) {
      showNotification("Complete the core Products 1–3 before adding an optional product.", type = "message")
      return()
    }
    if (n_products() >= APP_CONFIG$maximum_product_count) {
      showNotification(
        paste0("The workspace supports up to ", APP_CONFIG$maximum_product_count, " products."),
        type = "warning"
      )
      return()
    }
    n_products(n_products() + 1L)
    go_to_product(n_products())
  })

  observeEvent(input$remove_product, {
    if (n_products() <= APP_CONFIG$minimum_product_target) {
      showNotification("The core Products 1–3 must remain active.", type = "warning")
      return()
    }
    n_products(n_products() - 1L)
    go_to_product(min(active_product(), n_products()))
  })

  observeEvent(input$previous_product, go_to_product(active_product() - 1L))
  observeEvent(input$next_product, go_to_product(active_product() + 1L))

  observeEvent(input$screen_share_mode, {
    session$sendCustomMessage("screenShareMode", isTRUE(input$screen_share_mode))
  }, ignoreInit = FALSE)

  observeEvent(input$save_checkpoint, {
    data <- isolate(current_session())
    if (!nonempty(data$metadata$session_code)) {
      showNotification("Enter a coded session identifier before saving.", type = "error")
      return()
    }

    path <- tryCatch(
      save_interview_files(
        data,
        config = APP_CONFIG
      ),
      error = function(error) error
    )

    if (inherits(path, "error")) {
      showNotification(paste("Interview files could not be saved:", path$message), type = "error")
    } else {
      last_saved(path)
      showNotification(
        "Interview files saved to WashU Box as Excel, JSON, consolidated and normalized CSV, with a validation report.",
        type = "message"
      )
    }
  })

  observe({
    invalidateLater(APP_CONFIG$autosave_seconds * 1000, session)
    data <- isolate(current_session())
    if (!nonempty(data$metadata$session_code)) {
      return()
    }
    try(
      write_autosave(data, file.path(APP_CONFIG$local_data_directory, "autosave")),
      silent = TRUE
    )
  })

  output$download_excel <- downloadHandler(
    filename = function() interview_workbook_filename(isolate(current_session())),
    content = function(file) write_interview_workbook(isolate(current_session()), file),
    contentType = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet"
  )

  output$download_consolidated_csv <- downloadHandler(
    filename = function() session_consolidated_filename(isolate(current_session())),
    content = function(file) write_session_consolidated_csv(isolate(current_session()), file),
    contentType = "text/csv"
  )

  output$download_json <- downloadHandler(
    filename = function() {
      data <- current_session()
      paste0(
        safe_file_stem(data$metadata$session_code),
        "_REALISE_", format(Sys.time(), "%Y%m%d_%H%M%S", tz = "UTC"), ".json"
      )
    },
    content = function(file) {
      write_session_json(isolate(current_session()), file)
    },
    contentType = "application/json"
  )

  output$download_bundle <- downloadHandler(
    filename = function() {
      data <- current_session()
      paste0(
        safe_file_stem(data$metadata$session_code),
        "_REALISE_bundle_", format(Sys.time(), "%Y%m%d_%H%M%S", tz = "UTC"), ".zip"
      )
    },
    content = function(file) {
      create_export_zip(isolate(current_session()), file, APP_CONFIG)
    },
    contentType = "application/zip"
  )

  navigation_targets <- list(
    next_start = "profile",
    back_profile_start = "start",
    next_profile_components = "components",
    back_components_profile = "profile",
    next_components_products = "products",
    back_products_components = "components",
    next_products_review = "review",
    back_review_products = "products"
  )

  for (button_id in names(navigation_targets)) {
    local({
      id <- button_id
      target <- navigation_targets[[id]]
      observeEvent(input[[id]], {
        if (identical(target, "products")) {
          go_to_product(active_product(), navigate = TRUE)
        } else {
          updateNavbarPage(session, "main_nav", selected = target)
        }
      })
    })
  }
}

shinyApp(ui = ui, server = server)
