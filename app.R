source(file.path("R", "runtime.R"), local = TRUE)
require_study_runtime()
required_packages <- c("shiny", "jsonlite", "zip", "uuid")
missing_packages <- setdiff(required_packages, rownames(installed.packages()))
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
source(file.path("R", "lifecycle.R"), local = TRUE)
source(file.path("R", "data_model.R"), local = TRUE)
source(file.path("R", "export_helpers.R"), local = TRUE)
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
    ),
    uiOutput("recovery_status", container = div, class = "recovery-status")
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
      class = "content-shell",
      section_header(
        "0",
        "Interview setup",
        "Create a coded session and orient the expert to the purpose, working terms, and screen-sharing process."
      ),
      div(class = "panel-card admin-controls facilitator-only",
          h3("This computer"),
          textInput("box_directory", "Local path to the shared Box Interview_files folder", width = "100%"),
          actionButton("choose_box", "Browse folders (Windows)"),
          actionButton("save_settings", "Save this computer's settings"),
          p("The Box path is specific to this computer. Settings and recovery files stay outside the shared project code."),
          uiOutput("setup_status")),
      div(class = "panel-card admin-controls facilitator-only",
          h3("Resume or start a new interview"),
          fileInput("resume_json", "Open an existing interview or recovery JSON", accept = ".json"),
          actionButton("resume_uploaded", "Resume selected JSON"),
          selectInput("recovery_file", "Local recovery snapshots", choices = c("Select a snapshot" = "")),
          actionButton("refresh_recovery", "Refresh recovery list"),
          actionButton("resume_local", "Resume local snapshot"),
          actionButton("new_interview", "Start a new interview"),
          uiOutput("identity_summary"),
          textInput("revision_reason", "Reason for revising a previously finalized interview", width = "100%")),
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
              "Assigned facilitator ID",
              placeholder = "For example, FAC-01"
            )
          )
        )
      ),
      div(
        class = "panel-card opening-script",
        h3("Opening script"),
        p("Thank you for taking part in our study."),
        p(
          paste(
            "Our study seeks to use an HIV epidemic model to examine the population health effects",
            "of plausible future HIV cure products, alongside current and emerging antiretroviral",
            "therapy, in high-prevalence, low- and middle-income countries."
          )
        ),
        p(
          paste(
            "This interview explores plausible product configurations and elicits expert judgments",
            "about their intended outcomes, probability of success, durability, and post-treatment monitoring."
          )
        ),
        p(
          paste(
            "We are asking for your professional judgment. We do not expect certainty or consensus.",
            "Please distinguish evidence from assumptions and tell us when a question falls outside your expertise."
          )
        ),
        p(
          paste(
            "You may revise an answer, skip any question, or stop at any time. Please do not share",
            "proprietary, confidential, trade-secret, or other information you are not authorized to disclose."
          )
        )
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
      class = "content-shell",
      section_header(
        "1",
        "Expert profile",
        "Document the expert's relevant domains, professional experience, and component-specific expertise."
      ),
      div(
        class = "panel-card",
        h3("Q1. Areas of expertise"),
        p("Select all areas that apply, then identify the expert's primary area or areas."),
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
              choices = EXPERTISE_AREAS,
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
              "Countries or geographic regions in which the expert has worked",
              rows = 3,
              width = "100%"
            )
          )
        )
      ),
      div(
        class = "panel-card",
        h3("Q3. Component-specific expertise"),
        checkboxGroupInput(
          "component_expertise",
          "Select all that apply",
          choices = COMPONENT_EXPERTISE_AREAS,
          selected = character(0),
          inline = TRUE
        ),
        conditionalPanel(
          condition = "input.component_expertise && input.component_expertise.indexOf('other') >= 0",
          textInput("other_component_expertise", "Other component-specific expertise")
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
      component_library_ui(),
      div(
        class = "panel-card",
        h3("Q4. Missing components"),
        radioButtons(
          "missing_components",
          "Are any components missing from this list?",
          choices = c(
            "Yes" = "yes",
            "No" = "no",
            "Not sure" = "not_sure",
            "I do not know" = "do_not_know"
          ),
          selected = character(0),
          inline = TRUE
        ),
        conditionalPanel(
          condition = "input.missing_components == 'yes'",
          h4("Q5. Additional components"),
          custom_component_row_ui(1),
          custom_component_row_ui(2),
          custom_component_row_ui(3)
        )
      ),
      div(
        class = "panel-card",
        h3("Q6. Components to remove, relabel, or refine"),
        p("Record only recommendations the expert considers necessary. Leave blank if none."),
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
    title = "Build products",
    value = "products",
    div(
      class = "content-shell",
      section_header(
        "3",
        "Construct plausible cure products",
        "Build distinct complete regimens, assign their intended outcomes and availability assumptions, and select up to three for detailed assessment."
      ),
      facilitator_note(
        "Aim for at least three scientifically plausible products. Read each product back to the expert after completing it."
      ),
      tags$details(
        class = "component-details",
        tags$summary("Show or hide the candidate component library"),
        component_library_ui()
      ),
      div(
        class = "product-controls",
        actionButton("add_product", "Add / restore next product", class = "btn btn-primary"),
        actionButton("remove_product", "Hide last product", class = "btn btn-default"),
        uiOutput("priority_status")
      ),
      lapply(seq_len(APP_CONFIG$maximum_product_count), function(product_id) {
        conditionalPanel(
          condition = paste0("output.n_products >= ", product_id),
          product_editor_ui(product_id)
        )
      }),
      nav_footer(
        previous_id = "back_products_components",
        previous_label = "Candidate components",
        next_id = "next_products_conditions",
        next_label = "Conditions and outcomes"
      )
    )
  ),

  tabPanel(
    title = "Conditions",
    value = "conditions",
    div(
      class = "content-shell",
      section_header(
        "4",
        "Product conditions and outcome definitions",
        "Define the biological, clinical, delivery, and infrastructure conditions required for each prioritized product and make its outcome estimand explicit."
      ),
      uiOutput("deep_dive_empty"),
      lapply(seq_len(APP_CONFIG$maximum_product_count), function(product_id) {
        conditionalPanel(
          condition = product_deep_dive_condition(product_id),
          conditions_product_ui(product_id)
        )
      }),
      nav_footer(
        previous_id = "back_conditions_products",
        previous_label = "Build products",
        next_id = "next_conditions_effectiveness",
        next_label = "Effectiveness and durability"
      )
    )
  ),

  tabPanel(
    title = "Effectiveness",
    value = "effectiveness",
    div(
      class = "content-shell",
      section_header(
        "5",
        "Product effectiveness and durability",
        paste(
          "Review the product-specific definition carried forward from Section 4, then elicit",
          "plausible uncertainty bounds, the best estimate, remission duration, and assumptions",
          "about rebound and disengagement."
        )
      ),
      div(
        class = "panel-card",
        h3("Uncertainty scale"),
        p(
          strong("Pessimistic plausible, P5: "),
          "only a 5 percent chance that the true value is lower."
        ),
        p(
          strong("Best estimate, P50: "),
          "the median judgment."
        ),
        p(
          strong("Optimistic plausible, P95: "),
          "only a 5 percent chance that the true value is higher."
        ),
        p("These are credible judgments, not the worst and best values that can be imagined."),
        facilitator_note(
          "Obtain the judgments before discussing the visual range. If values are reversed, ask the expert to review them; never reorder them automatically."
        )
      ),
      uiOutput("deep_dive_empty_effectiveness"),
      lapply(seq_len(APP_CONFIG$maximum_product_count), function(product_id) {
        conditionalPanel(
          condition = product_deep_dive_condition(product_id),
          effectiveness_product_ui(product_id)
        )
      }),
      nav_footer(
        previous_id = "back_effectiveness_conditions",
        previous_label = "Conditions and outcomes",
        next_id = "next_effectiveness_monitoring",
        next_label = "Monitoring"
      )
    )
  ),

  tabPanel(
    title = "Monitoring",
    value = "monitoring",
    div(
      class = "content-shell",
      section_header(
        "6",
        "Product-specific monitoring and follow-up",
        "Specify the minimum monitoring needed for safe routine clinical use rather than the schedule of an early-phase trial."
      ),
      uiOutput("deep_dive_empty_monitoring"),
      lapply(seq_len(APP_CONFIG$maximum_product_count), function(product_id) {
        conditionalPanel(
          condition = product_deep_dive_condition(product_id),
          monitoring_product_ui(product_id)
        )
      }),
      nav_footer(
        previous_id = "back_monitoring_effectiveness",
        previous_label = "Effectiveness and durability",
        next_id = "next_monitoring_review",
        next_label = "Closing and export"
      )
    )
  ),

  tabPanel(
    title = "Review and export",
    value = "review",
    div(
      class = "content-shell",
      section_header(
        "7",
        "Closing assessment and export",
        "Record final reflections, review the products and validation messages, then save the complete session."
      ),
      div(
        class = "panel-card",
        h3("Q15. Final assessment"),
        textAreaInput(
          "closing_uncertain",
          "Which judgments today are most uncertain or most likely to change as evidence develops?",
          rows = 4,
          width = "100%"
        ),
        textAreaInput(
          "closing_missing",
          "Are there important product characteristics, assumptions, or model inputs that were not asked about?",
          rows = 4,
          width = "100%"
        ),
        textAreaInput(
          "closing_other",
          "Is there anything else to add or revise before closing?",
          rows = 4,
          width = "100%"
        ),
        p(strong("Thank you for sharing your professional judgment."))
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
            "Each save creates a separate, non-overwriting revision in the local Box folder containing",
            "the complete JSON record, normalized CSV files, and a validation report."
          )
        ),
        p(
          "Save incomplete work as a draft. Finalize only after expert confirmation and review; validation errors block finalization.",
          class = "help-block"
        ),
        uiOutput("save_destination"),
        div(class = "admin-controls",
            checkboxInput("final_acknowledged", "I have confirmed the responses and reviewed all validation messages.", FALSE),
            textAreaInput("finalization_note", "Explain remaining warnings or missing answers (if any)", rows = 2, width = "100%")),
        div(
          class = "export-controls admin-controls",
          actionButton(
            "save_checkpoint",
            "Save draft to Box folder",
            class = "btn btn-primary"
          ),
          actionButton("finalize_interview", "Finalize interview", class = "btn btn-primary"),
          downloadButton("download_json", "Download complete JSON", class = "btn btn-default"),
          downloadButton("download_bundle", "Download CSV and JSON bundle", class = "btn btn-default")
        ),
        uiOutput("last_saved_path")
      ),
      nav_footer(
        previous_id = "back_review_monitoring",
        previous_label = "Monitoring"
      )
    )
  )
)

server <- function(input, output, session) {
  identity <- reactiveVal(new_session_identity())
  n_products <- reactiveVal(APP_CONFIG$default_product_count)
  last_saved <- reactiveVal("")
  settings <- reactiveVal(read_machine_config())
  recovery <- reactiveVal(list(time = "", error = "", path = ""))
  final_record <- reactiveVal(NULL)
  restoring <- reactiveVal(NULL)
  pending_resume <- reactiveVal(NULL)
  resumed_final <- reactiveVal(FALSE)
  recovery_paths <- reactiveVal(character())
  session$onFlushed(function() {
    updateTextInput(session, "box_directory", value = configured_interview_directory())
    updateTextInput(session, "facilitator_initials", value = settings()$facilitator_id %||% "")
  }, once = TRUE)

  output$n_products <- reactive(n_products())
  outputOptions(output, "n_products", suspendWhenHidden = FALSE)

  active_priority_count <- reactive({
    sum(vapply(
      seq_len(n_products()),
      function(product_id) isTRUE(input[[paste0("product_priority_", product_id)]]),
      logical(1)
    ))
  })

  component_choices <- reactive({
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

    custom <- collect_custom_components(input)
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
    target <- restoring()
    selected_codes <- unique(unlist(lapply(seq_len(APP_CONFIG$maximum_product_count), function(i) {
      id <- paste0("product_components_", i)
      if (!is.null(target)) target[[id]] else input[[id]]
    }), use.names = FALSE))
    for (code in setdiff(selected_codes, unname(choices)))
      choices[[paste0(code, " - Previously selected; review component definition")]] <- code
    choices
  })

  for (product_id in seq_len(APP_CONFIG$maximum_product_count)) {
    local({
      id <- product_id

      observe({
        choices <- component_choices()
        target <- restoring()
        selected <- if (!is.null(target)) target[[paste0("product_components_", id)]] else
          isolate(input[[paste0("product_components_", id)]]) %||% character(0)
        selected <- intersect(as.character(selected), unname(choices))
        updateCheckboxGroupInput(session,
          paste0("product_components_", id),
          choices = choices,
          selected = selected
        )
      })

      heading_text <- reactive({
        label <- clean_text(input[[paste0("product_label_", id)]])[1]
        if (nzchar(label)) paste0("Product ", id, ": ", label) else paste0("Product ", id)
      })

      output[[paste0("product_heading_conditions_", id)]] <- renderText(heading_text())
      output[[paste0("product_heading_effectiveness_", id)]] <- renderText(heading_text())
      output[[paste0("product_heading_monitoring_", id)]] <- renderText(heading_text())

      output[[paste0("effectiveness_definition_", id)]] <- renderUI({
        definition <- collect_outcome_definition(input, id)
        outcome_code <- clean_text(input[[paste0("product_outcome_", id)]])[1]
        outcome_definition_carryover_ui(definition, outcome_code)
      })

      for (outcome_key in c("eradication", "remission")) {
        local({
          outcome <- outcome_key
          output_id <- paste0("probability_feedback_", id, "_", outcome)
          output[[output_id]] <- renderUI({
            prefix <- paste0("p", id, "_prob_", outcome, "_")
            validation <- validate_probability_triplet(
              input[[paste0(prefix, "p5")]],
              input[[paste0(prefix, "p50")]],
              input[[paste0(prefix, "p95")]]
            )
            quantile_feedback_ui(validation)
          })
        })
      }

      output[[paste0("duration_feedback_", id)]] <- renderUI({
        triplet <- collect_duration_triplet(input, id)
        duration_feedback_ui(validate_duration_triplet(triplet))
      })
    })
  }

  output$product_ribbon <- renderUI({
    choices <- component_choices()
    cards <- lapply(seq_len(n_products()), function(product_id) {
      label <- clean_text(input[[paste0("product_label_", product_id)]])[1]
      if (!nzchar(label)) {
        label <- paste0("Product ", product_id)
      }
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
      priority_class <- if (isTRUE(input[[paste0("product_priority_", product_id)]])) {
        "ribbon-product priority"
      } else {
        "ribbon-product"
      }

      div(
        class = priority_class,
        strong(paste0("P", product_id, "  ", label)),
        span(component_summary, title = component_summary),
        span(if (nzchar(outcome)) outcome else "Outcome not set")
      )
    })
    tagList(cards)
  })

  output$priority_status <- renderUI({
    count <- active_priority_count()
    maximum <- APP_CONFIG$maximum_prioritized_products
    if (count == 0L) {
      div(class = "priority-status warning", "Select at least one product for detailed assessment.")
    } else if (count > maximum) {
      div(
        class = "priority-status invalid",
        paste0(count, " selected; reduce to no more than ", maximum, ".")
      )
    } else {
      div(
        class = "priority-status valid",
        paste0(count, " of ", maximum, " detailed-assessment slots selected.")
      )
    }
  })

  no_priority_message <- reactive({
    if (active_priority_count() == 0L) {
      div(
        class = "review-card validation-summary warnings",
        strong("No products are currently selected for detailed assessment."),
        p("Return to Build products and select up to three products to carry forward.")
      )
    }
  })
  output$deep_dive_empty <- renderUI(no_priority_message())
  output$deep_dive_empty_effectiveness <- renderUI(no_priority_message())
  output$deep_dive_empty_monitoring <- renderUI(no_priority_message())

  current_session <- reactive({
    if (!is.null(final_record())) return(final_record())
    id <- identity()
    id$revision_reason <- clean_text(input$revision_reason)[1]
    assemble_session_data(
      input = input,
      n_products = n_products(),
      started_at = id$session_started_at_utc,
      config = APP_CONFIG,
      identity = id
    )
  })

  current_validation <- reactive({
    validate_session_data(current_session(), APP_CONFIG)
  })

  output$review_products <- renderUI({
    data <- current_session()
    choices <- component_choices()
    cards <- lapply(data$products, function(product) {
      component_labels <- names(choices)[match(product$component_codes, unname(choices))]
      component_labels <- sub("^[A-Z] - ", "", component_labels)
      div(
        class = "review-product",
        h4(
          span(class = "product-id-badge", paste0("P", product$product_id)),
          if (nonempty(product$short_label)) product$short_label else "Label missing"
        ),
        tags$dl(
          tags$dt("Components"),
          tags$dd(if (length(component_labels) > 0L) paste(component_labels, collapse = "; ") else "Missing"),
          tags$dt("Outcome"),
          tags$dd(if (nonempty(product$outcome_label)) product$outcome_label else "Missing"),
          tags$dt("Availability"),
          tags$dd(if (nonempty(product$availability_label)) product$availability_label else "Missing"),
          tags$dt("Setting"),
          tags$dd(if (nonempty(product$setting_label)) product$setting_label else "Missing"),
          tags$dt("Detailed"),
          tags$dd(if (isTRUE(product$prioritized)) "Yes" else "No")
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
    settings()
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
    if (n_products() >= APP_CONFIG$maximum_product_count) {
      showNotification(
        paste0("The workspace supports up to ", APP_CONFIG$maximum_product_count, " products."),
        type = "warning"
      )
      return()
    }
    n_products(n_products() + 1L)
  })

  observeEvent(input$remove_product, {
    if (n_products() <= 1L) {
      showNotification("At least one product must remain active.", type = "warning")
      return()
    }
    n_products(n_products() - 1L)
  })

  observeEvent(input$screen_share_mode, {
    session$sendCustomMessage("screenShareMode", isTRUE(input$screen_share_mode))
  }, ignoreInit = FALSE)

  # Recovery, finalization and computer settings are separate from scientific fields.
  source(file.path("R", "server_lifecycle.R"), local = TRUE)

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
    back_conditions_products = "products",
    next_conditions_effectiveness = "effectiveness",
    back_effectiveness_conditions = "conditions",
    next_effectiveness_monitoring = "monitoring",
    back_monitoring_effectiveness = "effectiveness",
    next_monitoring_review = "review",
    back_review_monitoring = "monitoring"
  )

  for (button_id in names(navigation_targets)) {
    local({
      id <- button_id
      target <- navigation_targets[[id]]
      observeEvent(input[[id]], {
        updateNavbarPage(session, "main_nav", selected = target)
      })
    })
  }

  observeEvent(input$next_products_conditions, {
    if (active_priority_count() > APP_CONFIG$maximum_prioritized_products) {
      showNotification(
        paste0(
          "Select no more than ", APP_CONFIG$maximum_prioritized_products,
          " products before continuing."
        ),
        type = "error"
      )
      return()
    }
    updateNavbarPage(session, "main_nav", selected = "conditions")
  })
}

shinyApp(ui = ui, server = server)
