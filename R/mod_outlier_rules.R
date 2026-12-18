#' Outlier rules module
#'
#' The sidebar of the Outliers tab: a form to add a rule (a test, its
#' variables and thresholds, see `outlier_tests()`), the list of rules with
#' how many rows each flags, and whether a row must break any rule or all
#' of them.
#'
#' "edit" on a rule loads it into the form; changes then apply to the rule
#' as they are made, so the plot follows the thresholds, until "Done
#' editing".
#'
#' @param id Module id.
#' @noRd
mod_outlier_rules_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::h4("Outlier rules", style = "margin-top: 15px;"),
    shiny::uiOutput(ns("round")),
    shiny::uiOutput(ns("rules")),
    shiny::radioButtons(
      ns("combine"), "Flag a row when it breaks:",
      choices = c("Any rule" = "any", "Every rule" = "all"), inline = TRUE
    ),
    shiny::wellPanel(
      style = "padding: 10px;",
      shiny::uiOutput(ns("form_title")),
      shiny::selectizeInput(ns("test"), "Test", choices = outlier_test_choices(),
                            options = list(render = I(test_tooltip_js()))),
      shiny::uiOutput(ns("description")),
      shiny::uiOutput(ns("form_vars")),
      shiny::uiOutput(ns("form_params")),
      shiny::uiOutput(ns("form_side")),
      shiny::uiOutput(ns("form_error")),
      shiny::uiOutput(ns("form_buttons"))
    )
  )
}

#' @param data Reactive data the rules test (after filters and removals).
#' @param vars Reactive named list with the plotted `x` and `y`, the
#'   default variables of a new rule.
#' @param rules Shared rules from `new_outlier_rules()`.
#' @param round Reactive number of the current removal round.
#' @return A list of reactives: `flags` (the `flag_rules()` result) and
#'   `guides` (every rule's `rule_guides()`).
#' @noRd
# how long typing must pause before an edited rule is applied
EDIT_DELAY_MS <- 300

#' JavaScript showing each test's description and caution when the mouse is
#' over it in the test dropdown
#' @noRd
test_tooltip_js <- function() {
  tips <- lapply(outlier_tests(), function(t) paste(c(t$description, t$caution), collapse = " "))
  names(tips) <- vapply(outlier_tests(), `[[`, character(1), "id")
  sprintf(
    "{option: function(item, escape) {
       var tips = %s;
       return '<div title=\"' + escape(tips[item.value] || '') + '\">' + escape(item.label) + '</div>';
     }}",
    jsonlite::toJSON(tips, auto_unbox = TRUE)
  )
}

# shown under the rules: flags are a prompt to look, not proof
OUTLIER_CAUTION <- shiny::helpText(
  "Every test flags some ordinary points by chance, more so in large data, and",
  "each extra rule flags more. Look at flagged points before removing them."
)

mod_outlier_rules_server <- function(id, data, vars, rules, round = shiny::reactive(1)) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    # index of the rule being edited, or NULL when adding
    editing <- shiny::reactiveVal(NULL)
    # the rule the form was last filled from; NULL gives the defaults
    seed <- shiny::reactiveVal(NULL)
    # whether the form shows the edited rule yet: until it does, the inputs
    # may still hold the previous form's values, which must not be applied
    synced <- shiny::reactiveVal(FALSE)

    test <- shiny::reactive(get_outlier_test(shiny::req(input$test)))
    numeric_columns <- shiny::reactive({
      shiny::req(data())
      cols <- user_columns(data())
      cols[vapply(data()[cols], is_plain_numeric, logical(1))]
    })
    # the seed, when it is for the chosen test
    seeded <- function() {
      s <- seed()
      if (!is.null(s) && identical(s$test, input$test)) s
    }
    pick <- function(choices, preferred) {
      preferred <- preferred[preferred %in% choices]
      if (length(preferred)) preferred[1] else choices[1]
    }

    output$form_title <- shiny::renderUI({
      if (is.null(editing())) shiny::strong("Add a rule")
      else shiny::strong(sprintf("Editing rule %d (changes apply as you make them)", editing()))
    })
    output$description <- shiny::renderUI({
      t <- test()
      shiny::tagList(
        shiny::helpText(t$description),
        if (!is.null(t$caution)) shiny::helpText(class = "text-warning", t$caution)
      )
    })

    output$form_vars <- shiny::renderUI({
      t <- test()
      cols <- numeric_columns()
      s <- seeded()
      v <- shiny::isolate(vars())
      if (t$n_vars == 1) {
        shiny::tagList(
          shiny::selectInput(ns("var1"), "Variable", cols,
                             selected = pick(cols, c(s$variables[1], v$x))),
          if (t$needs_order) {
            order_cols <- plot_columns(shiny::isolate(data()))
            shiny::selectInput(ns("order"), "Order by", order_cols,
                               selected = pick(order_cols, s$order))
          }
        )
      } else {
        x <- pick(cols, c(s$variables[1], v$x))
        shiny::tagList(
          shiny::selectInput(ns("var1"), "x", cols, selected = x),
          shiny::selectInput(ns("var2"), if (t$id == "residuals") "y (regressed on x)" else "y",
                             cols, selected = pick(setdiff(cols, x), c(s$variables[2], v$y)))
        )
      }
    })

    output$form_params <- shiny::renderUI({
      t <- test()
      s <- seeded()
      # data-dependent defaults (fixed bounds) follow the variable
      column <- if (any(vapply(t$params, function(p) is.function(p$default), logical(1)))) {
        shiny::req(input$var1)
        shiny::isolate(data())[[input$var1]]
      }
      lapply(t$params, function(p) {
        value <- if (!is.null(s)) s$params[[p$id]]
                 else if (is.function(p$default)) signif(p$default(column), 6)
                 else p$default
        shiny::numericInput(ns(paste0("param_", p$id)), p$label, value,
                            min = p$min, max = p$max, step = p$step)
      })
    })

    output$form_side <- shiny::renderUI({
      t <- test()
      if (!t$sided) return(NULL)
      choices <- if (t$id == "residuals") {
        c("Both" = "both", "Above the line" = "high", "Below the line" = "low")
      } else {
        c("Both" = "both", "High only" = "high", "Low only" = "low")
      }
      s <- seeded()
      shiny::radioButtons(ns("side"), "Flag values", choices, inline = TRUE,
                          selected = if (is.null(s)) "both" else s$side)
    })

    # the rule the form describes, or the reason it is not one
    draft <- shiny::reactive({
      t <- test()
      variables <- c(input$var1, if (t$n_vars == 2) input$var2)
      shiny::req(length(variables) == t$n_vars)
      params <- lapply(t$params, function(p) input[[paste0("param_", p$id)]])
      names(params) <- vapply(t$params, `[[`, character(1), "id")
      tryCatch(
        new_rule(t$id, variables, params, side = if (is.null(input$side)) "both" else input$side,
                 order = input$order, data = data()),
        error = function(e) conditionMessage(e)
      )
    })

    output$form_error <- shiny::renderUI({
      d <- draft()
      if (is.character(d)) return(shiny::p(class = "text-danger", d))
      problem <- rule_warning(data(), d)
      if (!is.null(problem)) shiny::p(class = "text-warning", problem)
    })

    output$form_buttons <- shiny::renderUI({
      if (is.null(editing())) {
        shiny::actionButton(ns("add"), "Add rule", icon = shiny::icon("plus"), width = "100%")
      } else {
        shiny::actionButton(ns("done"), "Done editing", icon = shiny::icon("check"), width = "100%")
      }
    })

    shiny::observeEvent(input$add, {
      d <- draft()
      if (is.character(d)) return(shiny::showNotification(d, type = "warning"))
      rules$add(d)
    })

    stop_editing <- function() {
      editing(NULL)
      seed(NULL)
      synced(FALSE)
    }
    shiny::observeEvent(input$done, stop_editing())

    shiny::observeEvent(input$edit, {
      i <- as.integer(input$edit)
      r <- rules$rules()
      if (is.na(i) || i < 1 || i > length(r)) return()
      editing(i)
      synced(FALSE)
      seed(r[[i]])
      shiny::updateSelectInput(session, "test", selected = r[[i]]$test)
    })

    # The form shows the edited rule once its draft matches it. This is
    # checked when either changes: a browser does not resend inputs whose
    # values did not change, so the draft may already match when "edit" is
    # clicked.
    shiny::observe({
      s <- seed()
      d <- draft()
      if (!is.null(s) && identical(d, s)) synced(TRUE)
    })
    # While editing, apply the form to the rule as it changes, once typing
    # pauses: every change reruns every rule and redraws the plot, so typing
    # "3.5" should not do it three times.
    settled <- shiny::debounce(draft, EDIT_DELAY_MS)
    shiny::observeEvent(settled(), {
      i <- editing()
      d <- settled()
      if (is.null(i) || is.character(d) || !shiny::isolate(synced())) return()
      rules$replace(i, d)
    })

    shiny::observeEvent(input$remove, {
      i <- as.integer(input$remove)
      if (!isTRUE(rules$remove(i))) return()
      e <- editing()
      if (!is.null(e)) {
        if (e == i) stop_editing() else if (e > i) editing(e - 1)
      }
    })

    shiny::observeEvent(input$combine, rules$set_combine(input$combine), ignoreInit = TRUE)
    shiny::observeEvent(rules$combine(), {
      if (!identical(input$combine, rules$combine())) {
        shiny::updateRadioButtons(session, "combine", selected = rules$combine())
      }
    })
    # a new dataset or a loaded session replaces the rules
    shiny::observeEvent(rules$rules(), {
      e <- editing()
      if (!is.null(e) && e > length(rules$rules())) stop_editing()
    })

    flags <- shiny::reactive({
      shiny::req(data())
      flag_rules(data(), rules$rules(), rules$combine())
    })
    guides <- shiny::reactive({
      shiny::req(data())
      unlist(lapply(rules$rules(), function(r) rule_guides(data(), r)), recursive = FALSE)
    })

    output$round <- shiny::renderUI({
      if (length(rules$rules()) == 0) return(NULL)
      shiny::helpText(sprintf("Round %d: %s flagged.", round(), rows_label(length(flags()$ids))))
    })

    output$rules <- shiny::renderUI({
      r <- rules$rules()
      if (length(r) == 0) {
        return(shiny::helpText("No rules yet. Add one below; flagged points turn red on the plot."))
      }
      counts <- flags()$counts
      link <- function(input_id, i, label) {
        shiny::tags$a(
          href = "#", label,
          onclick = sprintf("Shiny.setInputValue('%s', %d, {priority: 'event'}); return false;",
                            ns(input_id), i)
        )
      }
      shiny::tagList(lapply(seq_along(r), function(i) {
        shiny::div(
          class = "cherry-rule",
          style = if (identical(editing(), i)) "font-weight: bold;",
          sprintf("%d. %s (%s) ", i, describe_rule(r[[i]]), rows_label(counts[i])),
          link("edit", i, "edit"), " | ", link("remove", i, "remove"),
          {
            problem <- rule_warning(data(), r[[i]])
            if (!is.null(problem)) shiny::div(class = "text-warning", style = "font-weight: normal;", problem)
          }
        )
      }), OUTLIER_CAUTION)
    })

    list(flags = flags, guides = guides)
  })
}
