# Read-only monitoring. Poll for new persistent snapshots and display verified
# progress and estimates through optional Shiny.

#' Monitor published validation progress
#'
#' Open a read-only Shiny monitor for a persistent validation store.
#'
#' @inheritParams read_validation_run
#' @inheritParams estimate_performance
#' @param refresh Positive polling interval in seconds.
#' @return A Shiny app object. Print it in an interactive session, or pass it
#'   to `shiny::runApp()`. Requires the optional shiny and ggplot2 packages.
#' @details Use a separate R session and a trusted store. A directory listing
#'   signals when to call [read_validation_run()]. Only verified snapshots
#'   supply results. If a refresh fails, the last verified snapshot remains
#'   visible with a stale warning. The Verify again button rechecks the
#'   store even when the publication listing has not changed.
#'   Published attempt status and elapsed time describe durable evidence.
#'   No writer liveness or live job states are inferred.
#'
#'   Supply metrics and weights as for [estimate_performance()]. Scores use
#'   pooled available-case assessment. The optional common-task
#'   view selects tasks eligible with positive mass for the chosen metric and
#'   solution in every model. Models can still assign different weights to
#'   those tasks. The table shows metric-specific expected and retained mass
#'   and any mass excluded by task selection. Interim estimates may be biased
#'   even in the common-task view because publication can depend on dispatch
#'   order, computation cost, prediction difficulty and failure. Progress and
#'   performance displays give no evidence of statistical precision.
#' @seealso [run_validation()], [reproducibility_report()]
#' @examples
#' \dontrun{
#' # Writer session. Choose a new path in a shared local directory.
#' d <- data.frame(x = 1:6, y = 0, z = (1:6)^2)
#' design <- validation_design(d, c("x", "y"), partitions = list(
#'   list(train = 1:4, test = 5:6), list(train = 3:6, test = 1:2)))
#' models <- list(mean = model_spec(stats::lm, formula = z ~ 1),
#'                trend = model_spec(stats::lm, formula = z ~ x))
#' run_validation(design, models, seed = 41L, execution = list(
#'   budget = list(jobs = 2L), storage = list(path = "validation-run", jobs = 1L)))
#'
#' # Reader session. Use the same path while the writer runs or afterwards.
#' monitor_validation("validation-run")
#' }
#' @export
monitor_validation <- function(path, weights = list(), metrics = c("rmse", "mae"),
                               refresh = 15, event = NULL, threshold = 0.5) {
  if (!requireNamespace("shiny", quietly = TRUE) || !requireNamespace("ggplot2", quietly = TRUE)) {
    stop("monitor_validation() requires the optional shiny and ggplot2 packages.")
  }
  if (!prediction_label(path)) {
    stop("Supply one validation store directory.")
  }
  if (!performance_numeric(refresh) || length(refresh) != 1L || !is.finite(refresh) || refresh <= 0 ||
      refresh > .Machine$integer.max / 1000) {
    stop("Supply a finite positive refresh interval in seconds.")
  }
  metric_names <- names(performance_metric_specs(metrics))
  metrics <- stats::setNames(as.list(metrics), metric_names)
  if (!is.list(weights) || is.object(weights) ||
      (length(weights) && (is.null(names(weights)) || "unweighted" %in% names(weights)))) {
    stop("Supply a named list of assessment weights. The name 'unweighted' is reserved.")
  }
  shift_keys(c("unweighted", names(weights)), "Weight solution names")
  path <- normalizePath(path.expand(path), winslash = "/", mustWork = FALSE)
  solutions <- c("unweighted", names(weights))
  ui <- shiny::fluidPage(
    shiny::titlePanel("Validation monitor"),
    shiny::uiOutput("publication"),
    shiny::actionButton("verify", "Verify again"),
    shiny::tableOutput("progress"),
    shiny::h3("Interim performance"),
    shiny::div(class = "alert alert-warning", role = "note",
      shiny::strong("Interim estimates may be biased. "),
      "Models can cover different tasks. Common tasks can still have different weights ",
      "and do not remove selection bias. The scores do not measure statistical precision."),
    shiny::fluidRow(
      shiny::column(4, shiny::selectInput("metric", "Metric", metric_names)),
      shiny::column(4, shiny::selectInput("solution", "Assessment weights", solutions)),
      shiny::column(4, shiny::selectInput("population", "Assessment tasks",
        c("Per model" = "model", "Common to all models" = "common")))),
    shiny::textOutput("assessment_notice"),
    shiny::tableOutput("scores"),
    shiny::plotOutput("chart", height = "300px")
  )
  shiny::shinyApp(ui, function(input, output, session) {
    snapshot <- shiny::reactiveVal(NULL)
    read_error <- shiny::reactiveVal(NULL)
    seen <- NULL
    verified_click <- NULL

    shiny::observe({
      shiny::invalidateLater(refresh * 1000, session)
      click <- input$verify
      files <- validation_checkpoint_files(path)
      if (identical(files, seen) && identical(click, verified_click)) {
        return()
      }
      seen <<- files
      verified_click <<- click
      run <- tryCatch(read_validation_run(path), error = identity)
      previous <- shiny::isolate(snapshot())$storage
      if (inherits(run, "error")) {
        read_error(conditionMessage(run))
      } else if (!is.null(previous) &&
                 !any(endsWith(basename(files), paste0("-", previous$snapshot_id, ".rds")))) {
        read_error("The previously verified checkpoint is missing from the store.")
      } else {
        read_error(NULL)
        if (!identical(previous$snapshot_id, run$storage$snapshot_id)) {
          snapshot(run)
        }
      }
    })

    progress <- shiny::reactive(monitor_progress(shiny::req(snapshot())$storage$jobs))
    output$publication <- shiny::renderUI({
      run <- snapshot()
      error <- read_error()
      notice <- if (!is.null(error)) {
        label <- if (is.null(run)) {
          "No verified snapshot. "
        } else {
          "Stale snapshot. "
        }
        shiny::div(class = "alert alert-danger", role = "alert",
          shiny::strong(label), "Verification failed. ", error)
      }
      if (is.null(run)) {
        return(notice)
      }
      storage <- run$storage
      elapsed <- storage$attempt$elapsed_seconds
      counts <- progress()[1L, ]
      incomplete <- any(storage$jobs$state != "success") ||
        any(storage$coverage$primary_available_mass < storage$coverage$expected_mass)
      shiny::tagList(notice,
        shiny::p(if (incomplete) {
            shiny::strong("Incomplete job or primary prediction coverage. ")
          },
          "Published attempt status ", storage$attempt$status, ". ",
          if (!is.null(elapsed)) {
            sprintf("Recorded elapsed time %.1f s. ", elapsed)
          },
          "Live worker state is unavailable."),
        shiny::p("Checkpoint ", storage$checkpoint, " \u00b7 Snapshot ",
          shiny::code(storage$snapshot_id, style = "overflow-wrap:anywhere;")),
        shiny::p(sprintf("Published job records: %d / %d ", counts$Published, counts$Intended),
          shiny::tags$progress(value = counts$Published, max = counts$Intended)))
    })
    output$progress <- shiny::renderTable(progress(), digits = 0L)

    # Subset the supplied weighting alternatives to the display selection and
    # evaluate the verified snapshot with the selected metric.
    assess <- function(tasks = NULL) {
      selected <- weights[intersect(input$solution, names(weights))]
      model_call(function() estimate_performance(snapshot(), metrics[input$metric],
        weights = selected, missing = "available", tasks = tasks, event = event, threshold = threshold))
    }
    per_model <- shiny::reactive({
      shiny::req(snapshot(), input$metric %in% metric_names, input$solution %in% solutions)
      assess()
    })
    display <- shiny::reactive({
      result <- per_model()
      if (identical(input$population, "common") && !is.null(result$value)) {
        tasks <- monitor_common_tasks(result$value, input$metric, input$solution)
        if (!length(tasks)) {
          result$notice <- "No common eligible positive-mass tasks across all models for this selection."
        } else {
          result <- assess(tasks)
        }
      }
      result
    })
    scores <- shiny::reactive({
      result <- display()
      rows <- result$value$estimates
      if (is.null(result$notice) && !is.null(rows)) {
        rows[rows$solution == input$solution, , drop = FALSE]
      }
    })
    output$assessment_notice <- shiny::renderText({
      result <- display()
      assessment <- result$value
      errors <- vapply(names(assessment$models), function(model) {
        message <- assessment$status[[model]]$error$message
        if (is.null(message)) {
          message <- assessment$weight_conditions[[model]][[input$solution]]
        }
        if (is.null(message)) {
          return("")
        }
        paste0(model, ": ", message)
      }, character(1))
      warnings <- vapply(result$phase$warnings, `[[`, character(1), "message")
      paste(c(result$phase$error$message, result$notice, errors[nzchar(errors)], warnings), collapse = " ")
    })
    output$scores <- shiny::renderTable({
      rows <- shiny::req(scores())
      data.frame(Model = rows$model, Estimate = rows$estimate, "Expected mass" = rows$expected_mass,
        "Retained mass" = rows$retained_mass, "Mass outside selected tasks" = rows$comparison_excluded_mass,
        Status = rows$status, check.names = FALSE)
    }, digits = 4L)
    output$chart <- shiny::renderPlot({
      rows <- scores()
      shiny::validate(shiny::need(any(is.finite(rows$estimate)), "No finite estimates for this selection."))
      finite <- rows[is.finite(rows$estimate), , drop = FALSE]
      ggplot2::ggplot(finite, ggplot2::aes(x = .data$estimate, y = .data$model)) +
        ggplot2::geom_col(fill = "#275f83") +
        ggplot2::labs(x = input$metric, y = NULL) +
        ggplot2::theme_minimal()
    })
  })
}

# Summarize durable job states for all models and each model so the display
# reflects the chosen snapshot.
monitor_progress <- function(jobs) {
  # Count intended, published, successful and unresolved jobs in the supplied
  # snapshot rows.
  summarize <- function(rows) {
    state <- rows$state
    data.frame(Intended = nrow(rows), Published = sum(!is.na(rows$record_id)),
      Successful = sum(state == "success"), Failed = sum(state %in% c("fit_failed", "prediction_failed")),
      Quarantined = sum(state == "quarantined"), "Unresolved review" = sum(state == "unresolved_review"),
      Unreturned = sum(state == "unreturned"), check.names = FALSE)
  }
  models <- unique(jobs$model)
  counts <- c(list(summarize(jobs)), lapply(models, function(model) summarize(jobs[jobs$model == model, ])))
  cbind(Model = c("Overall", models), do.call(rbind, counts))
}

# Find task IDs with eligible mass shared among the models for the selected
# assessment solution.
monitor_common_tasks <- function(assessment, metric, solution) {
  keys <- lapply(assessment$models, function(result) {
    mass <- result$masses[[solution]]$expected_mass
    if (!is.null(mass)) {
      result$selection$task_id[result$metric_eligibility[[metric]] & result$selection$selected & mass > 0]
    }
  })
  Reduce(intersect, keys)
}
