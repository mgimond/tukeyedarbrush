#' @export
#' @import shiny
#' @importFrom graphics par plot rect abline points segments lines box axis boxplot
#' @importFrom stats lm poly predict residuals median sd loess.smooth runif
#' @importFrom grDevices rgb adjustcolor
#' @title Interactive Linked Brushing for Linear & Polynomial Regression
#'
#' @description \code{eda_lm_brush} launches an interactive Shiny application
#'   featuring a 2x2 grid of linked plots accompanying \code{\link[tukeyedar]{eda_lm}}:
#'   a scatter plot with polynomial fit, a residual-dependence plot, a
#'   residual-fit plot, and a jittered variability decomposition plot.
#'
#' @param dat Data frame containing \code{x} and \code{y}.
#' @param x Unquoted column name (or numeric vector if \code{dat} is omitted)
#'   assigned to the x-axis.
#' @param y Unquoted column name (or numeric vector if \code{dat} is omitted)
#'   assigned to the y-axis.
#' @param px Numeric; initial power transformation exponent for \code{x}
#'   (defaults to \code{1}).
#' @param py Numeric; initial power transformation exponent for \code{y}
#'   (defaults to \code{1}).
#' @param poly Integer; initial polynomial order from \code{0} to \code{5}
#'   (defaults to \code{1}).
#' @param tukey Logical; if \code{TRUE}, uses Tukey's power transformation
#'   instead of Box-Cox (defaults to \code{FALSE}).
#' @param base Numeric; base used with \code{log()} when \code{px = 0} or
#'   \code{py = 0} (defaults to \code{exp(1)}).
#' @param grey Numeric; grey level applied to plot borders and axis annotations
#'   (\code{0} to \code{1}, with \code{1} = black).
#' @param xlab Optional x-axis label. Defaults to the name of \code{x}.
#' @param ylab Optional y-axis label. Defaults to the name of \code{y}.
#'
#' @return Launches an interactive Shiny application. When exited via the
#'   \strong{Done} button, invisibly returns a \code{data.frame} of the
#'   currently brushed observations (\code{id}, \code{x}, \code{y},
#'   \code{fitted}, \code{residuals}, \code{fit_centered}), with \code{poly},
#'   \code{px}, \code{py}, and \code{tukey} attributes.
#'
#' @details
#' ![Interactive regression brushing interface](qq_lm_brush_man.png)
#'
#'
#' @seealso \code{\link[tukeyedar]{eda_lm}}, \code{\link[tukeyedar]{plot.eda_lm}},
#'   \code{\link[tukeyedar]{eda_vd}}
#'
#' @examples
#' \dontrun{
#' library(tukeyedar)
#' library(tukeyedarbrush)
#'
#' sel <- eda_lm_brush(mtcars, hp, mpg)
#' sel
#' }

eda_lm_brush <- function(dat, x, y, px = 1, py = 1, poly = 1,
                         tukey = FALSE, base = exp(1), grey = 0.6,
                         xlab = NULL, ylab = NULL) {

  x_name <- if (is.null(xlab)) deparse(substitute(x)) else xlab
  y_name <- if (is.null(ylab)) deparse(substitute(y)) else ylab

  if (!missing(dat)) {
    x_vec <- eval(substitute(x), dat)
    y_vec <- eval(substitute(y), dat)
  } else {
    x_vec <- x
    y_vec <- y
  }

  if (!is.numeric(x_vec) || !is.numeric(y_vec)) {
    stop("'x' and 'y' must be numeric.")
  }

  # Strip missing pairs once up front
  valid <- !is.na(x_vec) & !is.na(y_vec)
  x_raw <- x_vec[valid]
  y_raw <- y_vec[valid]
  if (length(x_raw) < 3) {
    stop("At least 3 complete (non-missing) observation pairs are required.")
  }

  # Deterministic horizontal jitter offsets for Variability Decomposition plot
  n_raw <- length(x_raw)
  set.seed(42)
  jit_res_raw <- runif(n_raw, -0.18, 0.18)
  jit_fit_raw <- runif(n_raw, -0.18, 0.18)

  # UI Layout
  ui <- fluidPage(
    tags$head(tags$style(HTML("
      .well { padding: 10px 12px; }
      .well .form-group { margin-bottom: 8px; }
      #brush_info {
        font-size: 10px;
        line-height: 1.3;
        padding: 6px 8px;
        margin-bottom: 8px;
      }
      @media (min-width: 768px) {
        .container-fluid > .row { display: flex; flex-wrap: nowrap; }
        .container-fluid > .row > .col-sm-3 {
          flex: 0 0 230px; width: 230px; max-width: 230px;
        }
        .container-fluid > .row > .col-sm-9 {
          flex: 1 1 auto; width: auto; min-width: 0;
        }
      }
      .well .checkbox { margin-top: 2px; margin-bottom: 4px; }
    "))),
    titlePanel(paste("Interactive Regression Brushing:", y_name, "~", x_name)),
    sidebarLayout(
      sidebarPanel(
        width = 3,
        actionButton("help_btn", " Instructions", icon = icon("circle-info"),
                     style = "margin-bottom: 5px; width: 100%; margin-top: 2px; font-size: 12px"),
        sliderInput("poly_deg", "Polynomial Order:",
                    min = 0, max = 5, value = poly, step = 1, ticks = TRUE),
        sliderInput("px_power", "X Power (px):",
                    min = -2, max = 2, value = px, step = 0.25, ticks = TRUE),
        sliderInput("py_power", "Y Power (py):",
                    min = -2, max = 2, value = py, step = 0.25, ticks = TRUE),
        checkboxInput("tukey_opt", "Tukey Option", value = tukey),
        checkboxInput("show_loess", "Show Loess Smooth", value = FALSE),
        checkboxInput("show_res_lines", "Show Residual Lines", value = TRUE),
        verbatimTextOutput("brush_info"),
        actionButton("done_btn", "Done", icon = icon("check"),
                     class = "btn-success",
                     style = "width: 100%; margin-top: 2px; font-size: 12px")
      ),
      mainPanel(
        width = 9,
        fluidRow(
          column(6, plotOutput("scatter_plot",
                               brush = brushOpts(id = "scatter_brush", delay = 200,
                                                 delayType = "debounce",
                                                 resetOnNew = FALSE),
                               height = "auto")),
          column(6, plotOutput("rd_plot",
                               brush = brushOpts(id = "rd_brush", delay = 200,
                                                 delayType = "debounce",
                                                 resetOnNew = FALSE),
                               height = "auto"))
        ),
        fluidRow(
          column(6, plotOutput("rf_plot",
                               brush = brushOpts(id = "rf_brush", delay = 200,
                                                 delayType = "debounce",
                                                 resetOnNew = FALSE),
                               height = "auto")),
          column(6, plotOutput("vd_plot",
                               brush = brushOpts(id = "vd_brush", delay = 200,
                                                 delayType = "debounce",
                                                 resetOnNew = FALSE),
                               height = "auto"))
        )
      )
    )
  )

  # Server Logic
  server <- function(input, output, session) {

    # Help Modal
    observeEvent(input$help_btn, {
      showModal(modalDialog(
        title = "Interactive Regression Brushing Instructions",
        tags$div(
          tags$p(tags$b("1. Linked Brushing:"), " Drag a rectangle on any of the four plots to highlight matching observations across all panels."),
          tags$p(tags$b("2. Scatter Plot (Top-Left):"), " Shows the fitted polynomial curve. Selected points display vertical segments connecting each observation to the fitted curve."),
          tags$p(tags$b("3. R-D & R-F Plots (Top-Right / Bottom-Left):"), " Residual-Dependence (residuals vs. X) and Residual-Fit (residuals vs. fitted values) with a robust loess smooth (blue dashed curve)."),
          tags$p(tags$b("4. Variability Decomposition (Bottom-Right):"), " Compares the centered fitted values against the residuals using jittered points."),
          tags$p(tags$b("5. Controls:"), " Adjust polynomial order (0 to 5) and X/Y power transformations, then click Done to return the selected data frame.")
        ),
        easyClose = TRUE,
        footer = modalButton("Close")
      ))
    })

    # Reactive data & model fitting
    data_prep <- reactive({
      px_val <- input$px_power
      py_val <- input$py_power
      tk_val <- input$tukey_opt
      deg    <- input$poly_deg

      xt <- if (px_val != 1) tukeyedar::eda_re(x_raw, p = px_val, tukey = tk_val, base = base) else x_raw
      yt <- if (py_val != 1) tukeyedar::eda_re(y_raw, p = py_val, tukey = tk_val, base = base) else y_raw

      ok <- is.finite(xt) & is.finite(yt)
      xt <- xt[ok]
      yt <- yt[ok]
      jr <- jit_res_raw[ok]
      jf <- jit_fit_raw[ok]

      # Guard against polynomial degree >= unique x values
      max_deg <- max(0L, length(unique(xt)) - 1L)
      eff_deg <- min(deg, max_deg)

      M <- if (eff_deg == 0) {
        lm(yt ~ 1)
      } else {
        lm(yt ~ poly(xt, degree = eff_deg, raw = TRUE))
      }

      fit_vals <- as.numeric(predict(M))
      res_vals <- as.numeric(residuals(M))
      fit_cent <- fit_vals - median(fit_vals, na.rm = TRUE)

      df <- data.frame(
        id           = which(ok),
        x            = xt,
        y            = yt,
        fitted       = fit_vals,
        residuals    = res_vals,
        fit_centered = fit_cent,
        vd_x_res     = 1 + jr,
        vd_x_fit     = 2 + jf
      )

      list(df = df, model = M, eff_deg = eff_deg)
    })

    # Track active brush and persistent selected observation IDs
    active_brush <- reactiveVal(NULL)
    selected_ids <- reactiveVal(integer(0))

    # Clear stale marquee boxes on re-expression while keeping selected_ids() intact
    observeEvent(list(input$px_power, input$py_power, input$tukey_opt), {
      active_brush(NULL)
      session$resetBrush("scatter_brush")
      session$resetBrush("rd_brush")
      session$resetBrush("rf_brush")
      session$resetBrush("vd_brush")
    }, ignoreInit = TRUE)

    # Scatter Plot Brush ----
    observeEvent(input$scatter_brush, {
      if (!is.null(input$scatter_brush)) {
        dp <- data_prep()
        sel <- brushedPoints(dp$df, input$scatter_brush, xvar = "x", yvar = "y")
        active_brush("scatter")
        selected_ids(sel$id)
        session$resetBrush("rd_brush")
        session$resetBrush("rf_brush")
        session$resetBrush("vd_brush")
      } else if (identical(active_brush(), "scatter")) {
        active_brush(NULL)
        selected_ids(integer(0))
      }
    }, ignoreNULL = FALSE)

    # Residual-Dependence Plot Brush ----
    observeEvent(input$rd_brush, {
      if (!is.null(input$rd_brush)) {
        dp <- data_prep()
        sel <- brushedPoints(dp$df, input$rd_brush, xvar = "x", yvar = "residuals")
        active_brush("rd")
        selected_ids(sel$id)
        session$resetBrush("scatter_brush")
        session$resetBrush("rf_brush")
        session$resetBrush("vd_brush")
      } else if (identical(active_brush(), "rd")) {
        active_brush(NULL)
        selected_ids(integer(0))
      }
    }, ignoreNULL = FALSE)

    # Residual-Fit Plot Brush ----
    observeEvent(input$rf_brush, {
      if (!is.null(input$rf_brush)) {
        dp <- data_prep()
        sel <- brushedPoints(dp$df, input$rf_brush, xvar = "fitted", yvar = "residuals")
        active_brush("rf")
        selected_ids(sel$id)
        session$resetBrush("scatter_brush")
        session$resetBrush("rd_brush")
        session$resetBrush("vd_brush")
      } else if (identical(active_brush(), "rf")) {
        active_brush(NULL)
        selected_ids(integer(0))
      }
    }, ignoreNULL = FALSE)

    # Variability Decomposition Plot Brush ----
    observeEvent(input$vd_brush, {
      if (!is.null(input$vd_brush)) {
        dp <- data_prep()
        sel_r <- brushedPoints(dp$df, input$vd_brush, xvar = "vd_x_res", yvar = "residuals")
        sel_f <- brushedPoints(dp$df, input$vd_brush, xvar = "vd_x_fit", yvar = "fit_centered")
        active_brush("vd")
        selected_ids(union(sel_r$id, sel_f$id))
        session$resetBrush("scatter_brush")
        session$resetBrush("rd_brush")
        session$resetBrush("rf_brush")
      } else if (identical(active_brush(), "vd")) {
        active_brush(NULL)
        selected_ids(integer(0))
      }
    }, ignoreNULL = FALSE)

    # Selected observations (filtered by persistent IDs)
    selected_points <- reactive({
      dp <- data_prep()
      dp$df[dp$df$id %in% selected_ids(), , drop = FALSE]
    })

    #   if (is.null(src)) return(df[0, , drop = FALSE])
    #
    #   if (src == "scatter" && !is.null(input$scatter_brush)) {
    #     brushedPoints(df, input$scatter_brush, xvar = "x", yvar = "y")
    #   } else if (src == "rd" && !is.null(input$rd_brush)) {
    #     brushedPoints(df, input$rd_brush, xvar = "x", yvar = "residuals")
    #   } else if (src == "rf" && !is.null(input$rf_brush)) {
    #     brushedPoints(df, input$rf_brush, xvar = "fitted", yvar = "residuals")
    #   } else if (src == "vd" && !is.null(input$vd_brush)) {
    #     sel_r <- brushedPoints(df, input$vd_brush, xvar = "vd_x_res", yvar = "residuals")
    #     sel_f <- brushedPoints(df, input$vd_brush, xvar = "vd_x_fit", yvar = "fit_centered")
    #     df[df$id %in% union(sel_r$id, sel_f$id), , drop = FALSE]
    #   } else {
    #     df[0, , drop = FALSE]
    #   }
    # })

    plotcol <- rgb(1 - grey, 1 - grey, 1 - grey)

    #  Top-Left: Scatter Plot with Fitted Curve ----
    output$scatter_plot <- renderPlot({
      dp <- data_prep()
      df <- dp$df
      sel <- selected_points()

      par(pty = "s", mar = c(4, 4, 3, 1), col = plotcol, col.axis = plotcol, col.lab = plotcol)

      ylim <- range(c(df$y, df$fitted), na.rm = TRUE)
      plot(df$x, df$y, type = "n", ylim = ylim,
           xlab = x_name, ylab = y_name, las = 1,
           main = paste0("Scatter & Fit (poly = ", dp$eff_deg, ")"),
           col.main = plotcol)

      # Mean and +/- 1 SD guides (matching eda_lm)
      abline(v = mean(df$x), col = "grey75")
      abline(h = mean(df$y), col = "grey75")
      abline(v = mean(df$x) + c(-sd(df$x), sd(df$x)), lty = 2, col = "grey85")
      abline(h = mean(df$y) + c(-sd(df$y), sd(df$y)), lty = 2, col = "grey85")

      # Fitted polynomial curve
      line_x <- seq(min(df$x), max(df$x), length.out = 200)
      line_y <- predict(dp$model, newdata = data.frame(xt = line_x))
      lines(line_x, line_y, col = rgb(1, 0.5, 0.5, 0.9), lwd = 1.8)

      points(df$x, df$y, pch = 21, col = "grey50", bg = "grey80", cex = 1.0)

      # Vertical residual segments + orange highlight for brushed points
      if (nrow(sel) > 0) {
        if (isTRUE(input$show_res_lines)) {
          segments(x0 = sel$x, y0 = sel$y, x1 = sel$x, y1 = sel$fitted,
                   col = "darkorange", lty = 2, lwd = 1.3)
        }
        points(sel$x, sel$y, pch = 21, col = "darkred", bg = "orange", cex = 1.3)
      }
      mtext(sprintf("px=%.2g, py=%.2g", input$px_power, input$py_power),
            side = 3, adj = 1, cex = 0.7, col = plotcol)
      box(col = plotcol)
    }, height = function() {
      w <- session$clientData$output_scatter_plot_width
      if (is.null(w)) 340 else min(w, 460)
    })

    # Top-Right: Residual-Dependence Plot ----
    output$rd_plot <- renderPlot({
      dp <- data_prep()
      df <- dp$df
      sel <- selected_points()

      par(pty = "s", mar = c(4, 4, 3, 1), col = plotcol, col.axis = plotcol, col.lab = plotcol)

      plot(df$x, df$residuals, type = "n",
           xlab = x_name, ylab = "Residuals", las = 1,
           main = "Residual-Dependence (R-D)", col.main = plotcol)

      abline(h = 0, lty = 2, col = plotcol)
      if (isTRUE(input$show_loess)) {
        try(lines(loess.smooth(df$x, df$residuals, family = "symmetric", span = 0.7, degree = 1),
                  col = rgb(0.3, 0.3, 1, 1), lwd = 1.7, lty = 2), silent = TRUE)
      }

      points(df$x, df$residuals, pch = 21, col = "grey50", bg = "grey80", cex = 1.0)
      if (nrow(sel) > 0) {
        if (isTRUE(input$show_res_lines)) {
          segments(x0 = sel$x, y0 = sel$residuals, x1 = sel$x, y1 = 0,
                   col = "darkorange", lty = 2, lwd = 1.3)
        }
        points(sel$x, sel$residuals, pch = 21, col = "darkred", bg = "orange", cex = 1.3)
      }
      box(col = plotcol)
    }, height = function() {
      w <- session$clientData$output_rd_plot_width
      if (is.null(w)) 340 else min(w, 460)
    })

    # Bottom-Left: Residual-Fit Plot ----
    output$rf_plot <- renderPlot({
      dp <- data_prep()
      df <- dp$df
      sel <- selected_points()

      par(pty = "s", mar = c(4, 4, 3, 1), col = plotcol, col.axis = plotcol, col.lab = plotcol)

      plot(df$fitted, df$residuals, type = "n",
           xlab = "Fitted values", ylab = "Residuals", las = 1,
           main = "Residual-Fit (R-F)", col.main = plotcol)

      abline(h = 0, lty = 2, col = plotcol)
      if (isTRUE(input$show_loess) && length(unique(df$fitted)) >= 4) {
        if (length(unique(df$fitted)) >= 4) {
          try(lines(loess.smooth(df$fitted, df$residuals, family = "symmetric", span = 0.7, degree = 1),
                    col = rgb(0.3, 0.3, 1, 1), lwd = 1.7, lty = 2), silent = TRUE)
        }
      }

      points(df$fitted, df$residuals, pch = 21, col = "grey50", bg = "grey80", cex = 1.0)
      if (nrow(sel) > 0) {
        if (isTRUE(input$show_res_lines)) {
          segments(x0 = sel$fitted, y0 = sel$residuals, x1 = sel$fitted, y1 = 0,
                   col = "darkorange", lty = 2, lwd = 1.3)
        }
        points(sel$fitted, sel$residuals, pch = 21, col = "darkred", bg = "orange", cex = 1.3)
      }
      box(col = plotcol)
    }, height = function() {
      w <- session$clientData$output_rf_plot_width
      if (is.null(w)) 340 else min(w, 460)
    })

    # Bottom-Right: Variability Decomposition (Boxplots + Brushed Points) ----
    output$vd_plot <- renderPlot({
      dp <- data_prep()
      df <- dp$df
      sel <- selected_points()

      par(pty = "s", mar = c(4, 4, 3, 1), col = plotcol, col.axis = plotcol, col.lab = plotcol)

      ylim <- range(c(df$residuals, df$fit_centered), na.rm = TRUE)
      plot(NA, xlim = c(0.5, 2.5), ylim = ylim, xaxt = "n",
           xlab = "", ylab = "Centered Spread", las = 1,
           main = "Variability Decomposition", col.main = plotcol)
      axis(1, at = c(1, 2), labels = c("Residuals", "Fit (centered)"),
           col = plotcol, col.axis = plotcol)
      abline(h = 0, col = "darkgray", lty = 2)

      boxplot(df$residuals, at = 1, add = TRUE, axes = FALSE,
              col = adjustcolor("lightgray", alpha.f = 0.7),
              border = "grey40", boxwex = 0.45, pch = 20, outcol = "grey50")
      boxplot(df$fit_centered, at = 2, add = TRUE, axes = FALSE,
              col = adjustcolor("grey95", alpha.f = 0.7),
              border = "grey40", boxwex = 0.45, pch = 20, outcol = "grey50")

      if (nrow(sel) > 0) {
        points(sel$vd_x_res, sel$residuals, pch = 21, col = "darkred", bg = "orange", cex = 1.3)
        points(sel$vd_x_fit, sel$fit_centered, pch = 21, col = "darkred", bg = "orange", cex = 1.3)
      }
      box(col = plotcol)
    }, height = function() {
      w <- session$clientData$output_vd_plot_width
      if (is.null(w)) 340 else min(w, 460)
    })

    # Compact Sidebar Summary
    output$brush_info <- renderPrint({
      dp <- data_prep()
      df <- dp$df
      sel <- selected_points()
      if (nrow(sel) == 0) {
        cat("No points selected.\nBrush any of the 4 plots.")
      } else {
        cat(sprintf("Selected: %d / %d\n", nrow(sel), nrow(df)))
        cat(sprintf("X:   [%.2f, %.2f]\n", min(sel$x), max(sel$x)))
        cat(sprintf("Y:   [%.2f, %.2f]\n", min(sel$y), max(sel$y)))
        cat(sprintf("Res: [%.2f, %.2f]", min(sel$residuals), max(sel$residuals)))
      }
    })

    # Invisible Export on Done
    observeEvent(input$done_btn, {
      sel <- selected_points()
      out <- sel[, c("id", "x", "y", "fitted", "residuals", "fit_centered"), drop = FALSE]
      attr(out, "poly")  <- input$poly_deg
      attr(out, "px")    <- input$px_power
      attr(out, "py")    <- input$py_power
      attr(out, "tukey") <- input$tukey_opt
      stopApp(out)
    })
  }

  res <- runApp(shinyApp(ui, server))
  invisible(res)
}
