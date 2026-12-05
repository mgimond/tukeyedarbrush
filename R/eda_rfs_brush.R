#' @export
#' @import shiny
#' @importFrom graphics par plot rect abline points segments lines polygon grid axis box title mtext
#' @importFrom stats quantile median ave model.frame
#' @importFrom grDevices rgb adjustcolor
#' @title Interactive Linked Brushing for Residual-Fit Spread (RFS) Plots
#'
#' @description \code{eda_rfs_brush} launches an interactive Shiny application
#'   linking a raw data view (jitter plot for univariate grouped data, or scatter
#'   plot with fitted model for bivariate regressions) to side-by-side
#'   Residual-Fit Spread quantile panels.
#'
#' @param dat A univariate data frame, or a fitted model object of class
#'   \code{lm}, \code{eda_lm}, or \code{eda_rline}.
#' @param x Unquoted continuous variable column (if \code{dat} is a data frame).
#' @param grp Unquoted categorical grouping column (if \code{dat} is a data frame).
#' @param p Numeric; initial power transformation exponent passed to
#'   \code{\link[tukeyedar]{eda_re}} (applies to univariate data frames only;
#'   defaults to \code{1}).
#' @param tukey Logical; initial setting for Tukey power transformation vs Box-Cox
#'   (applies to univariate data frames only; defaults to \code{FALSE}).
#' @param base Numeric; base used with \code{log()} when \code{p = 0}
#'   (defaults to \code{exp(1)}).
#' @param stat Summary statistic function used to fit group locations and
#'   center fitted values: \code{mean} (default) or \code{median}.
#' @param inner Fraction of inner residuals highlighted when \code{q = TRUE}
#'   and used to compute the residual spread (defaults to \code{0.9}).
#' @param q Logical; if \code{TRUE}, shades the inner \code{inner} quantile
#'   region on both RFS panels (defaults to \code{TRUE}).
#' @param qtype Integer between 1 and 9 specifying the quantile algorithm
#'   (defaults to \code{5}).
#' @param grey Grey level applied to plot borders and axis annotations
#'   (\code{0} to \code{1}, with \code{1} = black).
#' @param xlab Optional label for the grouping/predictor axis in the raw data plot.
#' @param ylab Optional label for the response variable.
#'
#' @details
#' For bivariate models (\code{lm}, \code{eda_lm}, or \code{eda_rline}), enabling
#' \code{Show Inner 90\% Region} (\code{q = TRUE}) draws a diagonal shaded ribbon
#' around the fitted line on the scatter plot, bounded by the lower and upper
#' quantiles of the \strong{residuals} (\code{inner = 0.9} by default). This
#' directly mirrors the horizontal residual band in the RFS panels so you can
#' see which observations fall inside or outside the core residual spread.
#'
#' \bold{Comparison with \code{\link[tukeyedar]{eda_lm}}:} Note that this ribbon
#' differs from the shaded region in \code{eda_lm(..., q = TRUE)}. Whereas
#' \code{eda_rfs_brush} shades a conditional band around the fitted model based
#' on the inner fraction of residuals, \code{eda_lm} draws axis-aligned
#' rectangles covering the marginal inner quantiles of \code{x} and \code{y}
#' separately (68\% by default, for comparison with \eqn{\pm 1} SD lines).
#'
#' @return Launches an interactive Shiny application in the default web browser or
#'   RStudio viewer pane. When exited via the \strong{Done (Return Selection)}
#'   button, invisibly returns a \code{data.frame} of the currently brushed
#'   observations containing:
#'   \itemize{
#'     \item \code{id}: Integer observation index.
#'     \item \code{raw_x} and \code{raw_y}: Predictor/group and response values.
#'     \item \code{group}: Group label (for univariate data frames).
#'     \item \code{fit_centered}: Fitted value minus the centering statistic.
#'     \item \code{residual}: Observation residual (\code{y - fit}).
#'     \item \code{f_fit} and \code{f_res}: Fractional f-values in each RFS panel.
#'   }
#'   If no points are brushed, a 0-row \code{data.frame} is returned.
#'
#' @seealso \code{\link[tukeyedar]{eda_rfs}}, \code{\link{eda_qq_dens_brush}},
#'   \code{\link{eda_sym_brush}}
#'
#' @examples
#' \dontrun{
#' library(tukeyedar)
#' library(tukeyedarbrush)
#' library(shiny)
#'
#' # Univariate grouped example
#' sel1 <- eda_rfs_brush(mtcars, mpg, cyl)
#'
#' # Bivariate regression example
#' M1 <- eda_lm(mtcars, hp, mpg)
#' sel2 <- eda_rfs_brush(M1)
#' }

eda_rfs_brush <- function(dat, x = NULL, grp = NULL, p = 1, tukey = FALSE,
                          base = exp(1), stat = mean, inner = 0.9, q = TRUE,
                          qtype = 5, grey = 0.6, xlab = NULL, ylab = NULL) {

  if (!(inherits(dat, "data.frame") || inherits(dat, "eda_lm") ||
        inherits(dat, "lm") || inherits(dat, "eda_rline"))) {
    stop("Input 'dat' must be of class data.frame, lm, eda_lm, or eda_rline.")
  }

  stat_init <- as.character(substitute(stat))
  if (!stat_init %in% c("mean", "median")) {
    stop("'stat' must be either mean or median (unquoted).")
  }

  is_univariate <- inherits(dat, "data.frame")
  caller_env <- parent.frame()

  # Extract raw inputs once so NSE works cleanly inside reactive blocks
  if (is_univariate) {
    x_expr   <- substitute(x)
    grp_expr <- substitute(grp)
    if (missing(x) || missing(grp)) {
      stop("For a data.frame, both 'x' and 'grp' must be specified.")
    }
    x_name   <- if (is.null(ylab)) deparse(x_expr) else ylab
    grp_name <- if (is.null(xlab)) deparse(grp_expr) else xlab

    raw_y_vec <- eval(x_expr, dat, caller_env)
    raw_grp   <- eval(grp_expr, dat, caller_env)

    keep <- !is.na(raw_y_vec) & !is.na(raw_grp)
    raw_y_vec <- raw_y_vec[keep]
    raw_grp   <- as.factor(raw_grp[keep])
    raw_grp   <- droplevels(raw_grp)

    # Fix jitter positions once so points do not jump on brush updates
    set.seed(42)
    raw_x_jitter <- jitter(as.numeric(raw_grp), amount = 0.12)
    title_str <- paste("Interactive RFS Brushing:", x_name, "by", grp_name)
  } else {
    if (inherits(dat, "lm")) {
      mf <- model.frame(dat)
      raw_y_vec <- mf[[1]]
      raw_x_vec <- if (ncol(mf) >= 2) mf[[2]] else dat$fitted.values
      x_name <- if (is.null(xlab)) (if (ncol(mf) >= 2) names(mf)[2] else "Fitted") else xlab
      y_name <- if (is.null(ylab)) names(mf)[1] else ylab
      fit_fixed <- dat$fitted.values
      res_fixed <- dat$residuals
    } else if (inherits(dat, "eda_lm")) {
      raw_x_vec <- dat$data[[1]]
      raw_y_vec <- dat$data[[2]]
      x_name <- if (is.null(xlab)) names(dat$data)[1] else xlab
      y_name <- if (is.null(ylab)) names(dat$data)[2] else ylab
      fit_fixed <- dat$fitted.values
      res_fixed <- dat$residuals
    } else {
      # eda_rline
      raw_x_vec <- dat$x
      raw_y_vec <- dat$y
      x_name <- if (is.null(xlab)) dat$xlab else xlab
      y_name <- if (is.null(ylab)) dat$ylab else ylab
      fit_fixed <- dat$fitted.values
      res_fixed <- dat$residuals
    }
    title_str <- paste("Interactive RFS Brushing:", y_name, "~", x_name)
  }

  # UI Layout ----
  ui <- fluidPage(
    titlePanel(title_str),
    sidebarLayout(
      sidebarPanel(
        width = 3,
        if (is_univariate) {
          tagList(
            sliderInput("p_power", "Power Transformation (p):",
                        min = -2, max = 2, value = p, step = 0.25, ticks = TRUE),
            checkboxInput("tukey_opt", "Tukey Power Transformation", value = tukey)
          )
        },
        radioButtons("stat_opt", "Centering Statistic:",
                     choices = c("Mean" = "mean", "Median" = "median"),
                     selected = stat_init, inline = FALSE),
        checkboxInput("q_opt", paste0("Show Inner ", round(inner * 100), "% Region"),
                      value = q),
        hr(),
        verbatimTextOutput("brush_info"),
        actionButton("done_btn", "Done", icon = icon("check"),
                     class = "btn-primary", style = "width: 100%; margin-top: 10px;"),
        actionButton("help_btn", " Instructions", icon = icon("circle-info"),
                     style = "margin-bottom: 15px; width: 100%;")
      ),
      mainPanel(
        width = 9,
        fluidRow(
          # column(5, plotOutput("raw_plot", brush = "raw_brush", height = "460px")),
          # column(3, plotOutput("fit_plot", brush = "fit_brush", height = "460px")),
          # column(4, plotOutput("res_plot", brush = "res_brush", height = "460px"))
          column(5, plotOutput("raw_plot", brush = "raw_brush", height = "460px")),
          column(4, style = "padding-right: 0;",
                 plotOutput("fit_plot", brush = "fit_brush", height = "460px")),
          column(3, style = "padding-left: 0;",
                 plotOutput("res_plot", brush = "res_brush", height = "460px"))

        )
      )
    )
  )

  # Server Logic ----
  server <- function(input, output, session) {

    # Track currently brushed observation IDs across all 3 panels
    active_ids <- reactiveVal(integer(0))

    help_modal <- function() {
      modalDialog(
        title = "Interactive Residual-Fit Spread (RFS) Instructions",
        tags$div(
          tags$p(tags$b("1. Raw Data (Left):"), " Shows the observed data by group (jittered) or against the predictor with the fitted model line."),
          tags$p(tags$b("2. RFS Panels (Right):"), " Each observation is decomposed into its centered fitted value (Fit minus stat) and its residual, plotted as side-by-side quantile plots on a shared y-axis."),
          tags$p(tags$b("3. Three-Way Linked Brushing:"), " Drag a selection box on any of the three panels to highlight the matching observations in orange across all views."),
          tags$p(tags$b("4. Spread Comparison:"), " Compare the vertical span of the fitted values to the inner spread of the residuals to gauge how much variability the model explains."),
          tags$p(tags$b("5. Export Selection:"), " Click Done to close the window and invisibly return the brushed observations as a data frame.")
        ),
        easyClose = TRUE,
        footer = modalButton("Close")
      )
    }

    observeEvent(input$help_btn, {
      showModal(help_modal())
    })

    # Reactive data preparation
    data_prep <- reactive({
      stat_fn <- if (input$stat_opt == "median") median else mean

      if (is_univariate) {
        p_val <- input$p_power
        y_trans <- if (p_val != 1) {
          tukeyedar::eda_re(raw_y_vec, p = p_val, tukey = input$tukey_opt, base = base)
        } else {
          raw_y_vec
        }
        valid <- is.finite(y_trans)
        y_use <- y_trans[valid]
        g_use <- droplevels(raw_grp[valid])
        x_use <- raw_x_jitter[valid]

        fit_val <- ave(y_use, g_use, FUN = stat_fn)
        res_val <- y_use - fit_val
        fit_c   <- fit_val - stat_fn(y_use)
      } else {
        y_use   <- raw_y_vec
        x_use   <- raw_x_vec
        g_use   <- rep(NA_character_, length(y_use))
        fit_val <- fit_fixed
        res_val <- res_fixed
        fit_c   <- fit_val - stat_fn(fit_val)
      }

      n_obs <- length(y_use)
      f_fit <- (rank(fit_c, ties.method = "first") - 0.5) / n_obs
      f_res <- (rank(res_val, ties.method = "first") - 0.5) / n_obs

      df <- data.frame(
        id           = seq_len(n_obs),
        raw_x        = x_use,
        raw_y        = y_use,
        group        = as.character(g_use),
        fit_val      = fit_val,
        fit_centered = fit_c,
        residual     = res_val,
        f_fit        = f_fit,
        f_res        = f_res,
        stringsAsFactors = FALSE
      )

      b.val <- c((1 - inner) / 2, 1 - (1 - inner) / 2)
      qy <- quantile(df$residual, b.val, type = qtype, na.rm = TRUE)
      res_spd <- diff(qy)
      fit_spd <- diff(range(df$fit_centered, na.rm = TRUE))
      tot_spd <- fit_spd + res_spd

      list(
        df      = df,
        b.val   = b.val,
        qy      = qy,
        res_spd = res_spd,
        fit_spd = fit_spd,
        pct_fit = if (tot_spd > 0) (fit_spd / tot_spd) * 100 else 0,
        pct_res = if (tot_spd > 0) (res_spd / tot_spd) * 100 else 0,
        ylim_rfs = range(c(df$fit_centered, df$residual), na.rm = TRUE)
      )
    })

    # Three-way brush observers (resetting the other two brushes when one is used)
    observeEvent(input$raw_brush, {
      if (!is.null(input$raw_brush)) {
        sel <- brushedPoints(data_prep()$df, input$raw_brush,
                             xvar = "raw_x", yvar = "raw_y")
        active_ids(sel$id)
        session$resetBrush("fit_brush")
        session$resetBrush("res_brush")
      }
    })

    observeEvent(input$fit_brush, {
      if (!is.null(input$fit_brush)) {
        sel <- brushedPoints(data_prep()$df, input$fit_brush,
                             xvar = "f_fit", yvar = "fit_centered")
        active_ids(sel$id)
        session$resetBrush("raw_brush")
        session$resetBrush("res_brush")
      }
    })

    observeEvent(input$res_brush, {
      if (!is.null(input$res_brush)) {
        sel <- brushedPoints(data_prep()$df, input$res_brush,
                             xvar = "f_res", yvar = "residual")
        active_ids(sel$id)
        session$resetBrush("raw_brush")
        session$resetBrush("fit_brush")
      }
    })

    selected_df <- reactive({
      df <- data_prep()$df
      ids <- active_ids()
      df[df$id %in% ids, , drop = FALSE]
    })

    # Left Panel: Raw Data View
    output$raw_plot <- renderPlot({
      dp <- data_prep()
      df <- dp$df
      sel <- selected_df()
      plotcol <- rgb(1 - grey, 1 - grey, 1 - grey)

      par(mar = c(4, 4, 3, 1), col = plotcol, col.axis = plotcol, col.lab = plotcol)

      if (is_univariate) {
        g_fac <- factor(df$group, levels = levels(raw_grp))
        xlim_raw <- c(0.5, length(levels(g_fac)) + 0.5)
        plot(df$raw_x, df$raw_y, type = "n", xlim = xlim_raw,
             ylim = range(df$raw_y, na.rm = TRUE),
             xaxt = "n", las = 1, xlab = grp_name, ylab = x_name,
             main = paste("Observed:", x_name), col.main = plotcol)
        axis(1, at = seq_along(levels(g_fac)), labels = levels(g_fac),
             col = plotcol, col.axis = plotcol)

        points(df$raw_x, df$raw_y, pch = 21, col = "grey50", bg = "grey80", cex = 1.0)
        if (nrow(sel) > 0) {
          points(sel$raw_x, sel$raw_y, pch = 21, col = "black", bg = "orange", cex = 1.3)
        }

        # Group stat markers
        grp_stats <- tapply(df$raw_y, g_fac,
                            if (input$stat_opt == "median") median else mean)
        points(seq_along(grp_stats), grp_stats, pch = 21,
               col = "firebrick", bg = "bisque", cex = 1.5, lwd = 1.5)
      } else {
        plot(df$raw_x, df$raw_y, type = "n", las = 1,
             xlab = x_name, ylab = y_name,
             main = paste("Observed:", y_name, "vs", x_name), col.main = plotcol)
        ord <- order(df$raw_x)

        x_ord <- df$raw_x[ord]
        f_ord <- df$fit_val[ord]

        # Draw matching ribbon on scatterplot
        if (input$q_opt) {
          polygon(
            c(x_ord, rev(x_ord)),
            c(f_ord + dp$qy[1], rev(f_ord + dp$qy[2])),
            col = rgb(0, 0, 0, 0.05), border = NA
          )
        }

        lines(x_ord, f_ord, col = "firebrick", lwd = 1.8)
        points(df$raw_x, df$raw_y, pch = 21, col = "grey50", bg = "grey80", cex = 1.0)
        if (nrow(sel) > 0) {
          segments(sel$raw_x, sel$fit_val, sel$raw_x, sel$raw_y,
                   col = "darkorange", lty = 2, lwd = 1.2)
          points(sel$raw_x, sel$raw_y, pch = 21, col = "black", bg = "orange", cex = 1.3)
        }
      }
      box(col = plotcol)
    })

    # Middle Panel: Fit minus stat
    output$fit_plot <- renderPlot({
      dp <- data_prep()
      df <- dp$df
      sel <- selected_df()
      plotcol <- rgb(1 - grey, 1 - grey, 1 - grey)
      xtics <- c(0, 0.25, 0.5, 0.75, 1)

      #par(mar = c(4, 3.5, 3, 0.5), col = plotcol, col.axis = plotcol, col.lab = plotcol)
      par(mar = c(4, 3.8, 3, 0), col = plotcol, col.axis = plotcol, col.lab = plotcol)
      plot(df$f_fit, df$fit_centered, type = "n",
           xlim = c(0, 1), ylim = dp$ylim_rfs,
           xaxt = "n", las = 1, xlab = "f-value", ylab = "",
           main = paste("Fit minus", input$stat_opt), col.main = plotcol)
      axis(1, at = xtics, col = plotcol, col.axis = plotcol)
      grid(nx = NA, ny = NULL)
      abline(v = xtics, lty = "dotted", col = "lightgray")

      if (input$q_opt) {
        sq <- par("usr")
        rect(sq[1], dp$qy[1], sq[2], dp$qy[2], col = rgb(0, 0, 0, 0.05), border = NA)
      }

      points(df$f_fit, df$fit_centered, pch = 21, col = "grey50", bg = "grey80", cex = 1.0)
      if (nrow(sel) > 0) {
        points(sel$f_fit, sel$fit_centered, pch = 21, col = "darkred", bg = "orange", cex = 1.3)
      }
      box(col = plotcol)
    })

    # Right Panel: Residuals
    output$res_plot <- renderPlot({
      dp <- data_prep()
      df <- dp$df
      sel <- selected_df()
      plotcol <- rgb(1 - grey, 1 - grey, 1 - grey)
      xtics <- c(0, 0.25, 0.5, 0.75, 1)

      #par(mar = c(4, 2.5, 3, 1), col = plotcol, col.axis = plotcol, col.lab = plotcol)
      par(mar = c(4, 0, 3, 1), col = plotcol, col.axis = plotcol, col.lab = plotcol)
      plot(df$f_res, df$residual, type = "n",
           xlim = c(0, 1), ylim = dp$ylim_rfs,
           xaxt = "n", yaxt = "n", xlab = "f-value", ylab = "",
           main = "Residuals", col.main = plotcol)
      axis(1, at = xtics, col = plotcol, col.axis = plotcol)
      grid(nx = NA, ny = NULL)
      abline(v = xtics, lty = "dotted", col = "lightgray")

      if (input$q_opt) {
        sq <- par("usr")
        rect(dp$b.val[1], sq[3], dp$b.val[2], sq[4], col = rgb(0, 0, 0, 0.05), border = NA)
        rect(sq[1], dp$qy[1], sq[2], dp$qy[2], col = rgb(0, 0, 0, 0.05), border = NA)
      }

      points(df$f_res, df$residual, pch = 21, col = "grey50", bg = "grey80", cex = 1.0)
      if (nrow(sel) > 0) {
        points(sel$f_res, sel$residual, pch = 21, col = "black", bg = "orange", cex = 1.3)
      }
      box(col = plotcol)
    })

    # Sidebar Summary
    output$brush_info <- renderPrint({
      dp <- data_prep()
      df <- dp$df
      sel <- selected_df()

      cat(sprintf("Spread Breakdown:\n  Fitted: %.1f%% (%.2f)\n  Resid (%d%%): %.1f%% (%.2f)\n\n",
                  dp$pct_fit, dp$fit_spd,
                  round(inner * 100), dp$pct_res, dp$res_spd))

      if (nrow(sel) == 0) {
        cat("No points selected.\nBrush any of the 3 panels.")
      } else {
        cat(sprintf("Selected %d of %d obs\n", nrow(sel), nrow(df)))
        cat(sprintf("Fit range: [%.2f, %.2f]\n",
                    min(sel$fit_centered), max(sel$fit_centered)))
        cat(sprintf("Res range: [%.2f, %.2f]\n",
                    min(sel$residual), max(sel$residual)))
      }
    })

    # Invisible Export on Done
    observeEvent(input$done_btn, {
      sel <- selected_df()
      cols <- if (is_univariate) {
        c("id", "group", "raw_y", "fit_centered", "residual", "f_fit", "f_res")
      } else {
        c("id", "raw_x", "raw_y", "fit_centered", "residual", "f_fit", "f_res")
      }
      out <- sel[, cols, drop = FALSE]
      attr(out, "stat") <- input$stat_opt
      if (is_univariate) {
        attr(out, "p") <- input$p_power
        attr(out, "tukey") <- input$tukey_opt
      }
      stopApp(out)
    })
  }

  res <- runApp(shinyApp(ui, server))
  invisible(res)
}
