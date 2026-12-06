#' @export
#' @import shiny
#' @importFrom graphics par plot rect abline points segments lines polygon grid axis box title mtext
#' @importFrom stats quantile median ave model.frame lm poly predict residuals coef
#' @importFrom grDevices rgb adjustcolor
#' @title Interactive Linked Brushing for Residual-Fit Spread (RFS) Plots
#'
#' @description \code{eda_rfs_brush} launches an interactive Shiny application
#'   linking a raw data view (jitter plot for univariate grouped data, or scatter
#'   plot with fitted model for bivariate regressions) to side-by-side
#'   Residual-Fit Spread quantile panels.
#'
#' @param dat A univariate data frame, or a fitted model object of class
#'   \code{lm} or \code{eda_lm}.
#' @param x Unquoted continuous variable column (if \code{dat} is a data frame).
#' @param grp Unquoted categorical grouping column (if \code{dat} is a data frame).
#' @param p Numeric; initial power transformation exponent passed to
#'   \code{\link[tukeyedar]{eda_re}} (applies to univariate data frames only;
#'   defaults to \code{1}).
#' @param px Numeric; initial power transformation exponent for the predictor
#'   \code{x} (applies to bivariate models only; defaults to \code{1}).
#' @param py Numeric; initial power transformation exponent for the response
#'   \code{y} (applies to bivariate models only; defaults to \code{1}).
#' @param poly Integer; initial polynomial order from \code{0} to \code{5}
#'   (applies to bivariate models only). When omitted, inferred from \code{dat}.
#' @param tukey Logical; initial setting for Tukey power transformation vs Box-Cox
#'   (defaults to \code{FALSE}).
#' @param base Numeric; base used with \code{log()} when \code{p = 0},
#'   \code{px = 0}, or \code{py = 0} (defaults to \code{exp(1)}).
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
#' For bivariate models (\code{lm} or \code{eda_lm}), enabling
#' \code{Show Inner 90\% Region} (\code{q = TRUE}) draws a diagonal shaded ribbon
#' around the fitted curve on the scatter plot, bounded by the lower and upper
#' quantiles of the \strong{residuals} (\code{inner = 0.9} by default). This
#' directly mirrors the horizontal residual band in the RFS panels so you can
#' see which observations fall inside or outside the core residual spread.
#'
#' @return Launches an interactive Shiny application in the default web browser or
#'   RStudio viewer pane. When exited via the \strong{Done}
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
#' @seealso \code{\link[tukeyedar]{eda_rfs}}, \code{\link{eda_lm_brush}},
#'   \code{\link{eda_qq_dens_brush}}, \code{\link{eda_sym_brush}}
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
#' # Bivariate regression example (2nd-order polynomial carries over)
#' M1 <- eda_lm(mtcars, hp, mpg, poly = 2)
#' sel2 <- eda_rfs_brush(M1)
#' }

eda_rfs_brush <- function(dat, x = NULL, grp = NULL, p = 1, px = 1, py = 1,
                          poly = 1, tukey = FALSE, base = exp(1), stat = mean,
                          inner = 0.9, q = TRUE, qtype = 5, grey = 0.6,
                          xlab = NULL, ylab = NULL) {

  if (!(inherits(dat, "data.frame") || inherits(dat, "eda_lm") ||
        inherits(dat, "lm"))) {
    stop("Input 'dat' must be of class data.frame, lm, or eda_lm.")
  }

  stat_init <- as.character(substitute(stat))
  if (!stat_init %in% c("mean", "median")) {
    stop("'stat' must be either mean or median (unquoted).")
  }

  is_univariate <- inherits(dat, "data.frame")
  poly_missing  <- missing(poly)
  caller_env    <- parent.frame()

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
    raw_grp   <- droplevels(as.factor(raw_grp[keep]))

    # Fix jitter positions once so points do not jump on brush updates
    set.seed(42)
    raw_x_jitter <- jitter(as.numeric(raw_grp), amount = 0.12)
    title_str <- paste("Interactive RFS Brushing:", x_name, "by", grp_name)
  } else {
    if (inherits(dat, "lm")) {
      mf <- model.frame(dat)
      raw_y_vec <- mf[[1]]
      if (ncol(mf) >= 2) {
        if (is.matrix(mf[[2]])) {
          raw_x_vec     <- as.numeric(mf[[2]][, 1])
          poly_detected <- ncol(mf[[2]])
        } else {
          raw_x_vec     <- mf[[2]]
          poly_detected <- length(coef(dat)) - 1L
        }
        x_name <- if (is.null(xlab)) names(mf)[2] else xlab
      } else {
        raw_x_vec     <- dat$fitted.values
        poly_detected <- 0L
        x_name        <- if (is.null(xlab)) "Fitted" else xlab
      }
      y_name <- if (is.null(ylab)) names(mf)[1] else ylab
    } else {
      # eda_lm
      raw_x_vec     <- dat$data[[1]]
      raw_y_vec     <- dat$data[[2]]
      x_name        <- if (is.null(xlab)) names(dat$data)[1] else xlab
      y_name        <- if (is.null(ylab)) names(dat$data)[2] else ylab
      poly_detected <- length(dat$b)
    }

    if (poly_missing) {
      poly <- min(5L, max(0L, as.integer(poly_detected)))
    } else {
      poly <- min(5L, max(0L, as.integer(poly)))
    }

    keep <- !is.na(raw_x_vec) & !is.na(raw_y_vec)
    raw_x_vec <- raw_x_vec[keep]
    raw_y_vec <- raw_y_vec[keep]
    if (length(raw_x_vec) < 3) {
      stop("At least 3 complete (non-missing) observation pairs are required.")
    }
    title_str <- paste("Interactive RFS Brushing:", y_name, "~", x_name)
  }

  # UI Layout ----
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
      .well .radio-inline + .radio-inline { margin-left: 0; font-size: 12px}
      .well .radio-inline {
        font-size: 12px; font-weight: normal; align-items: center;
        display: inline-flex; margin-right: 12px;
      }
      .well .radio-inline input[type=\"radio\"] {
        position: static; margin: 0 5px 0 0;
      }

    "))),
    titlePanel(title_str),
    sidebarLayout(
      sidebarPanel(
        width = 3,
        actionButton("help_btn", " Instructions", icon = icon("circle-info"),
                     style = "margin-bottom: 5px; width: 100%; margin-top: 2px; font-size: 12px"),
        if (is_univariate) {
          tagList(
            sliderInput("p_power", "Power (p):",
                        min = -2, max = 2, value = p, step = 0.25, ticks = TRUE),
            checkboxInput("tukey_opt", "Tukey Option", value = tukey)
          )
        } else {
          tagList(
            sliderInput("poly_deg", label = tags$span("Polynomial Order:",style = "font-size: 12px;" ),
                        min = 0, max = 5, value = poly, step = 1, ticks = TRUE),
            sliderInput("px_power", label = tags$span("X Power (px):",style = "font-size: 12px;" ),
                        min = -2, max = 2, value = px, step = 0.25, ticks = TRUE),
            sliderInput("py_power", label = tags$span("Y Power (py):",style = "font-size: 12px;" ),
                        min = -2, max = 2, value = py, step = 0.25, ticks = TRUE),
            checkboxInput("tukey_opt", "Tukey Option", value = tukey)
          )
        },
        radioButtons("stat_opt",
                     label = tags$span("Centering Statistic:",
                                       style = "font-size: 12px; font-weight: 600; margins:1px;"),
                     choices = c("Mean" = "mean", "Median" = "median"),
                     selected = stat_init, inline = TRUE),
        checkboxInput("q_opt", paste0("Show Inner ", round(inner * 100), "% Region"),
                      value = q),
        verbatimTextOutput("brush_info"),
        actionButton("done_btn", "Done", icon = icon("check"),
                     class = "btn-success",
                     style = "width: 100%; margin-top: 2px; font-size: 12px")
      ),
      mainPanel(
        width = 9,
        fluidRow(
          column(5, plotOutput("raw_plot",
                               brush = brushOpts(id = "raw_brush", delay = 200,
                                                 delayType = "debounce",
                                                 resetOnNew = FALSE),
                               height = "auto")),
          column(4, style = "padding-right: 0;",
                 plotOutput("fit_plot",
                            brush = brushOpts(id = "fit_brush", delay = 200,
                                              delayType = "debounce",
                                              resetOnNew = FALSE),
                            height = "auto")),
          column(3, style = "padding-left: 0;",
                 plotOutput("res_plot",
                            brush = brushOpts(id = "res_brush", delay = 200,
                                              delayType = "debounce",
                                              resetOnNew = FALSE),
                            height = "auto"))
        )
      )
    )
  )

  # Server Logic ----
  server <- function(input, output, session) {

    observeEvent(input$help_btn, {
      showModal(modalDialog(
        title = "Interactive Residual-Fit Spread (RFS) Instructions",
        tags$div(
          tags$p(tags$b("1. Raw Data (Left):"), " Shows the observed data by group (jittered) or against the predictor with the fitted polynomial curve."),
          tags$p(tags$b("2. RFS Panels (Right):"), " Each observation is decomposed into its centered fitted value (Fit minus stat) and its residual, plotted as side-by-side quantile plots on a shared y-axis."),
          tags$p(tags$b("3. Three-Way Linked Brushing:"), " Drag a selection box on any of the three panels to highlight the matching observations in orange across all views."),
          tags$p(tags$b("4. Controls:"), " Adjust the power transformation (or polynomial order for bivariate models) and centering statistic to see how the fit-to-residual spread changes."),
          tags$p(tags$b("5. Export Selection:"), " Click Done to close the window and invisibly return the brushed observations as a data frame.")
        ),
        easyClose = TRUE,
        footer = modalButton("Close")
      ))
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
        valid   <- is.finite(y_trans)
        y_use   <- y_trans[valid]
        g_use   <- droplevels(raw_grp[valid])
        x_use   <- raw_x_jitter[valid]
        obs_ids <- which(valid)

        fit_val <- ave(y_use, g_use, FUN = stat_fn)
        res_val <- y_use - fit_val
        fit_c   <- fit_val - stat_fn(y_use)
        model   <- NULL
        eff_deg <- NULL
      } else {
        px_val <- input$px_power
        py_val <- input$py_power
        tk_val <- input$tukey_opt
        deg    <- input$poly_deg

        xt <- if (px_val != 1) tukeyedar::eda_re(raw_x_vec, p = px_val, tukey = tk_val, base = base) else raw_x_vec
        yt <- if (py_val != 1) tukeyedar::eda_re(raw_y_vec, p = py_val, tukey = tk_val, base = base) else raw_y_vec

        valid   <- is.finite(xt) & is.finite(yt)
        x_use   <- xt[valid]
        y_use   <- yt[valid]
        g_use   <- rep(NA_character_, length(y_use))
        obs_ids <- which(valid)

        max_deg <- max(0L, length(unique(x_use)) - 1L)
        eff_deg <- min(deg, max_deg)

        model <- if (eff_deg == 0) {
          lm(y_use ~ 1)
        } else {
          lm(y_use ~ poly(x_use, degree = eff_deg, raw = TRUE))
        }

        fit_val <- as.numeric(predict(model))
        res_val <- as.numeric(residuals(model))
        fit_c   <- fit_val - stat_fn(fit_val)
      }

      n_obs <- length(y_use)
      f_fit <- (rank(fit_c, ties.method = "first") - 0.5) / n_obs
      f_res <- (rank(res_val, ties.method = "first") - 0.5) / n_obs

      df <- data.frame(
        id           = obs_ids,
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
        df       = df,
        model    = model,
        eff_deg  = eff_deg,
        b.val    = b.val,
        qy       = qy,
        res_spd  = res_spd,
        fit_spd  = fit_spd,
        pct_fit  = if (tot_spd > 0) (fit_spd / tot_spd) * 100 else 0,
        pct_res  = if (tot_spd > 0) (res_spd / tot_spd) * 100 else 0,
        ylim_rfs = range(c(df$fit_centered, df$residual), na.rm = TRUE)
      )
    })

    # Persistent observation IDs & active brush tracking
    active_brush <- reactiveVal(NULL)
    selected_ids <- reactiveVal(integer(0))

    # Clear stale marquee boxes on scale/statistic changes while keeping selection
    if (is_univariate) {
      observeEvent(list(input$p_power, input$tukey_opt, input$stat_opt), {
        active_brush(NULL)
        session$resetBrush("raw_brush")
        session$resetBrush("fit_brush")
        session$resetBrush("res_brush")
      }, ignoreInit = TRUE)
    } else {
      observeEvent(list(input$px_power, input$py_power, input$tukey_opt, input$stat_opt), {
        active_brush(NULL)
        session$resetBrush("raw_brush")
        session$resetBrush("fit_brush")
        session$resetBrush("res_brush")
      }, ignoreInit = TRUE)
    }

    # Three-way brush observers
    observeEvent(input$raw_brush, {
      if (!is.null(input$raw_brush)) {
        sel <- brushedPoints(data_prep()$df, input$raw_brush,
                             xvar = "raw_x", yvar = "raw_y")
        active_brush("raw")
        selected_ids(sel$id)
        session$resetBrush("fit_brush")
        session$resetBrush("res_brush")
      } else if (identical(active_brush(), "raw")) {
        active_brush(NULL)
        selected_ids(integer(0))
      }
    }, ignoreNULL = FALSE)

    observeEvent(input$fit_brush, {
      if (!is.null(input$fit_brush)) {
        sel <- brushedPoints(data_prep()$df, input$fit_brush,
                             xvar = "f_fit", yvar = "fit_centered")
        active_brush("fit")
        selected_ids(sel$id)
        session$resetBrush("raw_brush")
        session$resetBrush("res_brush")
      } else if (identical(active_brush(), "fit")) {
        active_brush(NULL)
        selected_ids(integer(0))
      }
    }, ignoreNULL = FALSE)

    observeEvent(input$res_brush, {
      if (!is.null(input$res_brush)) {
        sel <- brushedPoints(data_prep()$df, input$res_brush,
                             xvar = "f_res", yvar = "residual")
        active_brush("res")
        selected_ids(sel$id)
        session$resetBrush("raw_brush")
        session$resetBrush("fit_brush")
      } else if (identical(active_brush(), "res")) {
        active_brush(NULL)
        selected_ids(integer(0))
      }
    }, ignoreNULL = FALSE)

    selected_df <- reactive({
      df <- data_prep()$df
      df[df$id %in% selected_ids(), , drop = FALSE]
    })

    # Shared height so all 3 aligned panels scale together smoothly
    shared_plot_height <- function() {
      w <- session$clientData$output_raw_plot_width
      if (is.null(w)) 420 else min(max(w, 300), 480)
    }

    plotcol <- rgb(1 - grey, 1 - grey, 1 - grey)

    # Left Panel: Raw Data View
    output$raw_plot <- renderPlot({
      dp <- data_prep()
      df <- dp$df
      sel <- selected_df()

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

        grp_stats <- tapply(df$raw_y, g_fac,
                            if (input$stat_opt == "median") median else mean)
        points(seq_along(grp_stats), grp_stats, pch = 21,
               col = "firebrick", bg = "bisque", cex = 1.5, lwd = 1.5)
      } else {
        line_x <- seq(min(df$raw_x), max(df$raw_x), length.out = 200)
        line_y <- as.numeric(predict(dp$model, newdata = data.frame(x_use = line_x)))
        ylim_raw <- range(c(df$raw_y, line_y), na.rm = TRUE)

        plot(df$raw_x, df$raw_y, type = "n", ylim = ylim_raw, las = 1,
             xlab = x_name, ylab = y_name,
             main = paste0("Observed (poly = ", dp$eff_deg, ")"),
             col.main = plotcol)

        if (input$q_opt) {
          polygon(
            c(line_x, rev(line_x)),
            c(line_y + dp$qy[1], rev(line_y + dp$qy[2])),
            col = rgb(0, 0, 0, 0.05), border = NA
          )
        }

        lines(line_x, line_y, col = "firebrick", lwd = 1.8)
        points(df$raw_x, df$raw_y, pch = 21, col = "grey50", bg = "grey80", cex = 1.0)
        if (nrow(sel) > 0) {
          segments(sel$raw_x, sel$fit_val, sel$raw_x, sel$raw_y,
                   col = "darkorange", lty = 2, lwd = 1.2)
          points(sel$raw_x, sel$raw_y, pch = 21, col = "black", bg = "orange", cex = 1.3)
        }
        mtext(sprintf("px=%.2g, py=%.2g", input$px_power, input$py_power),
              side = 3, adj = 1, cex = 0.7, col = plotcol)
      }
      box(col = plotcol)
    }, height = shared_plot_height)

    # Middle Panel: Fit minus stat
    output$fit_plot <- renderPlot({
      dp <- data_prep()
      df <- dp$df
      sel <- selected_df()
      xtics <- c(0, 0.25, 0.5, 0.75, 1)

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
    }, height = shared_plot_height)

    # Right Panel: Residuals
    output$res_plot <- renderPlot({
      dp <- data_prep()
      df <- dp$df
      sel <- selected_df()
      xtics <- c(0, 0.25, 0.5, 0.75, 1)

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
    }, height = shared_plot_height)

    # Compact Sidebar Summary
    output$brush_info <- renderPrint({
      dp <- data_prep()
      df <- dp$df
      sel <- selected_df()

      cat(sprintf("Spread:\n Fit: %.1f%% (%.2f)\n Res (%d%%): %.1f%% (%.2f)\n",
                  dp$pct_fit, dp$fit_spd,
                  round(inner * 100), dp$pct_res, dp$res_spd))

      if (nrow(sel) == 0) {
        cat("Selected: 0\nBrush any of the 3 plots.")
      } else {
        cat(sprintf("Selected: %d / %d\n", nrow(sel), nrow(df)))
        cat(sprintf("Fit: [%.2f, %.2f]\n",
                    min(sel$fit_centered), max(sel$fit_centered)))
        cat(sprintf("Res: [%.2f, %.2f]",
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
      } else {
        attr(out, "poly") <- input$poly_deg
        attr(out, "px") <- input$px_power
        attr(out, "py") <- input$py_power
        attr(out, "tukey") <- input$tukey_opt
      }
      stopApp(out)
    })
  }

  res <- runApp(shinyApp(ui, server))
  invisible(res)
}
