#' @export
#' @import shiny
#' @importFrom graphics par plot abline points segments lines box axis boxplot mtext
#' @importFrom stats lm poly predict residuals median sd loess.smooth runif
#' @importFrom grDevices rgb adjustcolor
#' @title Interactive Linked Brushing for Regression and Grouped Boxplots
#'
#' @description \code{eda_lm_box_brush} launches an interactive Shiny application
#'   linking a scatter plot with polynomial fit on the left with vertically
#'   stacked grouped boxplots (for \code{x} and \code{y}) on the right.
#'   Brushing observations in any of the three panels highlights the exact
#'   matching observations across all three plots and recomputes the regression
#'   line for the selected subset.
#'
#' @param dat A \code{data.frame} containing \code{x}, \code{y}, and at least
#'   one factor or character column for the grouping pull-down menu.
#' @param x Unquoted numeric column name in \code{dat} assigned to the x-axis.
#' @param y Unquoted numeric column name in \code{dat} assigned to the y-axis.
#' @param grp Optional unquoted factor or character column name in \code{dat}
#'   to pre-select in the right-panel grouping pull-down menu. Defaults to the
#'   first eligible column found.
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
#'   \code{px}, \code{py}, \code{tukey}, and \code{grp} attributes.
#'
#' @seealso \code{\link{eda_lm_brush}}, \code{\link{eda_qq_box_brush}},
#'   \code{\link[tukeyedar]{eda_lm}}
#'
#' @examples
#' \dontrun{
#' library(tukeyedar)
#' library(tukeyedarbrush)
#'
#' df <- mtcars
#' df$cyl_f  <- factor(df$cyl)
#' df$gear_f <- factor(df$gear)
#'
#' sel <- eda_lm_box_brush(df, hp, mpg)
#' sel
#' }
eda_lm_box_brush <- function(dat, x, y, grp = NULL, px = 1, py = 1, poly = 1,
                             tukey = FALSE, base = exp(1), grey = 0.6,
                             xlab = NULL, ylab = NULL) {
  if (!is.data.frame(dat)) {
    stop("'dat' must be a data.frame.")
  }

  x_expr     <- substitute(x)
  y_expr     <- substitute(y)
  x_col_name <- deparse(x_expr)
  y_col_name <- deparse(y_expr)
  x_name     <- if (is.null(xlab)) x_col_name else xlab
  y_name     <- if (is.null(ylab)) y_col_name else ylab

  x_vec <- eval(x_expr, dat, parent.frame())
  y_vec <- eval(y_expr, dat, parent.frame())

  if (!is.numeric(x_vec) || !is.numeric(y_vec)) {
    stop("'x' and 'y' must be numeric columns in 'dat'.")
  }

  # Identify factor/character columns for the right-panel pull-down menu
  is_cat <- vapply(dat, function(col) is.factor(col) || is.character(col), logical(1L))
  grp_choices <- setdiff(names(dat)[is_cat], c(x_col_name, y_col_name))
  if (length(grp_choices) == 0L) {
    stop("'dat' must contain at least one factor or character column for grouping.")
  }

  init_grp <- if (!missing(grp) && !is.null(substitute(grp))) {
    g_str <- as.character(substitute(grp))
    if (!g_str %in% grp_choices) {
      stop(sprintf("'%s' is not an eligible factor/character column in 'dat'.", g_str))
    }
    g_str
  } else {
    grp_choices[1L]
  }

  # Strip missing x/y pairs once up front
  valid <- !is.na(x_vec) & !is.na(y_vec)
  if (sum(valid) < 3L) {
    stop("At least 3 complete (non-missing) observation pairs are required.")
  }

  dat_valid <- dat[valid, , drop = FALSE]
  x_raw     <- x_vec[valid]
  y_raw     <- y_vec[valid]

  # Deterministic horizontal jitter offsets so points stay fixed across updates
  set.seed(42)
  jit_raw <- runif(nrow(dat_valid), -0.18, 0.18)

  # UI Layout ----
  ui <- fluidPage(
    tags$head(tags$style(HTML("
      body { overflow-y: scroll; }
      .shiny-plot-output {
        position: relative;
        overflow: hidden;
      }
      .well { padding: 10px 12px; }
      .well .form-group { margin-bottom: 8px; }
      .well .checkbox { margin-top: 2px; margin-bottom: 4px; }
      #brush_info {
        font-size: 10px;
        line-height: 1.3;
        padding: 6px 8px;
        margin-bottom: 8px;
        min-height: 60px;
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
    "))),
    titlePanel(paste("Interactive Regression & Grouped Boxplot Brushing:", y_name, "~", x_name)),
    sidebarLayout(
      sidebarPanel(
        width = 3,
        actionButton("help_btn", " Instructions", icon = icon("circle-info"),
                     style = "margin-bottom: 5px; width: 100%; margin-top: 2px; font-size: 12px"),
        selectInput("grp_var", "Grouping Variable:",
                    choices = grp_choices, selected = init_grp),
        sliderInput("poly_deg", "Polynomial Order:",
                    min = 0, max = 5, value = poly, step = 1, ticks = TRUE),
        sliderInput("px_power", "X Power (px):",
                    min = -2, max = 2, value = px, step = 0.25, ticks = TRUE),
        sliderInput("py_power", "Y Power (py):",
                    min = -2, max = 2, value = py, step = 0.25, ticks = TRUE),
        checkboxInput("tukey_opt", "Tukey Option", value = tukey),
        checkboxInput("show_loess", "Show Loess Smooth", value = FALSE),
        checkboxInput("show_res_lines", "Show Residual Lines", value = TRUE),
        checkboxInput("show_sub_fit", "Subset Regression", value = TRUE),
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
                               height = "440px")),
          column(6,
                 plotOutput("box_plot_x",
                            brush = brushOpts(id = "box_x_brush", delay = 200,
                                              delayType = "debounce",
                                              resetOnNew = FALSE),
                            height = "220px"),
                 plotOutput("box_plot_y",
                            brush = brushOpts(id = "box_y_brush", delay = 200,
                                              delayType = "debounce",
                                              resetOnNew = FALSE),
                            height = "220px"))
        )
      )
    )
  )

  # Server Logic ----
  server <- function(input, output, session) {

    observeEvent(input$help_btn, {
      showModal(modalDialog(
        title = "Interactive Regression & Grouped Boxplot Instructions",
        tags$div(
          tags$p(tags$b("1. Linked Brushing:"), " Drag a rectangle on the scatter plot or either grouped boxplot to highlight matching observations across all three panels."),
          tags$p(tags$b("2. Subset Regression (Left):"), " When 2+ distinct X values are selected, a regression curve is recomputed for the brushed subset (in orange) alongside the dimmed full-data curve."),
          tags$p(tags$b("3. Grouped Boxplots (Right):"), " Top panel shows ", tags$b(x_name), " and bottom panel shows ", tags$b(y_name), " split by the selected grouping variable."),
          tags$p(tags$b("4. Controls:"), " Adjust polynomial order (0 to 5), X/Y power transformations, and the grouping variable, then click Done to return the selected data frame.")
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

      grp_vec <- dat_valid[[input$grp_var]]
      ok      <- is.finite(xt) & is.finite(yt) & !is.na(grp_vec)

      xt      <- xt[ok]
      yt      <- yt[ok]
      grp_fac <- droplevels(as.factor(grp_vec[ok]))
      jit_k   <- jit_raw[ok]

      # Guard against polynomial degree >= unique x values
      max_deg <- max(0L, length(unique(xt)) - 1L)
      eff_deg <- min(deg, max_deg)

      M <- if (eff_deg == 0L) {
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
        grp          = grp_fac,
        x_pos        = as.numeric(grp_fac) + jit_k,
        stringsAsFactors = FALSE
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
      session$resetBrush("box_x_brush")
      session$resetBrush("box_y_brush")
    }, ignoreInit = TRUE)

    # Clear boxplot brushes when switching grouping variable (keep scatter_brush & selected_ids)
    observeEvent(input$grp_var, {
      if (identical(active_brush(), "box_x") || identical(active_brush(), "box_y")) {
        active_brush(NULL)
      }
      session$resetBrush("box_x_brush")
      session$resetBrush("box_y_brush")
    }, ignoreInit = TRUE)

    # Scatter Plot Brush ----
    observeEvent(input$scatter_brush, {
      if (!is.null(input$scatter_brush)) {
        dp  <- data_prep()
        sel <- brushedPoints(dp$df, input$scatter_brush, xvar = "x", yvar = "y")
        if (!identical(active_brush(), "scatter")) {
          active_brush("scatter")
          session$resetBrush("box_x_brush")
          session$resetBrush("box_y_brush")
        }
        selected_ids(sel$id)
      } else if (identical(active_brush(), "scatter")) {
        active_brush(NULL)
        selected_ids(integer(0))
      }
    }, ignoreNULL = FALSE)

    # Top Boxplot (x) Brush ----
    observeEvent(input$box_x_brush, {
      if (!is.null(input$box_x_brush)) {
        dp  <- data_prep()
        sel <- brushedPoints(dp$df, input$box_x_brush, xvar = "x_pos", yvar = "x")
        if (!identical(active_brush(), "box_x")) {
          active_brush("box_x")
          session$resetBrush("scatter_brush")
          session$resetBrush("box_y_brush")
        }
        selected_ids(sel$id)
      } else if (identical(active_brush(), "box_x")) {
        active_brush(NULL)
        selected_ids(integer(0))
      }
    }, ignoreNULL = FALSE)

    # Bottom Boxplot (y) Brush ----
    observeEvent(input$box_y_brush, {
      if (!is.null(input$box_y_brush)) {
        dp  <- data_prep()
        sel <- brushedPoints(dp$df, input$box_y_brush, xvar = "x_pos", yvar = "y")
        if (!identical(active_brush(), "box_y")) {
          active_brush("box_y")
          session$resetBrush("scatter_brush")
          session$resetBrush("box_x_brush")
        }
        selected_ids(sel$id)
      } else if (identical(active_brush(), "box_y")) {
        active_brush(NULL)
        selected_ids(integer(0))
      }
    }, ignoreNULL = FALSE)

    # Selected observations (filtered by persistent IDs)
    selected_points <- reactive({
      dp <- data_prep()
      dp$df[dp$df$id %in% selected_ids(), , drop = FALSE]
    })

    plotcol <- rgb(1 - grey, 1 - grey, 1 - grey)

    # Left Panel: Scatter Plot with Full & Subset Fitted Curves ----
    output$scatter_plot <- renderPlot({
      dp  <- data_prep()
      df  <- dp$df
      sel <- selected_points()

      par(pty = "s", mar = c(4, 4, 3, 1),
          col = plotcol, col.axis = plotcol, col.lab = plotcol)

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

      # Full-data fitted polynomial curve (dimmed when a subset fit is active)
      has_sub <- isTRUE(input$show_sub_fit) && nrow(sel) >= 2L && length(unique(sel$x)) >= 2L
      line_x  <- seq(min(df$x), max(df$x), length.out = 200)
      line_y  <- predict(dp$model, newdata = data.frame(xt = line_x))
      lines(line_x, line_y,
            col = if (has_sub) rgb(1, 0.5, 0.5, 0.4) else rgb(1, 0.5, 0.5, 0.9),
            lty = if (has_sub) 2 else 1,
            lwd = if (has_sub) 1.4 else 1.8)

      # Optional loess smooth
      if (isTRUE(input$show_loess)) {
        lo <- tryCatch(loess.smooth(df$x, df$y), error = function(e) NULL)
        if (!is.null(lo)) {
          lines(lo$x, lo$y, col = "steelblue", lty = 2, lwd = 1.5)
        }
      }

      points(df$x, df$y, pch = 21, col = "grey50", bg = "grey80", cex = 1.0)

      # Recomputed regression curve for the selected subset
      if (has_sub) {
        max_deg_sub <- max(0L, length(unique(sel$x)) - 1L)
        eff_deg_sub <- min(input$poly_deg, max_deg_sub)
        M_sel <- if (eff_deg_sub == 0L) {
          lm(y ~ 1, data = sel)
        } else {
          lm(y ~ poly(x, degree = eff_deg_sub, raw = TRUE), data = sel)
        }
        sub_x <- seq(min(sel$x), max(sel$x), length.out = 200)
        sub_y <- predict(M_sel, newdata = data.frame(x = sub_x))
        lines(sub_x, sub_y, col = "darkorange", lwd = 2.2)
        sel_fit <- as.numeric(predict(M_sel))
      } else {
        sel_fit <- sel$fitted
      }

      # Vertical residual segments + orange highlight for brushed points
      if (nrow(sel) > 0L) {
        if (isTRUE(input$show_res_lines)) {
          segments(x0 = sel$x, y0 = sel$y, x1 = sel$x, y1 = sel_fit,
                   col = "darkorange", lty = 2, lwd = 1.3)
        }
        points(sel$x, sel$y, pch = 21, col = "darkred", bg = "orange", cex = 1.3)
      }

      mtext(sprintf("px=%.2g, py=%.2g", input$px_power, input$py_power),
            side = 3, adj = 1, cex = 0.7, col = plotcol)
      box(col = plotcol)
    })

    # Helper to render one grouped boxplot + jitter panel
    draw_group_panel <- function(df, val_col, sel_ids, title_str, ylab_str, xlab_str = "") {
      lvls  <- levels(df$grp)
      n_grp <- length(lvls)
      vals  <- df[[val_col]]

      plot(NA, xlim = c(0.5, n_grp + 0.5), ylim = range(vals, na.rm = TRUE),
           xaxt = "n", las = 1, xlab = xlab_str, ylab = ylab_str,
           main = title_str, col.main = plotcol)
      axis(1, at = seq_len(n_grp), labels = lvls, col = plotcol, col.axis = plotcol)

      if (nrow(df) > 0L) {
        boxplot(vals ~ df$grp, add = TRUE, axes = FALSE,
                col = adjustcolor("lightgray", alpha.f = 0.7),
                border = "grey40", boxwex = 0.5, outline = FALSE)

        points(df$x_pos, vals, pch = 21, col = "grey50", bg = "grey80", cex = 0.95)

        if (length(sel_ids) > 0L) {
          hit <- df$id %in% sel_ids
          if (any(hit)) {
            points(df$x_pos[hit], vals[hit],
                   pch = 21, col = "darkred", bg = "orange", cex = 1.25)
          }
        }
      }
      box(col = plotcol)
    }

    # Right Top Panel: x grouped boxplots ----
    output$box_plot_x <- renderPlot({
      dp <- data_prep()
      par(mar = c(2.5, 4, 2.5, 1),
          col = plotcol, col.axis = plotcol, col.lab = plotcol)
      draw_group_panel(dp$df, val_col = "x", sel_ids = selected_ids(),
                       title_str = paste0(x_name, " by ", input$grp_var),
                       ylab_str  = x_name)
    })

    # Right Bottom Panel: y grouped boxplots ----
    output$box_plot_y <- renderPlot({
      dp <- data_prep()
      par(mar = c(4, 4, 2, 1),
          col = plotcol, col.axis = plotcol, col.lab = plotcol)
      draw_group_panel(dp$df, val_col = "y", sel_ids = selected_ids(),
                       title_str = paste0(y_name, " by ", input$grp_var),
                       ylab_str  = y_name,
                       xlab_str  = input$grp_var)
    })

    # Sidebar Summary ----
    output$brush_info <- renderPrint({
      dp  <- data_prep()
      sel <- selected_points()

      if (nrow(sel) == 0L) {
        cat("No points selected.\nDrag a box over any plot.")
      } else {
        rx <- range(sel$x, na.rm = TRUE)
        ry <- range(sel$y, na.rm = TRUE)
        cat(sprintf("Selected: %d / %d obs\n", nrow(sel), nrow(dp$df)))
        cat(sprintf("%s: [%.2f, %.2f]\n", x_name, min(rx), max(rx)))
        cat(sprintf("%s: [%.2f, %.2f]",   y_name, min(ry), max(ry)))
      }
    })

    # Export selected observations on Done ----
    observeEvent(input$done_btn, {
      sel <- selected_points()
      out <- sel[, c("id", "x", "y", "fitted", "residuals", "fit_centered"), drop = FALSE]
      attr(out, "poly")  <- input$poly_deg
      attr(out, "px")    <- input$px_power
      attr(out, "py")    <- input$py_power
      attr(out, "tukey") <- input$tukey_opt
      attr(out, "grp")   <- input$grp_var
      stopApp(out)
    })
  }

  res <- runApp(shinyApp(ui, server))
  invisible(res)
}
