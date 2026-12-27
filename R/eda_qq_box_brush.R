#' @export
#' @import shiny
#' @importFrom graphics par plot rect abline points box axis boxplot
#' @importFrom stats quantile median runif
#' @importFrom grDevices rgb adjustcolor
#' @title Interactive Linked Brushing for Q-Q and Grouped Boxplots
#'
#' @description \code{eda_qq_box_brush} launches an interactive Shiny application
#'   linking an empirical Q-Q (or Tukey M-D) plot on the left with vertically
#'   stacked grouped boxplots and jittered observations on the right. Brushing
#'   works in both directions: sweeping the Q-Q plot highlights matching value
#'   ranges in both grouped boxplots, while sweeping either boxplot highlights
#'   the corresponding quantile slice in the Q-Q plot and the matching quantile
#'   range in the other grouped boxplot.
#'
#' @param dat A long-form \code{data.frame} containing the continuous variable,
#'   the two-level batch factor (\code{fac}), and one or more additional factor
#'   or character columns for the pull-down menu.
#' @param x Unquoted continuous variable column name in \code{dat}.
#' @param fac Unquoted two-level grouping factor column name in \code{dat}
#'   defining the two batches compared in the Q-Q plot.
#' @param grp Optional unquoted factor or character column name in \code{dat}
#'   to pre-select in the right-panel grouping pull-down menu. Defaults to the
#'   first eligible column found.
#' @param p Numeric; initial power transformation exponent passed to
#'   \code{\link[tukeyedar]{eda_qq}} and \code{\link[tukeyedar]{eda_re}}
#'   (defaults to \code{1}).
#' @param tukey Logical; initial setting for Tukey power transformation vs
#'   Box-Cox (defaults to \code{FALSE}).
#' @param md Logical; if \code{TRUE}, initializes the left panel as a Tukey
#'   Mean-Difference plot (defaults to \code{FALSE}).
#' @param inner Fraction of inner data captured by the quantile shading box
#'   (defaults to \code{0.75}).
#' @param grey Grey level applied to plot borders and axis annotations
#'   (\code{0} to \code{1}, with \code{1} = black).
#' @param xlab Optional label for the x-axis batch. Defaults to the batch level
#'   name returned by \code{eda_qq}.
#' @param ylab Optional label for the y-axis batch. Defaults to the batch level
#'   name returned by \code{eda_qq}.
#' @param ... Additional data-processing arguments passed directly to
#'   \code{\link[tukeyedar]{eda_qq}} (e.g., \code{base}, \code{q.type}, or
#'   \code{switch}).
#'
#' @return Launches an interactive Shiny application. When exited via the
#'   \strong{Done} button, invisibly returns a \code{data.frame} of the
#'   currently highlighted quantile pairs (\code{id} and the two batch columns),
#'   with \code{p}, \code{tukey}, and \code{grp} attributes. If no points are
#'   selected, a 0-row \code{data.frame} is returned.
#'
#' @seealso \code{\link[tukeyedar]{eda_qq}}, \code{\link{eda_qq_hist_brush}},
#'   \code{\link{eda_qq_dens_brush}}
#'
#' @examples
#' \dontrun{
#' library(tukeyedar)
#' library(tukeyedarbrush)
#'
#' df <- subset(mtcars, am %in% c(0, 1))
#' df$trans <- factor(df$am, labels = c("Auto", "Manual"))
#' df$cyl_f <- factor(df$cyl)
#' df$gear_f <- factor(df$gear)
#'
#' sel <- eda_qq_box_brush(df, mpg, trans)
#' sel
#' }
eda_qq_box_brush <- function(dat, x, fac, grp = NULL, p = 1, tukey = FALSE,
                             md = FALSE, inner = 0.75, grey = 0.6,
                             xlab = NULL, ylab = NULL, ...) {
  if (!is.data.frame(dat)) {
    stop("'dat' must be a data.frame.")
  }

  caller_env   <- parent.frame()
  x_expr       <- substitute(x)
  fac_expr     <- substitute(fac)
  x_col_name   <- deparse(x_expr)
  fac_col_name <- deparse(fac_expr)

  raw_x   <- eval(x_expr, dat, caller_env)
  raw_fac <- eval(fac_expr, dat, caller_env)

  if (!is.numeric(raw_x)) {
    stop("'x' must be a numeric column in 'dat'.")
  }
  if (is.null(raw_fac)) {
    stop("'fac' must be a valid column in 'dat'.")
  }

  # Identify factor/character columns for the right-panel pull-down menu
  is_cat <- vapply(dat, function(col) is.factor(col) || is.character(col), logical(1L))
  grp_choices <- setdiff(names(dat)[is_cat], c(fac_col_name, x_col_name))
  if (length(grp_choices) == 0L) {
    stop("'dat' must contain at least one other factor or character column besides 'fac'.")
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

  # Build call_qq explicitly so dat/x/fac map to eda_qq(x, y, fac, plot = FALSE)
  dots <- as.list(substitute(list(...)))[-1L]
  base_val <- if (!is.null(dots$base)) eval(dots$base, caller_env) else exp(1)

  call_qq <- as.call(c(
    list(quote(tukeyedar::eda_qq),
         x    = substitute(dat),
         y    = x_expr,
         fac  = fac_expr,
         plot = FALSE),
    dots
  ))

  # Initial evaluation to extract batch level names in Q-Q axis order (handles switch)
  initial_prep <- eval(call_qq, caller_env)
  batch_names  <- names(initial_prep$data)
  x_name <- batch_names[1L]
  y_name <- batch_names[2L]
  x_lab  <- if (is.null(xlab)) x_name else xlab
  y_lab  <- if (is.null(ylab)) y_name else ylab

  # Deterministic horizontal jitter offsets so points stay fixed across brush/slider updates
  set.seed(42)
  jit_raw <- runif(nrow(dat), -0.18, 0.18)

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
      #brush_info {
        font-size: 10px;
        line-height: 1.3;
        padding: 6px 8px;
        margin-bottom: 8px;
        min-height: 60px;
      }
      @media (min-width: 768px) {
        .container-fluid > .row { display: flex; flex-wrap: nowrap; }
        .container-fluid > .row > .col-sm-3 { flex: 0 0 230px; width: 230px; max-width: 230px; }
        .container-fluid > .row > .col-sm-9 { flex: 1 1 auto; width: auto; min-width: 0; }
      }
    "))),
    titlePanel(paste("Interactive Q-Q & Grouped Boxplot Brushing:", x_lab, "vs", y_lab)),
    sidebarLayout(
      sidebarPanel(
        width = 3,
        actionButton("help_btn", " Instructions", icon = icon("circle-info"),
                     style = "margin-bottom: 10px; width: 100%; font-size: 12px;"),
        selectInput("grp_var", "Grouping Variable:",
                    choices = grp_choices, selected = init_grp),
        sliderInput("p_power", "Power (p):",
                    min = -2, max = 2, value = p, step = 0.25, ticks = TRUE),
        checkboxInput("tukey_opt", "Tukey Power (p)", value = tukey),
        checkboxInput("md_opt", "Tukey M-D Plot", value = md),
        verbatimTextOutput("brush_info"),
        actionButton("done_btn", "Done", icon = icon("check"),
                     class = "btn-success",
                     style = "width: 100%; margin-top: 6px; font-size: 12px;")
      ),
      mainPanel(
        width = 9,
        fluidRow(
          column(6, plotOutput("qq_plot",
                               brush = brushOpts(id = "qq_brush", delay = 200,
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
        title = "Interactive Q-Q & Grouped Boxplot Instructions",
        tags$div(
          tags$p(tags$b("1. Q-Q Brushing (Left):"), " Drag a selection rectangle on the Q-Q or Tukey M-D plot to highlight matching value ranges in both grouped boxplots."),
          tags$p(tags$b("2. Boxplot Brushing (Right):"), " Drag a selection rectangle on either grouped boxplot to highlight those observations, their matching quantile slice on the Q-Q plot, and the corresponding quantile range in the other boxplot."),
          tags$p(tags$b("3. Single-Value / Tied Quantiles:"), " If brushed points share identical values, a horizontal indicator line is drawn across the groups."),
          tags$p(tags$b("4. Grouping Variable:"), " Use the pull-down menu to switch between factor/character columns in your data."),
          tags$p(tags$b("5. Power Transformation (p):"), " Adjust p to re-express both the Q-Q plot and the grouped boxplots simultaneously.")
        ),
        easyClose = TRUE,
        footer = modalButton("Close")
      ))
    })

    empty_sel <- function() {
      list(
        mode      = "none",
        qq_ids    = integer(0),
        rx        = NULL,
        ry        = NULL,
        box_x_ids = integer(0),
        box_y_ids = integer(0)
      )
    }

    # Track active panel and equality-checked selection state
    active_brush <- reactiveVal(NULL)
    sel_state    <- reactiveVal(empty_sel())

    # Clear all brushes when re-expressing scale or switching M-D mode
    observeEvent(list(input$p_power, input$tukey_opt, input$md_opt), {
      active_brush(NULL)
      session$resetBrush("qq_brush")
      session$resetBrush("box_x_brush")
      session$resetBrush("box_y_brush")
      sel_state(empty_sel())
    }, ignoreInit = TRUE)

    # Clear boxplot brushes when switching grouping variable (keep qq_brush if active)
    observeEvent(input$grp_var, {
      if (identical(active_brush(), "box_x") || identical(active_brush(), "box_y")) {
        active_brush(NULL)
        sel_state(empty_sel())
      }
      session$resetBrush("box_x_brush")
      session$resetBrush("box_y_brush")
    }, ignoreInit = TRUE)

    observeEvent(input$qq_brush, {
      if (!is.null(input$qq_brush)) {
        dp     <- data_prep()
        xvar   <- ifelse(input$md_opt, "md_x", "x")
        yvar   <- ifelse(input$md_opt, "md_y", "y")
        qq_sel <- brushedPoints(dp$qq_df, input$qq_brush, xvar = xvar, yvar = yvar)
        if (!identical(active_brush(), "qq")) {
          active_brush("qq")
          session$resetBrush("box_x_brush")
          session$resetBrush("box_y_brush")
        }
        if (nrow(qq_sel) > 0L) {
          sel_state(list(
            mode      = "qq",
            qq_ids    = qq_sel$id,
            rx        = range(qq_sel$x, na.rm = TRUE),
            ry        = range(qq_sel$y, na.rm = TRUE),
            box_x_ids = integer(0),
            box_y_ids = integer(0)
          ))
        } else {
          sel_state(empty_sel())
        }
      } else if (identical(active_brush(), "qq")) {
        active_brush(NULL)
        sel_state(empty_sel())
      }
    }, ignoreNULL = FALSE)

    observeEvent(input$box_x_brush, {
      if (!is.null(input$box_x_brush)) {
        dp    <- data_prep()
        sel_x <- brushedPoints(dp$df_x, input$box_x_brush, xvar = "x_pos", yvar = "val")
        if (!identical(active_brush(), "box_x")) {
          active_brush("box_x")
          session$resetBrush("qq_brush")
          session$resetBrush("box_y_brush")
        }
        if (nrow(sel_x) > 0L) {
          rx     <- range(sel_x$val, na.rm = TRUE)
          qq_sel <- dp$qq_df[dp$qq_df$x >= min(rx) & dp$qq_df$x <= max(rx), , drop = FALSE]
          ry     <- if (nrow(qq_sel) > 0L) range(qq_sel$y, na.rm = TRUE) else NULL
          sel_state(list(
            mode      = "box_x",
            qq_ids    = qq_sel$id,
            rx        = rx,
            ry        = ry,
            box_x_ids = sel_x$row_id,
            box_y_ids = integer(0)
          ))
        } else {
          sel_state(empty_sel())
        }
      } else if (identical(active_brush(), "box_x")) {
        active_brush(NULL)
        sel_state(empty_sel())
      }
    }, ignoreNULL = FALSE)

    observeEvent(input$box_y_brush, {
      if (!is.null(input$box_y_brush)) {
        dp    <- data_prep()
        sel_y <- brushedPoints(dp$df_y, input$box_y_brush, xvar = "x_pos", yvar = "val")
        if (!identical(active_brush(), "box_y")) {
          active_brush("box_y")
          session$resetBrush("qq_brush")
          session$resetBrush("box_x_brush")
        }
        if (nrow(sel_y) > 0L) {
          ry     <- range(sel_y$val, na.rm = TRUE)
          qq_sel <- dp$qq_df[dp$qq_df$y >= min(ry) & dp$qq_df$y <= max(ry), , drop = FALSE]
          rx     <- if (nrow(qq_sel) > 0L) range(qq_sel$x, na.rm = TRUE) else NULL
          sel_state(list(
            mode      = "box_y",
            qq_ids    = qq_sel$id,
            rx        = rx,
            ry        = ry,
            box_x_ids = integer(0),
            box_y_ids = sel_y$row_id
          ))
        } else {
          sel_state(empty_sel())
        }
      } else if (identical(active_brush(), "box_y")) {
        active_brush(NULL)
        sel_state(empty_sel())
      }
    }, ignoreNULL = FALSE)

    # Reactive Q-Q quantiles + transformed long-form records
    data_prep <- reactive({
      current_call       <- call_qq
      current_call$p     <- input$p_power
      current_call$tukey <- input$tukey_opt

      qq_prep <- eval(current_call, caller_env)
      qq_data <- qq_prep$data
      qx_vec  <- qq_data[[x_name]]
      qy_vec  <- qq_data[[y_name]]

      qq_df <- data.frame(
        id   = seq_along(qx_vec),
        x    = qx_vec,
        y    = qy_vec,
        md_x = (qx_vec + qy_vec) * 0.5,
        md_y = qy_vec - qx_vec
      )

      y_trans <- if (input$p_power != 1) {
        tukeyedar::eda_re(raw_x, p = input$p_power,
                          tukey = input$tukey_opt, base = base_val)
      } else {
        raw_x
      }

      grp_vec <- dat[[input$grp_var]]
      keep    <- is.finite(y_trans) & !is.na(raw_fac) & !is.na(grp_vec)
      grp_fac <- droplevels(as.factor(grp_vec[keep]))
      jit_k   <- jit_raw[keep]

      raw_df <- data.frame(
        row_id = which(keep),
        val    = y_trans[keep],
        batch  = as.character(raw_fac[keep]),
        grp    = grp_fac,
        x_pos  = as.numeric(grp_fac) + jit_k,
        stringsAsFactors = FALSE
      )

      df_x <- raw_df[raw_df$batch == x_name, , drop = FALSE]
      df_y <- raw_df[raw_df$batch == y_name, , drop = FALSE]

      list(
        qq_df    = qq_df,
        raw_df   = raw_df,
        df_x     = df_x,
        df_y     = df_y,
        ylim_all = range(c(df_x$val, df_y$val), na.rm = TRUE)
      )
    })

    selection <- reactive({
      dp        <- data_prep()
      st        <- sel_state()
      st$qq_sel <- dp$qq_df[dp$qq_df$id %in% st$qq_ids, , drop = FALSE]
      st
    })

    plotcol <- rgb(1 - grey, 1 - grey, 1 - grey)

    # Left Panel: Empirical Q-Q or Tukey M-D Plot ----
    output$qq_plot <- renderPlot({
      dp     <- data_prep()
      qq_df  <- dp$qq_df
      sel_st <- selection()
      qq_sel <- sel_st$qq_sel

      par(pty = "s", mar = c(4, 4, 3, 1),
          col = plotcol, col.axis = plotcol, col.lab = plotcol)

      p_label <- paste0("p = ", input$p_power,
                        ifelse(input$tukey_opt, " (Tukey)", " (Box-Cox)"))

      if (!input$md_opt) {
        xylim <- range(c(qq_df$x, qq_df$y), na.rm = TRUE)
        plot(qq_df$x, qq_df$y, type = "n", xlim = xylim, ylim = xylim,
             xlab = x_lab, ylab = y_lab, las = 1,
             main = paste("Empirical Q-Q Plot:", p_label), col.main = plotcol)

        b.val <- c(0.5 - inner / 2, 0.5 + inner / 2)
        qx <- quantile(qq_df$x, b.val, na.rm = TRUE)
        qy <- quantile(qq_df$y, b.val, na.rm = TRUE)
        sq <- par("usr")
        rect(min(qx), sq[3L], max(qx), sq[4L], col = rgb(0, 0, 0, 0.05), border = NA)
        rect(sq[1L], min(qy), sq[2L], max(qy), col = rgb(0, 0, 0, 0.05), border = NA)

        # Highlight reverse-brushed slice from box_plot_x or box_plot_y
        if (identical(sel_st$mode, "box_x") && !is.null(sel_st$rx)) {
          if (min(sel_st$rx) == max(sel_st$rx)) {
            abline(v = min(sel_st$rx), col = "darkorange", lty = 2, lwd = 1.5)
          } else {
            rect(min(sel_st$rx), sq[3L], max(sel_st$rx), sq[4L],
                 col = adjustcolor("orange", alpha.f = 0.14), border = NA)
          }
        } else if (identical(sel_st$mode, "box_y") && !is.null(sel_st$ry)) {
          if (min(sel_st$ry) == max(sel_st$ry)) {
            abline(h = min(sel_st$ry), col = "darkorange", lty = 2, lwd = 1.5)
          } else {
            rect(sq[1L], min(sel_st$ry), sq[2L], max(sel_st$ry),
                 col = adjustcolor("orange", alpha.f = 0.14), border = NA)
          }
        }

        abline(0, 1, col = plotcol)
        abline(v = median(qq_df$x, na.rm = TRUE), col = "grey80", lty = 2)
        abline(h = median(qq_df$y, na.rm = TRUE), col = "grey80", lty = 2)

        points(qq_df$x, qq_df$y, pch = 21, col = "grey50", bg = "grey80", cex = 1.1)
        if (nrow(qq_sel) > 0L) {
          points(qq_sel$x, qq_sel$y, pch = 21, col = "darkred", bg = "orange", cex = 1.4)
        }
      } else {
        xlim_md <- range(qq_df$md_x, na.rm = TRUE)
        ylim_md <- range(c(0, qq_df$md_y), na.rm = TRUE)

        plot(qq_df$md_x, qq_df$md_y, type = "n", xlim = xlim_md, ylim = ylim_md,
             xlab = paste("Mean of", x_lab, "and", y_lab),
             ylab = paste(y_lab, "-", x_lab), las = 1,
             main = paste("Tukey M-D Plot:", p_label), col.main = plotcol)

        b.val <- c(0.5 - inner / 2, 0.5 + inner / 2)
        qmd_y <- quantile(qq_df$md_y, b.val, na.rm = TRUE)
        sq <- par("usr")
        rect(sq[1L], min(qmd_y), sq[2L], max(qmd_y), col = rgb(0, 0, 0, 0.05), border = NA)

        abline(h = 0, col = plotcol)
        abline(v = median(qq_df$md_x, na.rm = TRUE), col = "grey80", lty = 2)
        abline(h = median(qq_df$md_y, na.rm = TRUE), col = "grey80", lty = 2)

        points(qq_df$md_x, qq_df$md_y, pch = 21, col = "grey50", bg = "grey80", cex = 1.1)
        if (nrow(qq_sel) > 0L) {
          points(qq_sel$md_x, qq_sel$md_y, pch = 21, col = "darkred", bg = "orange", cex = 1.4)
        }
      }
      box(col = plotcol)
    })

    # Helper to render one grouped boxplot + jitter panel
    draw_group_panel <- function(df_sub, sel_range, sel_ids, title_str, xlab_str = "") {
      dp       <- data_prep()
      lvls     <- levels(dp$raw_df$grp)
      n_grp    <- length(lvls)
      ylim_all <- dp$ylim_all

      plot(NA, xlim = c(0.5, n_grp + 0.5), ylim = ylim_all,
           xaxt = "n", las = 1, xlab = xlab_str, ylab = x_col_name,
           main = title_str, col.main = plotcol)
      axis(1, at = seq_len(n_grp), labels = lvls, col = plotcol, col.axis = plotcol)

      if (nrow(df_sub) > 0L) {
        boxplot(val ~ grp, data = df_sub, add = TRUE, axes = FALSE,
                col = adjustcolor("lightgray", alpha.f = 0.7),
                border = "grey40", boxwex = 0.5, outline = FALSE)

        points(df_sub$x_pos, df_sub$val, pch = 21, col = "grey50", bg = "grey80", cex = 0.95)

        if (length(sel_ids) > 0L) {
          hit <- df_sub$row_id %in% sel_ids
          if (any(hit)) {
            points(df_sub$x_pos[hit], df_sub$val[hit],
                   pch = 21, col = "darkred", bg = "orange", cex = 1.25)
          }
        } else if (!is.null(sel_range)) {
          if (min(sel_range) == max(sel_range)) {
            abline(h = min(sel_range), col = "darkorange", lwd = 2)
          } else {
            hit <- df_sub$val >= min(sel_range) & df_sub$val <= max(sel_range)
            if (any(hit)) {
              points(df_sub$x_pos[hit], df_sub$val[hit],
                     pch = 21, col = "darkred", bg = "orange", cex = 1.25)
            }
          }
        }
      }
      box(col = plotcol)
    }

    # Right Top Panel: x-batch grouped boxplots ----
    output$box_plot_x <- renderPlot({
      dp     <- data_prep()
      sel_st <- selection()

      par(mar = c(2.5, 4, 2.5, 1),
          col = plotcol, col.axis = plotcol, col.lab = plotcol)

      if (identical(sel_st$mode, "box_x")) {
        draw_group_panel(dp$df_x, sel_range = NULL, sel_ids = sel_st$box_x_ids,
                         title_str = paste0(x_lab, " by ", input$grp_var))
      } else if (!is.null(sel_st$rx)) {
        draw_group_panel(dp$df_x, sel_range = sel_st$rx, sel_ids = integer(0),
                         title_str = paste0(x_lab, " by ", input$grp_var))
      } else {
        draw_group_panel(dp$df_x, sel_range = NULL, sel_ids = integer(0),
                         title_str = paste0(x_lab, " by ", input$grp_var))
      }
    })

    # Right Bottom Panel: y-batch grouped boxplots ----
    output$box_plot_y <- renderPlot({
      dp     <- data_prep()
      sel_st <- selection()

      par(mar = c(4, 4, 2, 1),
          col = plotcol, col.axis = plotcol, col.lab = plotcol)

      if (identical(sel_st$mode, "box_y")) {
        draw_group_panel(dp$df_y, sel_range = NULL, sel_ids = sel_st$box_y_ids,
                         title_str = paste0(y_lab, " by ", input$grp_var),
                         xlab_str  = input$grp_var)
      } else if (!is.null(sel_st$ry)) {
        draw_group_panel(dp$df_y, sel_range = sel_st$ry, sel_ids = integer(0),
                         title_str = paste0(y_lab, " by ", input$grp_var),
                         xlab_str  = input$grp_var)
      } else {
        draw_group_panel(dp$df_y, sel_range = NULL, sel_ids = integer(0),
                         title_str = paste0(y_lab, " by ", input$grp_var),
                         xlab_str  = input$grp_var)
      }
    })

    # Sidebar Summary ----
    output$brush_info <- renderPrint({
      dp     <- data_prep()
      qq_df  <- dp$qq_df
      sel_st <- selection()
      qq_sel <- sel_st$qq_sel

      if (identical(sel_st$mode, "none")) {
        cat("No points selected.\nDrag a box over any plot.")
      } else if (identical(sel_st$mode, "qq")) {
        rx <- sel_st$rx
        ry <- sel_st$ry
        nx <- sum(dp$df_x$val >= min(rx) & dp$df_x$val <= max(rx))
        ny <- sum(dp$df_y$val >= min(ry) & dp$df_y$val <= max(ry))
        cat(sprintf("Q-Q pairs: %d / %d\n", nrow(qq_sel), nrow(qq_df)))
        cat(sprintf("%s: [%.2f, %.2f] (%d obs)\n", x_lab, min(rx), max(rx), nx))
        cat(sprintf("%s: [%.2f, %.2f] (%d obs)",   y_lab, min(ry), max(ry), ny))
      } else if (identical(sel_st$mode, "box_x")) {
        rx <- sel_st$rx
        cat(sprintf("Brushed %s: %d obs\n", x_lab, length(sel_st$box_x_ids)))
        cat(sprintf("Range: [%.2f, %.2f]\n", min(rx), max(rx)))
        cat(sprintf("Q-Q pairs: %d / %d", nrow(qq_sel), nrow(qq_df)))
      } else if (identical(sel_st$mode, "box_y")) {
        ry <- sel_st$ry
        cat(sprintf("Brushed %s: %d obs\n", y_lab, length(sel_st$box_y_ids)))
        cat(sprintf("Range: [%.2f, %.2f]\n", min(ry), max(ry)))
        cat(sprintf("Q-Q pairs: %d / %d", nrow(qq_sel), nrow(qq_df)))
      }
    })

    # Export selected quantile pairs on Done ----
    observeEvent(input$done_btn, {
      qq_sel <- selection()$qq_sel
      out <- qq_sel[, c("id", "x", "y"), drop = FALSE]
      names(out) <- c("id", x_name, y_name)
      attr(out, "p")     <- input$p_power
      attr(out, "tukey") <- input$tukey_opt
      attr(out, "grp")   <- input$grp_var
      stopApp(out)
    })
  }

  res <- runApp(shinyApp(ui, server))
  invisible(res)
}
