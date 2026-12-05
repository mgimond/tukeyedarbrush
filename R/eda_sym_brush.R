#' @export
#' @import shiny
#' @importFrom graphics par plot rect abline points polygon box hist
#' @importFrom stats quantile median density
#' @importFrom grDevices rgb adjustcolor
#' @title Interactive Linked Brushing for Symmetry Q-Q and Distribution Plots
#'
#' @description \code{eda_sym_brush} launches an interactive Shiny application
#'   featuring side-by-side linked brushing between a symmetry Q-Q plot (left)
#'   and a distribution plot (right) that can be toggled between a kernel
#'   density curve and a histogram.
#'
#' @param x A numeric vector.
#' @param p Numeric; initial power transformation exponent passed to
#'   \code{\link[tukeyedar]{eda_re}} (defaults to \code{1}).
#' @param tukey Logical; initial setting for Tukey power transformation vs Box-Cox
#'   (defaults to \code{FALSE}).
#' @param base Numeric; base used with \code{log()} when \code{p = 0}
#'   (defaults to \code{exp(1)}).
#' @param dist_type Character; initial distribution plot on the right panel,
#'   either \code{"histogram"} (default) or \code{"density"}.
#' @param bins Integer; initial number of histogram bins when
#'   \code{dist_type = "histogram"} (defaults to \code{10}).
#' @param inner Fraction of inner data captured by the symmetry quantile shading
#'   box (defaults to \code{0.75}).
#' @param grey Grey level applied to plot borders and axis annotations
#'   (\code{0} to \code{1}, with \code{1} = black).
#' @param xlab Optional label for the variable in the distribution plot and
#'   app title. Defaults to the name of \code{x}.
#'
#' @return Launches an interactive Shiny application in the default web browser or
#'   RStudio viewer pane. When exited via the \strong{Done}
#'   button, invisibly returns a \code{data.frame} of the currently brushed
#'   symmetry pairs with columns:
#'   \itemize{
#'     \item \code{id}: Integer index of the matched half-pair (from median outward).
#'     \item \code{lower_dist}: Distance from the median to the lower-half value.
#'     \item \code{upper_dist}: Distance from the median to the upper-half value.
#'     \item \code{val_low}: Corresponding value in the lower half of the distribution.
#'     \item \code{val_high}: Corresponding value in the upper half of the distribution.
#'   }
#'   The returned object also includes \code{p} and \code{tukey} attributes recording
#'   the transformation settings active at export. If no points are brushed, a
#'   0-row \code{data.frame} is returned.
#'
#' @details
#' Following \code{\link[tukeyedar]{eda_sym}}, the batch is split at its median
#' and the sorted distances from the median in the lower half are plotted against
#' the sorted distances from the median in the upper half.
#'
#' \bold{Interactive Mechanics:}
#' \itemize{
#'   \item Brushing a 2D rectangular box on the Symmetry Q-Q plot (left panel)
#'     highlights the selected distance pairs in orange.
#'   \item The distribution panel (right) dynamically highlights both the
#'     corresponding lower-half and upper-half ranges on either side of the
#'     median (shown as a dashed vertical line).
#'   \item Use the radio button in the sidebar to toggle between a kernel
#'     density plot and a histogram.
#'   \item Clicking \strong{Done} closes the application and
#'     invisibly returns the brushed pairs to the R session.
#' }
#'
#' @seealso \code{\link[tukeyedar]{eda_sym}}, \code{\link{eda_qq_dens_brush}},
#'   \code{\link{eda_qq_hist_brush}}
#'
#' @examples
#' \dontrun{
#' library(tukeyedar)
#' library(tukeyedarbrush)
#' library(shiny)
#'
#' sel <- eda_sym_brush(rnorm(500), xlab = "Tenor 1 Height")
#' sel
#' attributes(sel)
#' }

eda_sym_brush <- function(x, p = 1, tukey = FALSE, base = exp(1),
                          dist_type = c("histogram", "density"),
                          bins = 10, inner = 0.75, grey = 0.6, xlab = NULL) {

  dist_type <- match.arg(dist_type)
  x_name <- if (is.null(xlab)) deparse(substitute(x)) else xlab

  if (!is.numeric(x)) {
    stop("'x' must be a numeric vector.")
  }

  # Strip missing values once up front
  x_raw <- x[!is.na(x)]
  if (length(x_raw) < 2) {
    stop("'x' must contain at least 2 non-missing values.")
  }

  # UI Layout
  ui <- fluidPage(
    tags$head(tags$style(
    HTML("
      .well { padding: 10px 12px; }
      .well .form-group { margin-bottom: 8px; }
      .radio-inline + .radio-inline { margin-left: 0; }
      .radio-inline { margin-right: 12px; }
      #brush_info {
        font-size: 10px;
        line-height: 1.3;
        padding: 6px 8px;
        margin-bottom: 8px;
      }
      #dist_type .radio-inline {
         font-size: 13px; font-weight: normal; align-items: center;
         display: inline-flex;}
      #dist_type .radio-inline input[type=\"radio\"] {
          position: static; margin: 0 5px 0 0;}
      @media (min-width: 768px) {
  .container-fluid > .row {
    display: flex;
    flex-wrap: nowrap;
  }
  .container-fluid > .row > .col-sm-3 {
    flex: 0 0 230px;
    width: 230px;
    max-width: 230px;
  }
  .container-fluid > .row > .col-sm-9 {
    flex: 1 1 auto;
    width: auto;
    min-width: 0;
  }
}
         "))
    ),
    titlePanel(paste("Interactive Symmetry Q-Q & Distribution Brushing:", x_name)),
    sidebarLayout(
      sidebarPanel(
        width = 3,
        actionButton("help_btn", " Instructions", icon = icon("circle-info"),
                     style = "margin-bottom: 5px; width: 100%; margin-top: 2px;
                             font-size: 12px"),
        radioButtons("dist_type",
                     label = tags$span("Distribution Plot:",
                                       style = "font-size: 12px; font-weight: 600;"),
                     choices = c("Hist" = "histogram", "Dens" = "density"),
                     selected = dist_type, inline = TRUE),
        conditionalPanel(
          condition = "input.dist_type == 'histogram'",
          sliderInput("n_bins", "Histogram Bins:",
                      min = 5, max = 50, value = bins, step = 1)
        ),
        sliderInput("p_power", "Power (p):",
                    min = -2, max = 2, value = p, step = 0.25, ticks = TRUE),
        checkboxInput("tukey_opt", "Tukey Option", value = tukey),
        verbatimTextOutput("brush_info"),
        actionButton("done_btn", "Done", icon = icon("check"),
                     class = "btn-success", style = "width: 100%; margin-top: 2px;
                                                     font-size: 12px")
      ),
      mainPanel(
        width = 9,
        fluidRow(
          #column(6, plotOutput("sym_plot", brush = "sym_brush", height = "460px")),
          column(6, plotOutput("sym_plot",
                               brush = brushOpts(id = "sym_brush", delay = 200,
                                                 delayType = "debounce",
                                                 resetOnNew = FALSE), height = "auto")),
          column(6, plotOutput("dist_plot", height = "auto"))
        )
      )
    )
  )

  # Server Logic
  server <- function(input, output, session) {

    # Help Modal Dialog
    help_modal <- function() {
      modalDialog(
        title = "Interactive Symmetry Q-Q & Distribution Brushing Instructions",
        tags$div(
          tags$p(tags$b("1. Symmetry Q-Q Plot (Left):"), " Plots lower-half distances from the median against upper-half distances. Points above y = x indicate the upper half stretches farther than the lower half (right skew)."),
          tags$p(tags$b("2. Linked Brushing:"), " Click and drag a rectangle on the left plot to highlight the matching lower-half and upper-half ranges on either side of the median (dashed line) in the distribution plot (right)."),
          tags$p(tags$b("3. Distribution Toggle:"), " Switch between a smooth kernel density curve and a histogram using the sidebar radio buttons."),
          tags$p(tags$b("4. Power (p):"), " Adjust p to see how re-expression shifts points toward the y = x symmetry line."),
          tags$p(tags$b("5. Export Selection:"), " Click Done to close the window and invisibly return the brushed pairs as a data frame.")
        ),
        easyClose = TRUE,
        footer = modalButton("Close")
      )
    }

    observeEvent(input$help_btn, {
      showModal(help_modal())
    })

    # Reactive data preparation (mirrors tukeyedar::eda_sym)
    data_prep <- reactive({
      p_val <- input$p_power
      x_trans <- if (p_val != 1) {
        tukeyedar::eda_re(x_raw, p = p_val, tukey = input$tukey_opt, base = base)
      } else {
        x_raw
      }
      x_trans <- x_trans[is.finite(x_trans)]

      med <- median(x_trans)
      len <- length(x_trans)
      x_sort <- sort(x_trans)
      n2 <- ifelse(len %% 2 == 0, len / 2, (len + 1) / 2)

      lower_dist <- sort(med - x_sort[1:n2])
      upper_dist <- sort(x_sort[(len + 1) - (1:n2)] - med)

      sym_df <- data.frame(
        id         = seq_len(n2),
        lower_dist = lower_dist,
        upper_dist = upper_dist,
        val_low    = med - lower_dist,
        val_high   = med + upper_dist
      )

      xlim_all <- range(c(x_trans, sym_df$val_low, sym_df$val_high), na.rm = TRUE)
      dens <- density(x_trans)

      brks <- seq(xlim_all[1], xlim_all[2], length.out = input$n_bins + 1)
      h_all <- hist(x_trans, breaks = brks, plot = FALSE)

      list(
        x_trans = x_trans,
        med     = med,
        sym_df  = sym_df,
        dens    = dens,
        h_all   = h_all,
        brks    = brks,
        xlim_all = xlim_all
      )
    })

    # Reactive point selection
    selected_points <- reactive({
      dp <- data_prep()
      brushedPoints(dp$sym_df, input$sym_brush,
                    xvar = "lower_dist", yvar = "upper_dist")
    })

    # Left Panel: Symmetry Q-Q Plot
    output$sym_plot <- renderPlot({
      dp <- data_prep()
      sym_df <- dp$sym_df

      plotcol <- rgb(1 - grey, 1 - grey, 1 - grey)
      par(pty = "s", mar = c(4, 4, 3, 1), col = plotcol, col.axis = plotcol, col.lab = plotcol)

      p_label <- paste0("p = ", input$p_power, ifelse(input$tukey_opt, " (Tukey)", " (Box-Cox)"))
      xylim <- range(c(sym_df$lower_dist, sym_df$upper_dist), na.rm = TRUE)

      plot(sym_df$lower_dist, sym_df$upper_dist, type = "n",
           xlim = xylim, ylim = xylim,
           xlab = "Lower half (median - x)",
           ylab = "Upper half (x - median)", las = 1,
           main = paste("Symmetry Q-Q Plot:", p_label), col.main = plotcol)

      # Inner quantile shading box (matches eda_sym: 0 to 0.5 + inner/2)
      b.val <- c(0, 0.5 + inner / 2)
      qx <- quantile(sym_df$lower_dist, b.val, na.rm = TRUE)
      qy <- quantile(sym_df$upper_dist, b.val, na.rm = TRUE)
      sq <- par("usr")
      rect(qx[1], sq[3], qx[2], sq[4], col = rgb(0, 0, 0, 0.05), border = NA)
      rect(sq[1], qy[1], sq[2], qy[2], col = rgb(0, 0, 0, 0.05), border = NA)

      abline(0, 1, col = plotcol)
      points(sym_df$lower_dist, sym_df$upper_dist,
             pch = 21, col = "grey50", bg = "grey80", cex = 1.1)

      sel <- selected_points()
      if (nrow(sel) > 0) {
        points(sel$lower_dist, sel$upper_dist,
               pch = 21, col = "darkred", bg = "orange", cex = 1.4)
      }
      box(col = plotcol)
    },
    height = function() {
      w <- session$clientData$output_sym_plot_width
      if (is.null(w)) 460 else w }
    )

    # Right Panel: Density or Histogram Distribution
    output$dist_plot <- renderPlot({
      dp <- data_prep()
      med <- dp$med
      sel <- selected_points()

      plotcol <- rgb(1 - grey, 1 - grey, 1 - grey)
      par(pty = "s", mar = c(4, 4, 3, 1), col = plotcol, col.axis = plotcol, col.lab = plotcol)

      if (input$dist_type == "density") {
        d <- dp$dens
        plot(d$x, d$y, type = "n", xlim = range(d$x), ylim = c(0, max(d$y)),
             xlab = x_name, ylab = "Density", las = 1,
             main = paste("Density Distribution:", x_name), col.main = plotcol)

        polygon(c(d$x, rev(d$x)), c(d$y, rep(0, length(d$y))),
                col = adjustcolor("grey", alpha.f = 0.4), border = "grey50")

        if (nrow(sel) > 0) {
          r_low  <- range(sel$val_low, na.rm = TRUE)
          r_high <- range(sel$val_high, na.rm = TRUE)

          # Lower-half highlight
          if (r_low[1] == r_low[2]) {
            abline(v = r_low[1], col = "darkorange", lwd = 2.5)
          } else {
            idx_l <- d$x >= r_low[1] & d$x <= r_low[2]
            if (any(idx_l)) {
              polygon(c(d$x[idx_l], rev(d$x[idx_l])), c(d$y[idx_l], rep(0, sum(idx_l))),
                      col = adjustcolor("orange", alpha.f = 0.75), border = "grey40")
            }
          }

          # Upper-half highlight
          if (r_high[1] == r_high[2]) {
            abline(v = r_high[1], col = "darkorange", lwd = 2.5)
          } else {
            idx_h <- d$x >= r_high[1] & d$x <= r_high[2]
            if (any(idx_h)) {
              polygon(c(d$x[idx_h], rev(d$x[idx_h])), c(d$y[idx_h], rep(0, sum(idx_h))),
                      col = adjustcolor("orange", alpha.f = 0.75), border = "grey40")
            }
          }
        }
      } else {
        h_all <- dp$h_all
        brks  <- dp$brks
        plot(h_all, xlim = dp$xlim_all, ylim = c(0, max(h_all$counts)),
             col = adjustcolor("grey", alpha.f = 0.4), border = "grey50",
             xlab = x_name, ylab = "Count", las = 1,
             main = paste("Histogram:", x_name), col.main = plotcol)

        if (nrow(sel) > 0) {
          r_low  <- range(sel$val_low, na.rm = TRUE)
          r_high <- range(sel$val_high, na.rm = TRUE)

          # Lower-half highlight
          if (r_low[1] == r_low[2]) {
            abline(v = r_low[1], col = "darkorange", lwd = 2.5)
          } else {
            h_low <- hist(sel$val_low, breaks = brks, plot = FALSE)
            plot(h_low, add = TRUE, col = adjustcolor("orange", alpha.f = 0.75), border = "grey40")
          }

          # Upper-half highlight
          if (r_high[1] == r_high[2]) {
            abline(v = r_high[1], col = "darkorange", lwd = 2.5)
          } else {
            h_high <- hist(sel$val_high, breaks = brks, plot = FALSE)
            plot(h_high, add = TRUE, col = adjustcolor("orange", alpha.f = 0.75), border = "grey40")
          }
        }
      }

      # Dashed median line to mark the center of symmetry
      abline(v = med, col = "grey30", lty = 2, lwd = 1.5)
      box(col = plotcol)
    },
    height = function() {
      w <- session$clientData$output_dist_plot_width
      if (is.null(w)) 460 else w }
    )

    # Sidebar Summary
    output$brush_info <- renderPrint({
      dp <- data_prep()
      sym_df <- dp$sym_df
      sel <- selected_points()
      if (nrow(sel) == 0) {
        cat("No points selected.")
      } else {
        cat(sprintf("Selected %d / %d\n", nrow(sel), nrow(sym_df)))
        cat(sprintf("Median: %.2f\n", dp$med))
        cat(sprintf("Lower:[%.2f, %.2f]\n", min(sel$val_low), max(sel$val_low)))
        cat(sprintf("Upper:[%.2f, %.2f]", min(sel$val_high), max(sel$val_high)))
      }
    })

    # Invisible Export on Done
    observeEvent(input$done_btn, {
      sel <- selected_points()
      out <- sel[, c("id", "lower_dist", "upper_dist", "val_low", "val_high"), drop = FALSE]
      attr(out, "p") <- input$p_power
      attr(out, "tukey") <- input$tukey_opt
      stopApp(out)
    })
  }

  res <- runApp(shinyApp(ui, server))
  invisible(res)
}
