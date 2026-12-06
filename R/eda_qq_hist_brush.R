#' @export
#' @import shiny
#' @importFrom graphics par plot rect abline points box hist legend
#' @importFrom stats quantile median
#' @importFrom grDevices rgb adjustcolor
#' @title Interactive Linked Brushing for Q-Q and Stacked Histogram Distributions
#'
#' @description \code{eda_qq_hist_brush} launches an interactive Shiny application
#'   featuring side-by-side linked brushing between an empirical Q-Q (or Tukey M-D) plot
#'   and vertically stacked histograms.
#'
#' @param x A numeric vector, or a data frame containing continuous and categorical variables.
#' @param y A numeric vector, or unquoted column name if \code{x} is a data frame.
#' @param fac Unquoted categorical factor column name if \code{x} is a data frame.
#' @param p Numeric; initial power transformation exponent passed to \code{\link[tukeyedar]{eda_qq}} (defaults to \code{1}).
#' @param tukey Logical; initial setting for Tukey power transformation vs Box-Cox (defaults to \code{FALSE}).
#' @param md Logical; if \code{TRUE}, initializes the left panel as a Tukey Mean-Difference plot (defaults to \code{FALSE}).
#' @param bins Integer; number of histogram bins (defaults to \code{10}).
#' @param inner Fraction of inner data captured by the quantile shading box (defaults to \code{0.75}).
#' @param grey Grey level applied to plot borders and axis annotations (\code{0} to \code{1}, with \code{1} = black).
#' @param xlab Label for the x-variable. Defaults to the variable or factor level name.
#' @param ylab Label for the y-variable. Defaults to the variable or factor level name.
#' @param ... Additional data-processing arguments passed directly to \code{\link[tukeyedar]{eda_qq}}
#'   (e.g., \code{base}, \code{fx}, \code{fy}, \code{q.type}, or \code{switch}).
#'
#' @return Launches an interactive Shiny application in the default web browser or
#'   RStudio viewer pane. When exited via the \strong{Done} button, invisibly returns
#'   a \code{data.frame} of the currently brushed quantile pairs with columns:
#'   \itemize{
#'     \item \code{id}: Integer index of the matched quantile pair.
#'     \item Two numeric columns named after the input variables (or factor levels),
#'       containing the quantile values under the active power transformation.
#'   }
#'   The returned object also includes \code{p} and \code{tukey} attributes recording
#'   the transformation settings active at export. If no points are brushed, a
#'   0-row \code{data.frame} is returned.
#'
#' @details
#' The function uses \code{tukeyedar::eda_qq(..., plot = FALSE)} as a reactive data-preparation engine
#' to perform missing value removal, power transformations (\code{p}), axis formula evaluations
#' (\code{fx}, \code{fy}), and quantile interpolation across unequal batch sizes.
#'
#' \bold{Note on Graphical Parameters:} Graphical rendering parameters of \code{\link[tukeyedar]{eda_qq}}
#' (such as \code{pch}, \code{p.col}, \code{qcol}, or \code{tails}) are ignored during the data prep step
#' because \code{plot = FALSE} disables \code{eda_qq}'s internal static graphics engine.
#'
#' Clicking \strong{Done} closes the application and invisibly returns the
#' selected quantile pairs to the R session.
#'
#' @seealso \code{\link[tukeyedar]{eda_qq}}, \code{\link{eda_qq_dens_brush}}
#'
#' @examples
#' \dontrun{
#' library(tukeyedar)
#' library(tukeyedarbrush)
#' library(shiny)
#'
#' singer <- lattice::singer
#' bass2  <- subset(singer, voice.part == "Bass 2", select = height, drop = TRUE)
#' tenor1 <- subset(singer, voice.part == "Tenor 1", select = height, drop = TRUE)
#'
#' eda_qq_hist_brush(bass2, tenor1, xlab = "Bass 2", ylab = "Tenor 1")
#'
#' # To save selected points to data frame:
#' sel <- eda_qq_hist_brush(bass2, tenor1)
#' sel
#' attributes(sel)
#' }

eda_qq_hist_brush <- function(x, y = NULL, fac = NULL, p = 1, tukey = FALSE, md = FALSE,
                              bins = 10, inner = 0.75, grey = 0.6,
                              xlab = NULL, ylab = NULL, ...) {

  # Capture caller environment for NSE evaluation
  caller_env <- parent.frame()

  # Forward call to eda_qq using match.call to preserve NSE
  call_qq <- match.call(expand.dots = TRUE)
  call_qq[[1]]  <- quote(tukeyedar::eda_qq)
  call_qq$plot  <- FALSE
  call_qq$grey  <- NULL
  call_qq$md    <- NULL
  call_qq$bins  <- NULL
  call_qq$inner <- NULL

  # Initial evaluation to extract column names for UI title
  initial_prep <- eval(call_qq, caller_env)
  x_name <- names(initial_prep$data)[1]
  y_name <- names(initial_prep$data)[2]

  # UI Layout ----
  ui <- fluidPage(

    tags$head(tags$style( HTML("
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
     }"
    ))),

    titlePanel(paste("Interactive Q-Q & Histogram Brushing:", x_name, "vs", y_name)),
    sidebarLayout(
      sidebarPanel(
        width = 3,
        actionButton("help_btn", " Instructions", icon = icon("circle-info"),
                     style = "margin-bottom: 15px; width: 100%;"),
        sliderInput("p_power", "Power (p):",
                    min = -2, max = 2, value = p, step = 0.25, ticks = TRUE),
        sliderInput("n_bins", "Histogram Bins:",
                    min = 5, max = 50, value = bins, step = 1),
        checkboxInput("tukey_opt", "Tukey Power (p)", value = tukey),
        checkboxInput("md_opt", "Tukey M-D Plot", value = md),
        verbatimTextOutput("brush_info"),
        actionButton("done_btn", "Done", icon = icon("check"),
                     class = "btn-success", style = "width: 100%; margin-top: 10px;")
      ),
      mainPanel(
        width = 9,
        fluidRow(
          column(6, plotOutput("qq_plot", brush = "qq_brush", height = "460px")),
          column(6, plotOutput("hist_plot", height = "460px"))
        )
      )
    )
  )

  # Server Logic ----
  server <- function(input, output, session) {

    # Function to construct the modal dialog
    help_modal <- function() {
      modalDialog(
        title = "Interactive Q-Q & Histogram Brushing Instructions",
        tags$div(
          tags$p(tags$b("1. Linked Brushing:"), " Click and drag a 2D selection rectangle over points on the left plot (Q-Q or Mean-Difference)."),
          tags$p(tags$b("2. Histogram Highlights:"), " The stacked histograms on the right dynamically highlight the brushed quantile subsets in orange."),
          tags$p(tags$b("3. Single-Value / Tied Quantiles:"), " If brushed points share identical values (zero-width range), vertical indicator lines are drawn on the histograms."),
          tags$p(tags$b("4. Power Transformation (p):"), " Use the slider to re-express data dynamically across Tukey's ladder of powers."),
          tags$p(tags$b("5. Mean-Difference View:"), " Toggle the Tukey M-D checkbox to switch the left plot to a Mean-Difference representation.")
        ),
        easyClose = TRUE,
        footer = modalButton("Close")
      )
    }

    observeEvent(input$help_btn, {
      showModal(help_modal())
    })

    # Reactive data transformation & binning engine
    data_prep <- reactive({
      current_call <- call_qq
      current_call$p <- input$p_power
      current_call$tukey <- input$tukey_opt

      qq_prep <- eval(current_call, caller_env)
      qq_data <- qq_prep$data

      qx_vec <- qq_data[[x_name]]
      qy_vec <- qq_data[[y_name]]

      qq_df <- data.frame(
        id   = seq_along(qx_vec),
        x    = qx_vec,
        y    = qy_vec,
        md_x = (qx_vec + qy_vec) * 0.5,
        md_y = qy_vec - qx_vec
      )

      xlim_all <- range(c(qq_df$x, qq_df$y), na.rm = TRUE)
      brks <- seq(xlim_all[1], xlim_all[2], length.out = input$n_bins + 1)

      hx <- hist(qq_df$x, breaks = brks, plot = FALSE)
      hy <- hist(qq_df$y, breaks = brks, plot = FALSE)

      list(qq_df = qq_df, hx = hx, hy = hy, brks = brks, xlim_all = xlim_all)
    })

    # Reactive point selection mapped to active plot mode
    selected_points <- reactive({
      dp <- data_prep()
      xvar <- ifelse(input$md_opt, "md_x", "x")
      yvar <- ifelse(input$md_opt, "md_y", "y")
      brushedPoints(dp$qq_df, input$qq_brush, xvar = xvar, yvar = yvar)
    })

    # Left Panel: Empirical Q-Q or Tukey M-D Plot
    output$qq_plot <- renderPlot({
      dp <- data_prep()
      qq_df <- dp$qq_df

      plotcol <- rgb(1 - grey, 1 - grey, 1 - grey)
      par(pty = "s", mar = c(4, 4, 3, 1), col = plotcol, col.axis = plotcol, col.lab = plotcol)

      p_label <- paste0("p = ", input$p_power, ifelse(input$tukey_opt, " (Tukey)", " (Box-Cox)"))

      if (!input$md_opt) {
        # --- Standard Empirical Q-Q Plot ---
        xylim <- range(c(qq_df$x, qq_df$y), na.rm = TRUE)
        plot(qq_df$x, qq_df$y, type = "n", xlim = xylim, ylim = xylim,
             xlab = x_name, ylab = y_name, las = 1,
             main = paste("Empirical Q-Q Plot:", p_label), col.main = plotcol)

        b.val <- c(0.5 - inner / 2, 0.5 + inner / 2)
        qx <- quantile(qq_df$x, b.val, na.rm = TRUE)
        qy <- quantile(qq_df$y, b.val, na.rm = TRUE)
        sq <- par("usr")
        rect(qx[1], sq[3], qx[2], sq[4], col = rgb(0, 0, 0, 0.05), border = NA)
        rect(sq[1], qy[1], sq[2], qy[2], col = rgb(0, 0, 0, 0.05), border = NA)

        abline(0, 1, col = plotcol)
        abline(v = median(qq_df$x, na.rm = TRUE), col = "grey80", lty = 2)
        abline(h = median(qq_df$y, na.rm = TRUE), col = "grey80", lty = 2)

        points(qq_df$x, qq_df$y, pch = 21, col = "grey50", bg = "grey80", cex = 1.1)

        sel <- selected_points()
        if (nrow(sel) > 0) {
          points(sel$x, sel$y, pch = 21, col = "darkred", bg = "orange", cex = 1.4)
        }
      } else {
        # --- Tukey Mean-Difference Plot ---
        xlim_md <- range(qq_df$md_x, na.rm = TRUE)
        ylim_md <- range(c(0, qq_df$md_y), na.rm = TRUE)

        plot(qq_df$md_x, qq_df$md_y, type = "n", xlim = xlim_md, ylim = ylim_md,
             xlab = paste("Mean of", x_name, "and", y_name),
             ylab = paste(y_name, "-", x_name), las = 1,
             main = paste("Tukey M-D Plot:", p_label), col.main = plotcol)

        b.val <- c(0.5 - inner / 2, 0.5 + inner / 2)
        qmd_y <- quantile(qq_df$md_y, b.val, na.rm = TRUE)
        sq <- par("usr")
        rect(sq[1], qmd_y[1], sq[2], qmd_y[2], col = rgb(0, 0, 0, 0.05), border = NA)

        abline(h = 0, col = plotcol)
        abline(v = median(qq_df$md_x, na.rm = TRUE), col = "grey80", lty = 2)
        abline(h = median(qq_df$md_y, na.rm = TRUE), col = "grey80", lty = 2)

        points(qq_df$md_x, qq_df$md_y, pch = 21, col = "grey50", bg = "grey80", cex = 1.1)

        sel <- selected_points()
        if (nrow(sel) > 0) {
          points(sel$md_x, sel$md_y, pch = 21, col = "darkorange", bg = "orange", cex = 1.4)
        }
      }
      box(col = plotcol)
    })

    # Right Panel: Stacked Histograms (matching 460px height of Q-Q plot)
    output$hist_plot <- renderPlot({
      dp <- data_prep()
      hx <- dp$hx
      hy <- dp$hy
      brks <- dp$brks
      xlim_all <- dp$xlim_all

      plotcol <- rgb(1 - grey, 1 - grey, 1 - grey)
      ylim_hist <- range(c(0, hx$counts, hy$counts), na.rm = TRUE)

      # Stack 2 plots vertically within the 460px canvas
      par(mfrow = c(2, 1), mar = c(3, 4, 2.5, 1), col = plotcol, col.axis = plotcol, col.lab = plotcol)

      sel <- selected_points()

      # --- Top Histogram: X ---
      plot(hx, xlim = xlim_all, ylim = ylim_hist,
           col = adjustcolor("grey", alpha.f = 0.4), border = "grey",
           xlab = "", ylab = "Count", las = 1,
           main = paste("Histogram:", x_name), col.main = plotcol)

      if (nrow(sel) > 0) {
        rx <- range(sel$x, na.rm = TRUE)
        if (rx[1] == rx[2]) {
          abline(v = rx[1], col = "darkorange", lwd = 2.5)
        } else {
          hx_sel <- hist(sel$x, breaks = brks, plot = FALSE)
          plot(hx_sel, add = TRUE, col = adjustcolor("orange", alpha.f = 0.75), border = "grey40")
        }
      }
      box(col = plotcol)

      # --- Bottom Histogram: Y ---
      par(mar = c(4, 4, 2, 1))
      plot(hy, xlim = xlim_all, ylim = ylim_hist,
           col = adjustcolor("grey", alpha.f = 0.4), border = "grey",
           xlab = "Value", ylab = "Count", las = 1,
           main = paste("Histogram:", y_name), col.main = plotcol)

      if (nrow(sel) > 0) {
        ry <- range(sel$y, na.rm = TRUE)
        if (ry[1] == ry[2]) {
          abline(v = ry[1], col = "darkorange", lwd = 2.5, lty = 2)
        } else {
          hy_sel <- hist(sel$y, breaks = brks, plot = FALSE)
          plot(hy_sel, add = TRUE, col = adjustcolor("orange", alpha.f = 0.75), border = "grey40")
        }
      }
      box(col = plotcol)
    })

    # Sidebar Summary
    output$brush_info <- renderPrint({
      dp <- data_prep()
      qq_df <- dp$qq_df
      sel <- selected_points()
      if (nrow(sel) == 0) {
        cat("No points selected.\nDrag a selection box over points on the left plot.")
      } else {
        cat(sprintf("Selected %d / %d \n", nrow(sel), nrow(qq_df)))
        cat(sprintf("%s:[%.2f, %.2f]\n", x_name, min(sel$x), max(sel$x)))
        cat(sprintf("%s:[%.2f, %.2f]", y_name, min(sel$y), max(sel$y)))
      }
    })

    # Export selected points to output
    observeEvent(input$done_btn, {
      sel <- selected_points()
      out <- sel[, c("id", "x", "y"), drop = FALSE]
      names(out) <- c("id", x_name, y_name)
      attr(out, "p") <- input$p_power
      attr(out, "tukey") <- input$tukey_opt
      stopApp(out)
    })

  }

  res <- runApp(shinyApp(ui, server))
  invisible(res)
}
