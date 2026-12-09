library(shiny)
library(bslib)
library(ggplot2)
library(plotly)

# Rows are stored in random order, so head(n) is a stable random sample
pitches <- as.data.frame(readRDS("savant_pitches_app.rds"))

# Columns the app needs that may be missing from a rebuilt data file
if (!"move_dir" %in% names(pitches)) {
  pitches$move_dir <- atan2(pitches$pfx_z, pitches$pfx_x) * 180 / pi
}
if (!"month" %in% names(pitches)) pitches$month <- as.integer(format(as.Date(pitches$game_date), "%m"))
if (!"day" %in% names(pitches)) pitches$day <- as.integer(format(as.Date(pitches$game_date), "%d"))
pitches$game_date <- as.Date(pitches$game_date)
pitches$pitch_name[pitches$pitch_name == ""] <- NA
# Shuffle so head(n) is a random sample whatever the file's row order
set.seed(4072)
pitches <- pitches[sample.int(nrow(pitches)), ]
rownames(pitches) <- NULL
# pfx_x and pfx_z are stored in feet; display them in inches
pitches$pfx_x <- 12 * pitches$pfx_x
pitches$pfx_z <- 12 * pitches$pfx_z
# Predicted movement: total first (from the feet values), then convert to inches
pitches$pred_total <- 12 * sqrt(pitches$pred_x^2 + pitches$pred_z^2)
pitches$pred_x <- 12 * pitches$pred_x
pitches$pred_z <- 12 * pitches$pred_z
# plate_x and plate_z are also in feet
pitches$plate_x <- 12 * pitches$plate_x
pitches$plate_z <- 12 * pitches$plate_z

# Display label -> column in `pitches`
vars <- c(
  "Speed (mph)"                  = "release_speed",
  "Effective speed (mph)"        = "effective_speed",
  "Pitch type"                   = "pitch_name",
  "Spin rate (rpm)"              = "release_spin_rate",
  "Spin axis (deg)"              = "spin_axis",
  "Horizontal movement (in)"     = "pfx_x",
  "Vertical movement (in)"       = "pfx_z",
  "Total movement (in)"          = "total_movement",
  "Movement direction (deg)"     = "move_dir",
  "Pred. Hor Movement (in)"      = "pred_x",
  "Pred. Vert Movement (in)"     = "pred_z",
  "Pred. Total Movement (in)"    = "pred_total",
  "Position in x (in)"            = "plate_x",
  "Position in z (in)"            = "plate_z",
  "Velocity at 50 ft, x (ft/s)"  = "vx0",
  "Velocity at 50 ft, y (ft/s)"  = "vy0",
  "Velocity at 50 ft, z (ft/s)"  = "vz0",
  "Acceleration at 50 ft, x (ft/s\u00B2)" = "ax",
  "Acceleration at 50 ft, y (ft/s\u00B2)" = "ay",
  "Acceleration at 50 ft, z (ft/s\u00B2)" = "az",
  "Prediction Error, x (in)"     = "err_x",
  "Prediction Error, z (in)"     = "err_z",
  "Prediction Error, total (in)" = "err_total"
)
# Pitch type is categorical, so it gets a selection box filter instead of a slider
# Predicted movement is selectable for axes/color but has no slider
no_slider <- c("pred_x", "pred_z", "pred_total")
num_vars <- vars[vapply(vars, function(v) is.numeric(pitches[[v]]), logical(1)) &
                   !(vars %in% no_slider)]
# Extra categorical choices available only in the Color selector
color_only <- c("Ballpark" = "home_team", "Pitching Team" = "fielding_team",
                "Pitch Result" = "description", "Pitcher" = "pname")
color_vars <- c(vars, color_only)
defaults <- list(x = "Horizontal movement (in)", y = "Vertical movement (in)",
                 z = "Speed (mph)", color = "Spin axis (deg)")

# Slider limits come from the data, rounded outward to a sensible step
slider_spec <- lapply(num_vars, function(v) {
  r <- range(pitches[[v]], na.rm = TRUE)
  step <- 10^floor(log10(diff(r) / 100))
  list(min = floor(r[1] / step) * step, max = ceiling(r[2] / step) * step,
       step = step)
})

month_choices <- c("All", setNames(sort(unique(pitches$month)),
                                   month.abb[sort(unique(pitches$month))]))
day_choices <- c("All", sort(unique(pitches$day)))
team_choices <- c("All", sort(unique(pitches$fielding_team)))
pitcher_choices <- c("All", sort(unique(pitches$pname)))
type_choices <- c("All", sort(unique(na.omit(pitches$pitch_name))))
result_choices <- c("All", sort(unique(na.omit(pitches$description))))

# Put each input's label to the left of the control to save vertical space
inline_labels_css <- "
  .sidebar .shiny-input-container {
    display: flex; align-items: center; gap: 8px; margin-bottom: 0.4rem;
  }
  .sidebar .shiny-input-container > label {
    flex: 0 0 125px; margin: 0; font-size: 0.85rem; line-height: 1.15;
  }
  .sidebar .shiny-input-container > div,
  .sidebar .shiny-input-container > .irs { flex: 1 1 auto; min-width: 0; }
  .sidebar .irs { margin-top: -0.2rem; }
  .sidebar .sidebar-content { padding-top: 0.5rem; }
  .sidebar .sidebar-content.bslib-gap-spacing { gap: 0.5rem !important; }
  .sidebar hr { margin: 0.3rem 0; }
  .sidebar .pair-row .shiny-input-container > label { flex: 0 0 auto; }
  .sidebar .slider-grid .shiny-input-container > label { flex: 0 0 105px; }
  .sidebar .slider-grid { row-gap: 1.2rem !important; }
  .sidebar .slider-grid .shiny-input-container { margin-bottom: 0.3rem; }
  .sidebar .pair-row .selectize-input { overflow: hidden; }
  .sidebar h6 { margin: 0; }
"

pair <- function(...) {
  layout_columns(col_widths = c(6, 6), fill = FALSE, class = "pair-row",
                 gap = "0.5rem", ...)
}

ui <- page_navbar(
  title = "2026 Pitch Explorer",
  id = "tab",
  header = tags$head(tags$style(HTML(inline_labels_css))),
  sidebar = sidebar(
    width = 560,
    selectInput("x", "X-axis", names(vars), selected = defaults$x),
    selectInput("y", "Y-axis", names(vars), selected = defaults$y),
    conditionalPanel(
      "input.tab == '3-D Plot'",
      selectInput("z", "Z-axis", names(color_vars), selected = defaults$z)
    ),
    selectInput("color", "Color", names(color_vars), selected = defaults$color),
    layout_columns(
      col_widths = c(5, 7), fill = FALSE, class = "pair-row", gap = "0.5rem",
      checkboxInput("freeze", "Freeze axis limits", FALSE),
      sliderInput("max_pts", "Max points", min = 1000, max = 100000,
                  value = 20000, step = 1000, ticks = FALSE)
    ),
    selectInput("ptype", "Pitch type", type_choices, selected = "All",
                multiple = TRUE),
    selectInput("pres", "Pitch Result", result_choices, selected = "All",
                multiple = TRUE),
    pair(
      selectInput("arm", "Pitcher Arm", c("Both", "R", "L")),
      selectInput("home", "Ballpark", c("All", sort(unique(pitches$home_team))),
                  selected = "All", multiple = TRUE)
    ),
    pair(
      selectInput("team", "Pitching Team", team_choices, selected = "All",
                  multiple = TRUE),
      selectInput("pitcher", "Pitcher", pitcher_choices, selected = "All",
                  multiple = TRUE)
    ),
    pair(
      selectInput("month", "Month", month_choices, selected = "All",
                  multiple = TRUE),
      selectInput("day", "Day", day_choices, selected = "All", multiple = TRUE)
    ),
    h6("Filters"),
    do.call(layout_columns, c(
      list(col_widths = 6, fill = FALSE, class = "slider-grid", gap = "0.5rem"),
      lapply(names(num_vars), function(lbl) {
        s <- slider_spec[[lbl]]
        sliderInput(paste0("rng_", num_vars[[lbl]]), lbl, min = s$min,
                    max = s$max, value = c(s$min, s$max), step = s$step,
                    ticks = FALSE)
      })
    ))
  ),
  nav_panel(
    "2-D Plot",
    card(
      tags$div(
        style = "position: relative; height: 100%;",
        plotOutput("plot", height = "100%",
                   hover = hoverOpts("hover", delay = 50, delayType = "debounce")),
        uiOutput("tooltip")
      )
    )
  ),
  nav_panel(
    "3-D Plot",
    card(plotlyOutput("plot3d", height = "100%"))
  )
)

server <- function(input, output, session) {
  # Multi-select boxes: "All" is exclusive. Picking anything else turns it off,
  # picking "All" (or clearing the box) turns everything else off.
  all_exclusive <- function(id) {
    force(id)
    prev <- "All"
    observeEvent(input[[id]], {
      s <- input[[id]]
      new <- s
      if (length(s) == 0) {
        new <- "All"
      } else if ("All" %in% s && length(s) > 1) {
        new <- if ("All" %in% prev) setdiff(s, "All") else "All"
      }
      prev <<- new
      if (!setequal(new, s) || length(s) == 0) {
        updateSelectInput(session, id, selected = new)
      }
    }, ignoreNULL = FALSE)
  }
  for (id in c("home", "team", "pitcher", "month", "day", "ptype", "pres")) all_exclusive(id)

  # Pitcher choices follow the pitching team
  observeEvent(input$team, {
    d <- if (not_all(input$team)) pitches[pitches$fielding_team %in% input$team, ] else pitches
    updateSelectizeInput(session, "pitcher",
                         choices = c("All", sort(unique(d$pname))),
                         selected = "All", server = TRUE)
  }, ignoreInit = TRUE)

  not_all <- function(x) !is.null(x) && length(x) > 0 && !("All" %in% x)

  filtered <- reactive({
    d <- pitches
    if (input$arm != "Both") d <- d[d$p_throws == input$arm, ]
    if (not_all(input$home)) d <- d[d$home_team %in% input$home, ]
    if (not_all(input$team)) d <- d[d$fielding_team %in% input$team, ]
    if (not_all(input$pitcher)) d <- d[d$pname %in% input$pitcher, ]
    if (not_all(input$month)) d <- d[d$month %in% as.integer(input$month), ]
    if (not_all(input$day)) d <- d[d$day %in% as.integer(input$day), ]
    if (not_all(input$ptype)) d <- d[d$pitch_name %in% input$ptype, ]
    if (not_all(input$pres)) d <- d[d$description %in% input$pres, ]
    for (lbl in names(num_vars)) {
      v <- num_vars[[lbl]]
      r <- input[[paste0("rng_", v)]]
      req(r)
      s <- slider_spec[[lbl]]
      # Rows with missing values are only dropped when a slider is narrowed
      if (r[1] > s$min || r[2] < s$max) {
        d <- d[!is.na(d[[v]]) & d[[v]] >= r[1] & d[[v]] <= r[2], ]
      }
    }
    d
  })

  plot_data <- reactive(head(filtered(), input$max_pts))

  # Frozen axis limits: captured when the box is checked, released when the
  # x, y or z selection changes
  frozen <- reactiveVal(NULL)
  axis_limits <- function(x) {
    if (is.numeric(x)) {
      r <- range(x, na.rm = TRUE)
      r + c(-1, 1) * 0.05 * diff(r)
    } else {
      sort(unique(x))
    }
  }
  observeEvent(input$freeze, {
    if (isTRUE(input$freeze)) {
      d <- isolate(plot_data())
      frozen(list(x = axis_limits(d[[vars[[input$x]]]]),
                  y = axis_limits(d[[vars[[input$y]]]]),
                  z = axis_limits(d[[color_vars[[input$z]]]])))
    } else {
      frozen(NULL)
    }
  })
  observeEvent(list(input$x, input$y, input$z), {
    frozen(NULL)
    if (isTRUE(input$freeze)) updateCheckboxInput(session, "freeze", value = FALSE)
  }, ignoreInit = TRUE)

  count_sub <- function(d) {
    n_full <- nrow(filtered())
    if (n_full > nrow(d)) {
      sprintf("%s of %s pitches (random sample)",
              format(nrow(d), big.mark = ","), format(n_full, big.mark = ","))
    } else {
      paste0(format(nrow(d), big.mark = ","), " pitches")
    }
  }

  output$plot <- renderPlot({
    d <- plot_data()
    validate(need(nrow(d) > 0, "No pitches match the current filters."))

    xv <- vars[[input$x]]
    yv <- vars[[input$y]]
    cv <- color_vars[[input$color]]
    fz <- frozen()

    p <- ggplot(d, aes(.data[[xv]], .data[[yv]], colour = .data[[cv]])) +
      geom_point(size = 3, alpha = 0.6, na.rm = TRUE)

    p <- p + if (is.numeric(d[[cv]])) {
      scale_colour_viridis_c(name = input$color)
    } else {
      scale_colour_hue(name = input$color, na.value = "grey60")
    }

    if (!is.null(fz)) {
      if (is.numeric(d[[xv]])) {
        xlim <- fz$x
      } else {
        xlim <- NULL
        p <- p + scale_x_discrete(limits = fz$x)
      }
      if (is.numeric(d[[yv]])) {
        ylim <- fz$y
      } else {
        ylim <- NULL
        p <- p + scale_y_discrete(limits = fz$y)
      }
      p <- p + coord_cartesian(xlim = xlim, ylim = ylim, expand = FALSE)
    }

    sub <- count_sub(d)

    p +
      labs(title = paste(input$color, "vs", input$x, "and", input$y),
           subtitle = sub, x = input$x, y = input$y) +
      theme_minimal(base_size = 16) +
      theme(axis.title = element_text(size = 18),
            plot.title = element_text(size = 22, face = "bold"))
  })

  # Track the 3-D camera as the user rotates or zooms
  camera3d <- reactiveVal(NULL)
  observeEvent(event_data("plotly_relayout", source = "plot3d"), {
    ed <- event_data("plotly_relayout", source = "plot3d")
    if (!is.null(ed[["scene.camera"]])) camera3d(ed[["scene.camera"]])
  })

  output$plot3d <- renderPlotly({
    d <- plot_data()
    validate(need(nrow(d) > 0, "No pitches match the current filters."))

    xv <- vars[[input$x]]
    yv <- vars[[input$y]]
    zv <- color_vars[[input$z]]
    cv <- color_vars[[input$color]]
    fz <- frozen()

    fmt <- function(v, x) {
      if (is.character(x)) return(x)
      sprintf(if (v %in% c("release_spin_rate", "spin_axis", "move_dir")) "%.0f" else "%.1f", x)
    }
    tip <- do.call(paste, c(
      list(paste0("<b>", d$pname, "</b>"),
           paste0("Pitching Team: ", d$fielding_team),
           paste0("Ballpark: ", d$home_team),
           paste0("Pitcher Arm: ", d$p_throws),
           paste0("Date: ", format(d$game_date)),
           paste0("Pitch Result: ", d$description)),
      lapply(names(vars), function(lbl) paste0(lbl, ": ", fmt(vars[[lbl]], d[[vars[[lbl]]]]))),
      sep = "<br>"))

    pd <- data.frame(x = d[[xv]], y = d[[yv]], z = d[[zv]], tip = tip)
    numeric_color <- is.numeric(d[[cv]])
    if (numeric_color) {
      pd$col <- d[[cv]]
      pal <- viridisLite::viridis(100)
    } else {
      pd$col <- factor(d[[cv]])
      pal <- scales::hue_pal()(nlevels(pd$col))
    }

    axis <- function(title, lim) {
      a <- list(title = title)
      if (!is.null(lim) && is.numeric(lim)) a$range <- lim
      a
    }

    # Camera: while frozen, re-apply the last orientation the user set so it
    # survives redraws (e.g. a color change); otherwise start at the default view
    cam <- NULL
    if (is.null(fz)) camera3d(NULL) else cam <- isolate(camera3d())

    fig <- plot_ly(pd, x = ~x, y = ~y, z = ~z, color = ~col, colors = pal,
                   source = "plot3d",
                   type = "scatter3d", mode = "markers", text = ~tip,
                   hoverinfo = "text",
                   marker = list(size = 3, opacity = 0.7)) |>
      layout(
        title = list(text = paste0(paste0(input$color, " vs ", input$x, ", ", input$y,
                                          " and ", input$z),
                                   "<br><sup>", count_sub(d), "</sup>")),
        scene = list(xaxis = axis(input$x, fz$x), yaxis = axis(input$y, fz$y),
                     zaxis = axis(input$z, fz$z), camera = cam),
        legend = list(title = list(text = input$color)),
        margin = list(t = 70)
      )
    if (numeric_color) fig <- colorbar(fig, title = input$color)
    event_register(fig, "plotly_relayout")
  })

  output$tooltip <- renderUI({
    h <- input$hover
    req(h)
    pt <- nearPoints(plot_data(), h, xvar = vars[[input$x]],
                     yvar = vars[[input$y]], threshold = 10, maxpoints = 1)
    req(nrow(pt) == 1)

    fmt <- function(v, x) {
      if (length(x) == 0 || is.na(x)) return("NA")
      if (is.character(x)) return(x)
      if (v %in% c("release_spin_rate", "spin_axis", "move_dir")) {
        sprintf("%.0f", x)
      } else {
        sprintf("%.1f", x)
      }
    }
    rows <- lapply(names(vars), function(lbl) {
      tags$div(paste0(lbl, ": "), tags$b(fmt(vars[[lbl]], pt[[vars[[lbl]]]])))
    })
    tags$div(
      style = sprintf(paste0(
        "position: absolute; pointer-events: none; z-index: 100; ",
        "left: %spx; top: %spx; background: rgba(255,255,255,0.95); ",
        "border: 1px solid #444; border-radius: 4px; padding: 4px 8px; ",
        "font-size: 13px; line-height: 1.35;"),
        h$coords_css$x + 15, h$coords_css$y + 15),
      tags$div("Pitcher: ", tags$b(pt$pname)),
      tags$div("Pitching Team: ", tags$b(pt$fielding_team)),
      tags$div("Ballpark: ", tags$b(pt$home_team)),
      tags$div("Pitcher Arm: ", tags$b(pt$p_throws)),
      tags$div("Date: ", tags$b(format(pt$game_date))),
      tags$div("Pitch Result: ", tags$b(pt$description)),
      rows
    )
  })
}

shinyApp(ui, server)
