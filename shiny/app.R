library(shiny)
library(ggplot2)

section_choices <- c(
  "Section 2 (Okpodu)" = "section_02",
  "Section 3 (Kelley)" = "section_03"
)
section_urls <- c(
  section_02 = "https://docs.google.com/spreadsheets/d/1D_54zKSHltcjNAEF1MNMTfGr0o_UzTM1pbXYY2hPrRQ/edit?usp=sharing",
  section_03 = "https://docs.google.com/spreadsheets/d/1dsNfpr7KrLNz_pr8hi6FWGU40kyRGfcsm7SIZg7PwK8/edit?usp=sharing"
)

original_generations <- 1:5
first_rows <- c(10L, 29L, 48L, 67L, 86L, 106L, 115L, 124L, 133L, 142L)
generations <- seq_along(first_rows)
input_first_row <- 10L
input_last_row <- max(first_rows) + 4L
extension_status_row <- 100L
table_pattern <- "^table_[0-9]+$"
treatment_colors <- c("Blue at Position 2" = "#174679",
                      "Pink at Position 2" = "#8D245A",
                      "Completely random" = "#000000")

# Fixed, balanced random assignment. The Google workbooks supply the starting colors.
treatment_roster <- list(
  section_02 = list(
    "Blue at Position 2" = c(1L, 8L, 12L, 13L, 15L, 16L),
    "Pink at Position 2" = c(2L, 5L, 6L, 7L, 10L, 17L),
    "Completely random" = c(3L, 4L, 9L, 11L, 14L, 18L)
  ),
  section_03 = list(
    "Blue at Position 2" = c(14L, 17L, 20L, 21L),
    "Pink at Position 2" = c(9L, 10L, 16L, 22L),
    "Completely random" = c(8L, 11L, 15L, 19L)
  )
)

section_assignments <- function(section) {
  roster <- treatment_roster[[section]]
  numbers <- unlist(roster, use.names = FALSE)
  data.frame(table = sprintf("table_%02d", numbers),
             treatment = rep(names(roster), lengths(roster)))
}

table_order <- function(tabs) {
  tabs <- grep(table_pattern, tabs, value = TRUE)
  if (!length(tabs)) stop("No tabs named table_01, table_02, etc. were found.")
  tabs[order(as.numeric(sub("^table_", "", tabs)), tabs)]
}

# In B10:H146, B contains extension status, D is Position 2, and H is median distance.
extract_table <- function(values, table, treatment) {
  expected <- switch(treatment, "Blue at Position 2" = "blue",
                     "Pink at Position 2" = "pink", NULL)
  position2 <- tolower(trimws(values[1:5, 3]))
  setup <- if (is.null(expected)) {
    "Random starting colors"
  } else if (all(!is.na(position2) & position2 == expected)) {
    "Matches assignment"
  } else {
    paste("Set D10:D14 to", expected)
  }
  rows <- rep(first_rows - input_first_row, each = 5L) + rep(1:5, times = length(first_rows))
  generation <- rep(generations, each = 5L)
  distance <- suppressWarnings(as.numeric(values[rows, 7]))
  distance[!is.finite(distance) | distance < 0] <- NA_real_
  status <- values[extension_status_row - input_first_row + 1L, 1]
  extension_valid <- !is.na(status) &&
    grepl("^(Scenario locked:|Extension complete\\.)", trimws(status))
  if (!extension_valid) distance[generation > max(original_generations)] <- NA_real_
  data.frame(table, treatment, setup, generation,
             legorg = rep(1:5, times = 5), distance_mm = distance)
}

sheet_call <- function(endpoint, parameters, ranges = NULL) {
  request <- googlesheets4::request_generate(endpoint, parameters)
  if (length(ranges)) {
    # batchGet takes a separate query parameter for each worksheet range.
    encoded_ranges <- paste0("ranges=", vapply(ranges, utils::URLencode, "", reserved = TRUE))
    separator <- if (grepl("?", request$url, fixed = TRUE)) "&" else "?"
    request$url <- paste0(request$url, separator, paste(encoded_ranges, collapse = "&"))
  }
  response <- googlesheets4::request_make(request, httr::timeout(10))
  httr::stop_for_status(response)
  # Keep Google JSON arrays as lists, even when every worksheet has the same fields.
  # Simplifying them turns the worksheet titles into one vector across all tabs.
  jsonlite::fromJSON(httr::content(response, as = "text", encoding = "UTF-8"),
                     simplifyVector = FALSE)
}

read_google <- function(id, assignments, tabs = NULL) {
  if (is.null(tabs)) {
    metadata <- sheet_call("sheets.spreadsheets.get",
                           list(spreadsheetId = id, fields = "sheets(properties(title))"))
    tabs <- table_order(vapply(metadata$sheets, function(s) s$properties$title, ""))
    tabs <- tabs[tabs %in% assignments$table]
    if (!length(tabs)) stop("None of the assigned table tabs were found in this workbook.")
  }
  ranges <- sprintf("'%s'!B%d:H%d", tabs, input_first_row, input_last_row)
  result <- sheet_call("sheets.spreadsheets.values.batchGet",
                       list(spreadsheetId = id, valueRenderOption = "UNFORMATTED_VALUE"),
                       ranges = ranges)
  if (length(result$valueRanges) != length(tabs)) stop("Google returned an incomplete set of tabs.")
  blocks <- Map(function(block, name) {
    values <- matrix(NA_character_, input_last_row - input_first_row + 1L, 7L)
    for (i in seq_along(block$values)) {
      entries <- vapply(block$values[[i]], function(x) {
        if (is.null(x) || !length(x)) NA_character_ else as.character(x)[1]
      }, "")
      values[i, seq_along(entries)] <- entries
    }
    extract_table(values, name, assignments$treatment[match(name, assignments$table)])
  }, result$valueRanges, tabs)
  list(data = do.call(rbind, blocks), tabs = tabs)
}

complete_data <- function(d) {
  key <- interaction(d$table, d$generation, drop = TRUE)
  d$complete <- ave(as.integer(!is.na(d$distance_mm)), key, FUN = sum) == 5L
  d
}

table_means <- function(d) {
  valid <- d[d$complete, ]
  if (!nrow(valid)) return(data.frame(table = character(), treatment = character(),
                                     generation = integer(), distance_mm = numeric()))
  aggregate(distance_mm ~ table + treatment + generation, valid, mean)
}

class_summary <- function(d) {
  groups <- unique(d$treatment)
  do.call(rbind, lapply(groups, function(group) {
    do.call(rbind, lapply(original_generations, function(g) {
      rows <- d[d$treatment == group & d$generation == g, ]
      values <- rows$distance_mm[rows$complete]
      data.frame(treatment = group, generation = g,
                 tables_completed = length(unique(rows$table[rows$complete])),
                 tables_total = length(unique(rows$table)),
                 n = length(values),
                 mean_mm = if (length(values)) mean(values) else NA_real_,
                 median_mm = if (length(values)) median(values) else NA_real_,
                 percent_zero = if (length(values)) 100 * mean(values == 0) else NA_real_)
    }))
  }))
}

# Color facet titles without changing facet order or adding a package dependency.
draw_colored_strips <- function(plot, colors) {
  color_label <- function(grob) {
    if (inherits(grob, "text") && length(grob$label) == 1L) {
      label <- as.character(grob$label)
      if (label %in% names(colors)) grob$gp$col <- unname(colors[[label]])
    }
    if (length(grob$children)) {
      for (i in seq_along(grob$children)) {
        grob$children[[i]] <- color_label(grob$children[[i]])
      }
    }
    if (length(grob$grobs)) grob$grobs <- lapply(grob$grobs, color_label)
    grob
  }
  layout <- ggplotGrob(plot)
  strips <- grep("^strip-t", layout$layout$name)
  layout$grobs[strips] <- lapply(layout$grobs[strips], color_label)
  grid::grid.newpage()
  grid::grid.draw(layout)
}

density_plot <- function(d, bandwidth = 4, cap = 60) {
  d <- d[d$generation %in% original_generations, ]
  counts <- class_summary(d)
  counts <- counts[counts$n > 0, ]
  if (nrow(counts)) {
    counts$age <- ave(counts$generation, counts$treatment, FUN = max) - counts$generation
  }
  fill_opacity <- c(.34, .23, .15, .09, .05)
  outline_opacity <- c(1, .75, .55, .38, .24)
  plotted <- d[d$complete & d$distance_mm > 0 & !is.na(d$distance_mm), ]
  x_cap <- max(cap, d$distance_mm[d$complete], na.rm = TRUE)
  curves <- lapply(seq_len(nrow(counts)), function(i) {
    r <- counts[i, ]
    x <- plotted$distance_mm[plotted$treatment == r$treatment &
                              plotted$generation == r$generation]
    if (length(x) < 5 || length(unique(x)) < 2) return(NULL)
    # Reflection keeps the smooth positive-distance density on the possible side of zero.
    p <- stats::density(c(x, -x), bw = bandwidth, from = 0, to = x_cap, n = 256)
    data.frame(mm = p$x, density = 2 * p$y, treatment = r$treatment,
               age = r$age)
  })
  curves <- do.call(rbind, curves)
  panel_data <- data.frame(treatment = names(treatment_colors), mm = 0, density = 0)
  p <- ggplot() +
    geom_blank(data = panel_data, aes(mm, density))
  if (!is.null(curves)) {
    # Paint older generations first, then draw the outlines over the fills.
    ages <- sort(unique(curves$age), decreasing = TRUE)
    for (age in ages) {
      band <- curves[curves$age == age, ]
      p <- p + geom_ribbon(data = band,
                          aes(x = mm, ymin = 0, ymax = density, fill = treatment),
                          alpha = fill_opacity[age + 1L])
    }
    for (age in ages) {
      band <- curves[curves$age == age, ]
      p <- p + geom_line(data = band, aes(mm, density, colour = treatment),
                        alpha = outline_opacity[age + 1L],
                        linewidth = if (age == 0) 1.3 else .85)
    }
  }
  p +
    facet_wrap(~treatment, nrow = 1) +
    scale_colour_manual(values = treatment_colors) +
    scale_fill_manual(values = treatment_colors) +
    coord_cartesian(xlim = c(0, cap), expand = FALSE) +
    scale_y_continuous(limits = c(0, max(.04, if (!is.null(curves)) curves$density else 0) * 1.55)) +
    labs(x = "trait value (distance)", y = "relative frequency of individuals",
         subtitle = "Darker curves show more recent generations") +
    theme_minimal(base_size = 15) +
    theme(legend.position = "none", panel.grid.minor = element_blank(),
          panel.spacing.x = grid::unit(1.4, "cm"),
          strip.text = element_text(face = "bold"))
}

ui <- fluidPage(
  tags$head(tags$style(HTML("
    body{background:#f2f6fa;color:#233b50}
    .panel-content{background:white;padding:16px 20px;border-radius:8px}
    .status{padding:10px 0;font-weight:600}
    .plot-controls{display:flex;align-items:flex-end;gap:16px;flex-wrap:wrap}
  "))),
  titlePanel("LEGOrg Evolution"),
  div(class = "plot-controls",
      selectInput("class", "Class", section_choices, width = "240px"),
      numericInput("x_max", "Maximum x-axis (mm)", value = 60,
                   min = 1, step = 1, width = "170px")),
  div(class = "status", textOutput("status")),
  div(class = "panel-content", tabsetPanel(
    tabPanel("Distributions", plotOutput("density", height = "510px")),
    tabPanel("Table trajectories", plotOutput("tables", height = "700px")),
    tabPanel("Summary", tableOutput("summary"),
             tags$h3("Starting population assignments"), tableOutput("assignments"))
  ))
)

server <- function(input, output, session) {
  cache <- new.env(parent = emptyenv())
  snapshot <- reactiveVal(NULL)
  observe({
    req(input$class %in% names(section_urls))
    invalidateLater(15000, session)
    section <- input$class
    prior <- cache[[section]]
    result <- tryCatch({
      if (!googlesheets4::gs4_has_token()) {
        stop("Sign in before launch. In R, run googlesheets4::gs4_auth() and reopen the app.")
      }
      id <- as.character(googlesheets4::as_sheets_id(section_urls[[section]]))
      tabs <- if (!is.null(prior) && is.null(prior$error)) prior$tabs
      next_data <- read_google(id, section_assignments(section), tabs)
      next_data$data <- complete_data(next_data$data)
      c(next_data, list(time = Sys.time(), error = NULL))
    }, error = function(e) {
      if (is.null(prior)) return(list(error = conditionMessage(e)))
      prior$error <- conditionMessage(e)
      prior
    })
    if (!is.null(result$data)) cache[[section]] <- result
    snapshot(result)
  })
  output$status <- renderText({
    x <- snapshot()
    if (is.null(x)) return("Loading…")
    if (is.null(x$data)) return(x$error)
    section_label <- names(section_choices)[match(input$class, section_choices)]
    status <- paste(section_label, "•", length(x$tabs), "tables • Last updated",
                    format(x$time, "%H:%M:%S"))
    if (!is.null(x$error)) paste(status, "• Refresh failed. Showing the last successful data.") else status
  })
  data <- reactive({
    x <- snapshot()
    validate(need(!is.null(x$data), "Waiting for a class dataset."))
    x$data
  })
  output$density <- renderPlot({
    validate(need(length(input$x_max) == 1L && is.finite(input$x_max) &&
                  input$x_max >= 1, "Enter an x-axis maximum of at least 1 mm."))
    p <- density_plot(data(), cap = input$x_max)
    draw_colored_strips(p, treatment_colors)
  }, res = 105)
  output$tables <- renderPlot({
    d <- data()
    d$table <- factor(d$table, levels = table_order(unique(d$table)))
    means <- table_means(d)
    max_generation <- if (nrow(means)) max(means$generation) else max(original_generations)
    table_info <- unique(d[, c("table", "treatment")])
    table_ids <- as.character(table_info$table)
    table_labels <- paste0("Table ", sub("^table_", "", table_ids), "\n",
                           table_info$treatment)
    labels_by_table <- setNames(table_labels, table_ids)
    colors_by_label <- setNames(treatment_colors[table_info$treatment], table_labels)
    p <- ggplot(d[d$complete, ], aes(generation, distance_mm)) +
      geom_blank(data = unique(d[, c("table", "treatment")]),
                 aes(x = 1, y = 0), inherit.aes = FALSE) +
      geom_point(alpha = .27, size = 1.1, position = position_jitter(width = .10, height = 0, seed = 1)) +
      geom_line(data = means, aes(colour = treatment), linewidth = .8) +
      geom_point(data = means, aes(colour = treatment), size = 2) +
      facet_wrap(~table, ncol = 5, drop = FALSE,
                 labeller = labeller(table = as_labeller(labels_by_table))) +
      scale_x_continuous(breaks = seq_len(max_generation),
                         limits = c(.8, max_generation + .2)) +
      scale_colour_manual(values = treatment_colors) +
      labs(x = "Generation", y = "trait value (distance)") +
      theme_minimal(base_size = 12) +
      theme(legend.position = "none", panel.grid.minor = element_blank(),
            strip.text = element_text(face = "bold"))
    if (max_generation > max(original_generations)) {
      p <- p + geom_vline(xintercept = 5.5, colour = "#C62828",
                          linetype = "dotted", linewidth = .7)
    }
    draw_colored_strips(p, colors_by_label)
  }, res = 105)
  output$summary <- renderTable(class_summary(data()), digits = 1, na = "—")
  output$assignments <- renderTable({
    req(input$class %in% names(treatment_roster))
    roster <- section_assignments(input$class)
    roster <- roster[order(roster$table), ]
    x <- snapshot()
    observed <- if (!is.null(x$data)) unique(x$data[, c("table", "setup")])
    roster$setup <- if (is.null(observed)) "Waiting for workbook" else
      observed$setup[match(roster$table, observed$table)]
    roster$setup[is.na(roster$setup)] <- "Tab not found"
    roster
  })
}

shinyApp(ui, server)
