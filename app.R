# Phenology Calendar -- a simple Shiny app for students
#
# Students pick a classroom, a site, and a species (or one plant), then see
# when each phenophase was observed (colored) or looked for but not seen
# (gray), modeled on the calendar view in the USA-NPN Visualization Tool.

library(shiny)
library(bslib)
library(dplyr)
library(ggplot2)
library(ggiraph)

# ---- Settings ---------------------------------------------------------------

DATA_FILE    <- "data/lpp3-si.csv"
CURRENT_YEAR <- 2025   # calendar year Jan-Dec; school year runs Jul (year-1) - Jun (year)

# Colors by phenophase group (validated for color-vision deficiency between
# neighboring groups; every row is also labeled, so color is never the only cue)
GROUP_COLORS <- c(
  "Leaves"            = "#1E8C6E",
  "Leaf color & drop" = "#D9731A",
  "Flowers"           = "#C8418E",
  "Fruits"            = "#5B4DB7"
)
NO_COLOR <- "#CDD1D6"   # looked, but phenophase not seen

# ---- Data -------------------------------------------------------------------

raw <- read.csv(DATA_FILE, stringsAsFactors = FALSE)
raw$observation_date <- as.Date(raw$observation_date)

# One record per plant x phenophase x day. When several people observed the
# same plant on the same day, count it as "yes" if anyone saw the phenophase.
plant_days <- raw |>
  group_by(state, lpp, site_id, site_name, species_id, common_name, individual_id,
           plant_nickname,
           phenophase_id, phenophase_description, pheno_class_id,
           date = observation_date) |>
  summarise(status = max(phenophase_status), .groups = "drop") |>
  mutate(group = case_when(
    pheno_class_id <= 3 ~ "Leaves",
    pheno_class_id <= 5 ~ "Leaf color & drop",
    pheno_class_id <= 7 ~ "Flowers",
    TRUE                ~ "Fruits"
  ))

# Plant labels: the nickname, or the ID if a plant has none. If two plants at a
# site share a nickname, add the ID so students can tell them apart.
plant_days <- plant_days |>
  mutate(plant_label = ifelse(is.na(plant_nickname) | trimws(plant_nickname) == "",
                              paste("Plant", individual_id), trimws(plant_nickname))) |>
  group_by(site_id, plant_label) |>
  mutate(plant_label = if (n_distinct(individual_id) > 1)
                         paste0(plant_label, " (#", individual_id, ")") else plant_label) |>
  ungroup()

# States as full names (falls back to the code for places like DC or PR)
state_codes <- sort(unique(plant_days$state))
state_names <- ifelse(state_codes %in% state.abb,
                      state.name[match(state_codes, state.abb)], state_codes)
state_choices <- setNames(state_codes, state_names)[order(state_names)]

# ---- Helpers ----------------------------------------------------------------

# Sort key for "natural" order, ignoring case: numbers inside names sort by
# value, so "saguaro-2" comes before "saguaro-10".
natural_key <- function(x) {
  x <- gsub("[^a-z0-9.]+", " ", tolower(x))   # treat dashes, spaces, etc. alike
  m <- gregexpr("[0-9]+", x)
  regmatches(x, m) <- lapply(regmatches(x, m), function(d) formatC(d, width = 12, flag = "0"))
  x
}
natural_sort <- function(x) x[order(natural_key(x), method = "radix")]

# Date window for the chosen year type. offset = -1 gives the year before.
year_window <- function(type, offset = 0) {
  y <- CURRENT_YEAR + offset
  if (type == "calendar") {
    list(start = as.Date(sprintf("%d-01-01", y)),
         end   = as.Date(sprintf("%d-12-31", y)),
         label = as.character(y))
  } else {
    list(start = as.Date(sprintf("%d-07-01", y - 1)),
         end   = as.Date(sprintf("%d-06-30", y)),
         label = sprintf("%d–%s", y - 1, substr(y, 3, 4)))
  }
}

# Shift dates by whole years (Feb 29 -> Feb 28), so a past year lines up
# with the current calendar.
shift_years <- function(d, n) {
  lt <- as.POSIXlt(d)
  leap_day <- lt$mon == 1 & lt$mday == 29
  lt$mday[leap_day] <- 28
  lt$year <- lt$year + n
  as.Date(lt)
}

# Combine plants into one record per phenophase x day (x any extra groups).
summarise_days <- function(df, ...) {
  df |>
    group_by(phenophase_description, pheno_class_id, group, date, ...) |>
    summarise(n_yes = sum(status), n_plants = n(), .groups = "drop") |>
    mutate(seen = n_yes > 0)
}

# Order phenophases by phenophase class (first in season at the top).
pheno_levels <- function(df) {
  df |>
    distinct(phenophase_description, pheno_class_id) |>
    group_by(phenophase_description) |>
    summarise(cls = min(pheno_class_id)) |>
    arrange(cls, phenophase_description) |>
    pull(phenophase_description)
}

tooltip_text <- function(df, one_plant) {
  when <- sub("  ", " ", format(df$date, "%b %e, %Y"), fixed = TRUE)   # "Jan 1", not "Jan  1"
  ans  <- ifelse(df$seen, "Yes", "No")
  ifelse(one_plant,
         sprintf("%s\n%s: %s", df$phenophase_description, when, ans),
         sprintf("%s\n%s: %s (%d of %d plant%s)", df$phenophase_description, when,
                 ans, df$n_yes, df$n_plants, ifelse(df$n_plants == 1, "", "s")))
}

fill_color <- function(df) ifelse(df$seen, GROUP_COLORS[df$group], NO_COLOR)

month_axis <- function(win) {
  starts <- seq(win$start, win$end, by = "month")
  list(starts = starts, mids = starts + 14)
}

base_theme <- theme_minimal(base_size = 12) +
  theme(panel.grid = element_blank(),
        axis.title = element_blank(),
        axis.text.y = element_text(color = "#333333", hjust = 1),
        axis.text.x = element_text(color = "#555555"),
        plot.margin = margin(4, 8, 4, 4))

# Calendar: one row per phenophase, observations along the year.
calendar_plot <- function(days, win, one_plant) {
  lv <- pheno_levels(days)
  days <- days |>
    mutate(pheno = factor(phenophase_description, levels = rev(lv)),
           fill = fill_color(days),
           tip = tooltip_text(days, one_plant)) |>
    arrange(seen)                      # draw "yes" on top of "no"
  m <- month_axis(win)
  ggplot(days, aes(x = date, y = pheno)) +
    geom_vline(xintercept = m$starts, color = "#ECEEF0", linewidth = 0.4) +
    geom_tile_interactive(aes(fill = fill, tooltip = tip, data_id = paste(pheno, date)),
                          width = 2, height = 0.75) +
    scale_fill_identity() +
    scale_x_date(limits = c(win$start - 1, win$end + 1), breaks = m$mids,
                 labels = format(m$mids, "%b"), expand = c(0, 0)) +
    scale_y_discrete(expand = expansion(add = 0.5)) +
    base_theme
}

# Wheel: one ring per phenophase, the year running clockwise from the top.
wheel_plot <- function(days, win, one_plant) {
  lv   <- pheno_levels(days)
  n    <- length(lv)
  hole <- 2.5                                   # empty center
  gap  <- 24                                    # days of empty wedge at top for ring numbers
  len  <- as.numeric(win$end - win$start) + 1
  days <- days |>
    mutate(ring = match(phenophase_description, lv) + hole,
           pos  = as.numeric(date - win$start) + 0.5,
           fill = fill_color(days),
           tip  = tooltip_text(days, one_plant)) |>
    arrange(seen)
  m <- month_axis(win)
  spokes <- data.frame(x = as.numeric(m$starts - win$start))
  months <- data.frame(x = as.numeric(m$mids - win$start), lab = format(m$mids, "%b"))
  rings  <- data.frame(y = seq_len(n) + hole, lab = seq_len(n))

  ggplot(days) +
    annotate("rect", xmin = 0, xmax = len, ymin = hole + 0.5, ymax = n + hole + 0.5,
             fill = "#F7F8F9") +
    geom_segment(data = spokes, aes(x = x, xend = x, y = hole + 0.5, yend = n + hole + 0.5),
                 color = "#DADDE1", linewidth = 0.4) +
    geom_tile_interactive(aes(x = pos, y = ring, fill = fill, tooltip = tip,
                              data_id = paste(ring, date)),
                          width = 2, height = 0.8) +
    geom_text(data = months, aes(x = x, y = n + hole + 1.3, label = lab),
              size = 4.2, color = "#444444") +
    geom_text(data = rings, aes(x = -gap / 2, y = y, label = lab),
              size = 3, color = "#555555") +
    annotate("text", x = -gap / 2, y = 0, label = win$label, size = 5.5,
             fontface = "bold", color = "#333333") +
    scale_fill_identity() +
    scale_x_continuous(limits = c(-gap / 2, len + gap / 2), expand = c(0, 0)) +
    scale_y_continuous(limits = c(0, n + hole + 1.8), expand = c(0, 0)) +
    coord_radial(theta = "x", start = 0, expand = FALSE) +
    theme_void() +
    theme(plot.margin = margin(0, 0, 0, 0))
}

# Compare: small rows grouped under each phenophase.
compare_plot <- function(days, win, single_rows, row_levels) {
  lv <- pheno_levels(days)
  days <- days |>
    mutate(pheno = factor(phenophase_description, levels = lv),
           row  = factor(row, levels = rev(row_levels)),
           fill = fill_color(days),
           # hover text names the row without its plant total, e.g. "Other plants"
           tip  = paste0(sub(" \\([0-9]+\\)$", "", row), "\n",
                         tooltip_text(days, days$row %in% single_rows))) |>
    arrange(seen)
  m <- month_axis(win)
  ggplot(days, aes(x = date, y = row)) +
    geom_vline(xintercept = m$starts, color = "#ECEEF0", linewidth = 0.4) +
    geom_tile_interactive(aes(fill = fill, tooltip = tip, data_id = paste(pheno, row, date)),
                          width = 2, height = 0.7) +
    scale_fill_identity() +
    scale_x_date(limits = c(win$start - 1, win$end + 1), breaks = m$mids,
                 labels = format(m$mids, "%b"), expand = c(0, 0)) +
    scale_y_discrete(drop = FALSE) +
    facet_grid(pheno ~ ., switch = "y") +
    base_theme +
    theme(strip.placement = "outside",
          # same size as the calendar's row labels (base 12 x 0.8)
          strip.text.y.left = element_text(angle = 0, hjust = 1, face = "bold",
                                           size = 9.6, color = "#333333"),
          axis.text.y = element_text(size = 8.6, color = "#555555", hjust = 1),
          panel.border = element_rect(fill = NA, color = "#E3E5E8"),
          panel.spacing.y = unit(6, "pt"))
}

show_girafe <- function(p, height_in, width_in = 10) {
  girafe(ggobj = p, width_svg = width_in, height_svg = height_in,
         options = list(
           opts_sizing(rescale = TRUE),
           opts_hover(css = "stroke:#222;stroke-width:1.5px;"),
           opts_tooltip(css = paste("background:#fff;color:#222;padding:6px 9px;",
                                    "border:1px solid #ccc;border-radius:6px;",
                                    "font-size:14px;white-space:pre-line;")),
           opts_toolbar(saveaspng = TRUE, pngname = "phenology-calendar")))
}

legend_html <- function(groups_present) {
  if (length(groups_present) == 0) return(NULL)
  chip <- function(col, lab) {
    tags$span(class = "me-3 text-nowrap",
              tags$span(style = sprintf(paste0("display:inline-block;width:14px;height:14px;",
                                               "border-radius:3px;background:%s;",
                                               "vertical-align:-2px;margin-right:5px"), col)),
              lab)
  }
  g <- intersect(names(GROUP_COLORS), groups_present)
  div(class = "mb-2 small",
      tagList(lapply(g, function(x) chip(GROUP_COLORS[[x]], paste(x, "seen"))),
              chip(NO_COLOR, "Looked, but not seen")))
}

# ---- UI ---------------------------------------------------------------------

ui <- page_sidebar(
  title = "Phenology Calendar",
  theme = bs_theme(version = 5, base_font = font_collection("system-ui", "sans-serif"),
                   primary = "#1E8C6E"),
  sidebar = sidebar(
    width = 300,
    selectizeInput("state", "1. Choose your state",
                   choices = c("", state_choices), selected = "",
                   options = list(placeholder = "Start typing a state\u2026")),
    selectizeInput("classroom", "2. Choose your classroom", choices = NULL,
                   options = list(placeholder = "Start typing a classroom\u2026")),
    selectInput("site", "3. Choose your site", choices = NULL),
    radioButtons("what", "4. What do you want to look at?",
                 choices = c("Species (all plants)" = "species",
                             "One plant" = "plant")),
    selectInput("species", "Plant species", choices = NULL),
    conditionalPanel("input.what == 'plant'",
                     selectInput("plant", "Which plant?", choices = NULL)),
    radioButtons("yeartype", "5. Show the year as",
                 choices = setNames(c("calendar", "school"),
                                    c(sprintf("Calendar year (Jan–Dec %d)", CURRENT_YEAR),
                                      sprintf("School year (Jul %d–Jun %d)",
                                              CURRENT_YEAR - 1, CURRENT_YEAR)))),
    actionButton("reset", "Reset", icon = icon("rotate-left"),
                 class = "btn-outline-secondary mt-2")
  ),
  tags$head(tags$style(HTML(
    "#wheel svg.ggiraph-svg { max-height: calc(100vh - 260px); min-height: 280px; }"))),
  uiOutput("heading"),
  navset_card_tab(
    nav_panel("Calendar",
              uiOutput("legend_cal"),
              uiOutput("calendar_ui")),
    nav_panel("Wheel",
              uiOutput("legend_wheel"),
              layout_columns(col_widths = c(8, 4), class = "align-items-center",
                             uiOutput("wheel_ui"),
                             uiOutput("ring_key"))),
    nav_panel("Compare",
              radioButtons("compare", NULL, inline = TRUE,
                           choices = c("With last year" = "year",
                                       "With other plants" = "plants")),
              selectInput("compare_pheno", "Phenophase", choices = NULL),
              uiOutput("legend_cmp"),
              uiOutput("compare_ui"))
  )
)

# ---- Server -----------------------------------------------------------------

server <- function(input, output, session) {

  # Cascading menus ----------------------------------------------------------
  # Reset: blank state clears classroom, site, species and plant in turn
  observeEvent(input$reset, {
    updateSelectizeInput(session, "state", selected = "")
    updateRadioButtons(session, "what", selected = "species")
    updateRadioButtons(session, "yeartype", selected = "calendar")
    updateRadioButtons(session, "compare", selected = "year")
    updateSelectInput(session, "compare_pheno", selected = "All")
  })

  # Each menu lists only what fits the choices above it; a blank choice
  # empties the menus below. (Shiny ignores an update with no choices, so an
  # empty menu gets a single blank choice instead.)
  set_choices <- function(id, choices) {
    if (length(choices) == 0) choices <- c("")
    updateSelectInput(session, id, choices = choices)
  }
  observeEvent(input$state, ignoreNULL = FALSE, {
    cl <- natural_sort(unique(plant_days$lpp[plant_days$state %in% input$state]))
    updateSelectizeInput(session, "classroom", choices = c("", cl), selected = "")
  })

  observeEvent(input$classroom, ignoreNULL = FALSE, {
    s <- plant_days |>
      filter(state %in% input$state, lpp %in% input$classroom) |>
      distinct(site_id, site_name) |> arrange(natural_key(site_name))
    set_choices("site", setNames(s$site_id, s$site_name))
  })

  # A cleared menu can still hold its old value, so every menu below filters
  # on all the choices above it.
  at_site <- reactive(plant_days |> filter(state %in% input$state, lpp %in% input$classroom,
                                           site_id %in% input$site))

  observeEvent(at_site(), ignoreNULL = FALSE, {
    sp <- at_site() |> distinct(common_name) |>
      arrange(natural_key(common_name)) |> pull()
    set_choices("species", sp)
  })

  observeEvent(list(at_site(), input$species), {
    p <- at_site() |> filter(common_name %in% input$species) |>
      distinct(individual_id, plant_label) |> arrange(natural_key(plant_label))
    set_choices("plant", setNames(p$individual_id, p$plant_label))
  })

  one_plant <- reactive(input$what == "plant")

  # All years of plant-day records for the current selection
  selected <- reactive({
    req(input$state, input$classroom, input$site, input$species)
    df <- plant_days |> filter(state == input$state, lpp == input$classroom,
                               site_id == input$site, common_name == input$species)
    if (one_plant()) {
      req(input$plant)
      df <- df |> filter(individual_id == input$plant)
    }
    req(nrow(df) > 0)
    df
  })

  win <- reactive(year_window(input$yeartype))

  this_year <- reactive({
    w <- win()
    selected() |> filter(date >= w$start, date <= w$end) |> summarise_days()
  })

  output$heading <- renderUI({
    if (!isTruthy(input$state) || !isTruthy(input$classroom)) {
      return(div(class = "alert alert-info",
                 "Start by choosing your state and classroom on the left. ",
                 "You can type to search."))
    }
    req(input$species)
    site <- plant_days$site_name[match(input$site, plant_days$site_id)]
    n <- n_distinct(selected()$individual_id)
    who <- if (one_plant()) selected()$plant_label[1]
           else if (n == 1) "1 plant" else sprintf("all %d plants", n)
    div(class = "mb-2",
        h4(class = "mb-0", sprintf("%s — %s", tools::toTitleCase(input$species), who)),
        div(class = "text-muted", sprintf("%s · %s", site, input$classroom)))
  })

  no_data <- function() {
    div(class = "alert alert-secondary mt-2",
        "No observations for this choice in the selected year. Try another plant or year.")
  }

  # Calendar tab -------------------------------------------------------------
  output$legend_cal <- renderUI(legend_html(unique(this_year()$group)))

  output$calendar_ui <- renderUI({
    if (nrow(this_year()) == 0) return(no_data())
    girafeOutput("calendar")
  })
  output$calendar <- renderGirafe({
    d <- this_year(); req(nrow(d) > 0)
    nrows <- length(unique(d$phenophase_description))
    show_girafe(calendar_plot(d, win(), one_plant()), 0.45 + 0.3 * nrows)
  })

  # Wheel tab ----------------------------------------------------------------
  output$legend_wheel <- renderUI(legend_html(unique(this_year()$group)))

  output$wheel_ui <- renderUI({
    if (nrow(this_year()) == 0) return(no_data())
    girafeOutput("wheel")
  })
  output$wheel <- renderGirafe({
    d <- this_year(); req(nrow(d) > 0)
    show_girafe(wheel_plot(d, win(), one_plant()), 7, width_in = 7)
  })

  output$ring_key <- renderUI({
    d <- this_year(); req(nrow(d) > 0)
    lv <- pheno_levels(d)
    grp <- d$group[match(lv, d$phenophase_description)]
    div(tags$p(class = "fw-semibold mb-1", "Rings, from the center out"),
        tags$ol(lapply(seq_along(lv), function(i)
          tags$li(tags$span(style = sprintf("color:%s", GROUP_COLORS[[grp[i]]]), "■ "),
                  lv[i]))),
        tags$p(class = "small text-muted",
               "The year goes clockwise, starting at the top. ",
               "Hover over a mark to see the date."))
  })

  # Compare tab --------------------------------------------------------------
  observeEvent(this_year(), {
    lv <- pheno_levels(selected())
    sel <- if (isolate(input$compare_pheno) %in% lv) isolate(input$compare_pheno) else "All"
    updateSelectInput(session, "compare_pheno",
                      choices = c("All phenophases" = "All", lv), selected = sel)
  })

  compare_data <- reactive({
    w <- win()
    if (input$compare == "year") {
      prev <- year_window(input$yeartype, -1)
      now_lab  <- paste("This year:", w$label)
      prev_lab <- paste("Last year:", prev$label)
      cur <- selected() |> filter(date >= w$start, date <= w$end) |>
        mutate(row = now_lab)
      old <- selected() |> filter(date >= prev$start, date <= prev$end) |>
        mutate(date = shift_years(date, 1), row = prev_lab)
      rows <- c(now_lab, prev_lab)
      df <- bind_rows(cur, old)
    } else {
      # This plant (or this site's plants) vs. every other plant of the same
      # species monitored by the same classroom, at any of its sites.
      others_all <- plant_days |>
        filter(state == input$state, lpp == input$classroom,
               common_name == input$species,
               !individual_id %in% selected()$individual_id)
      others <- others_all |> filter(date >= w$start, date <= w$end)
      n_other  <- n_distinct(others_all$individual_id)
      mine_lab <- if (one_plant()) "\u2605 This plant" else "\u2605 This site"
      other_lab <- sprintf("Other plants (%d)", n_other)
      mine <- selected() |> filter(date >= w$start, date <= w$end) |> mutate(row = mine_lab)
      rows <- c(mine_lab, other_lab)
      df <- bind_rows(mine, mutate(others, row = other_lab))
    }
    single_rows <- if (!one_plant()) character(0)
                   else if (input$compare == "year") rows else rows[1]
    if (isTRUE(input$compare_pheno %in% df$phenophase_description)) {
      df <- df |> filter(phenophase_description == input$compare_pheno)
    }
    # Keep rows with no observations visible, and say so on the label
    empty <- setdiff(rows, df$row)
    relabel <- setNames(ifelse(rows %in% empty, paste(rows, "(no observations)"), rows), rows)
    df$row <- relabel[df$row]
    list(days = summarise_days(df, row), rows = unname(relabel),
         single_rows = unname(relabel[single_rows]),
         other_plants = if (input$compare == "plants")
           distinct(others_all, site_name, plant_label) |>
             arrange(natural_key(site_name), natural_key(plant_label)))
  })

  output$legend_cmp <- renderUI(legend_html(unique(compare_data()$days$group)))

  output$compare_ui <- renderUI({
    cd <- compare_data()
    if (input$compare == "plants" && nrow(cd$other_plants) == 0) {
      return(div(class = "alert alert-secondary mt-2",
                 sprintf("Your classroom doesn't monitor any other %s plants to compare with.",
                         input$species)))
    }
    if (nrow(cd$days) == 0) return(no_data())
    note <- NULL
    if (input$compare == "plants") {
      op <- cd$other_plants
      by_site <- vapply(split(op$plant_label, factor(op$site_name, unique(op$site_name))),
                        paste, character(1), collapse = ", ")
      note <- div(class = "small text-muted mt-1",
                  "Other plants: ",
                  paste(sprintf("%s (%s)", by_site, names(by_site)), collapse = "; "))
    }
    tagList(girafeOutput("compare_fig"), note)
  })
  output$compare_fig <- renderGirafe({
    cd <- compare_data(); req(nrow(cd$days) > 0)
    nrows <- length(cd$rows) * length(unique(cd$days$phenophase_description))
    nph   <- length(unique(cd$days$phenophase_description))
    show_girafe(compare_plot(cd$days, win(), cd$single_rows, cd$rows),
                0.45 + 0.27 * nrows + 0.1 * nph)
  })
}

shinyApp(ui, server)
