# =============================================================================
# Triad Health Project - Fiscal Year Dashboard
#
# Upload any mix of THP's Excel workbooks (Data Aggregation, Agency Goal 1,
# Dashboard) and the app builds a two-page, print-ready dashboard.
# Sections whose workbook was not uploaded are left blank.
#
# Run:      shiny::runApp("thp_dashboard")
# Packages: install.packages(c("shiny", "tidyverse", "readxl", "scales"))
# =============================================================================

library(shiny)
library(tidyverse)
library(readxl)
library(scales)

# Allow workbook uploads up to 50 MB (Shiny's default limit is 5 MB)
options(shiny.maxRequestSize = 50 * 1024^2)

# ---- Palette (THP red + burgundy, with two supporting colours) --------------
red      <- "#C4343B"
burgundy <- "#6B1453"
gold     <- "#D99A2B"
slate    <- "#6F7C85"
zone_colors <- c("Greensboro" = red, "High Point" = burgundy)

# Fiscal year a date belongs to (Jul 2025 - Jun 2026 -> 2025)
fy_of    <- function(date) year(date) - (month(date) < 7)
fy_label <- function(start) paste0("FY ", start, "\u2013", str_sub(start + 1, 3, 4))

# =============================================================================
# 1. READ THE WORKBOOKS
#    Every reader returns a long table with one row per metric per month.
# =============================================================================

# ---- Data Aggregation: one sheet -> sheet, metric, month, value -------------
# Each sheet has metric names in column A and one column per month. The header
# row is found by looking for the row of dates, so extra title rows are fine.
read_agg_sheet <- function(path, sheet) {
  raw <- read_excel(path, sheet, col_names = FALSE, col_types = "text",
                    .name_repair = "unique_quiet")
  if (ncol(raw) < 2) return(NULL)
  
  # Excel stores dates as day counts; 40000-60000 covers years 2009-2064
  is_date <- function(x) {
    n <- suppressWarnings(as.numeric(x))
    !is.na(n) & n > 40000 & n < 60000
  }
  header <- which(apply(raw, 1, \(row) sum(is_date(row)) >= 6))[1]
  if (is.na(header)) return(NULL)
  
  date_cols <- which(is_date(unlist(raw[header, ])))
  months    <- as.Date(as.numeric(unlist(raw[header, date_cols])), origin = "1899-12-30")
  
  data <- raw[-seq_len(header), c(1, date_cols)]
  names(data) <- c("metric", as.character(months))
  
  data |>
    filter(!is.na(metric)) |>
    pivot_longer(-metric, names_to = "month", values_to = "value") |>
    mutate(sheet  = sheet,
           metric = str_squish(metric),
           month  = as.Date(month),
           value  = suppressWarnings(parse_number(value))) |>
    filter(!is.na(value))
}

read_agg <- function(path) {
  excel_sheets(path) |>
    map(\(s) read_agg_sheet(path, s)) |>
    bind_rows() |>
    mutate(
      # The two zone sheets share metric names once the prefixes are removed
      zone = case_when(sheet == "GSO data only" ~ "Greensboro",
                       sheet == "HP data only"  ~ "High Point"),
      metric = if_else(is.na(zone), metric,
                       metric |> str_remove("^(Gboro|HP) ") |>
                         str_remove(" \\(HG included\\)"))
    )
}

# ---- Agency Goal 1: sheets named "FY 25-26" -> program, population, month ---
programs <- c("Testing", "Health Education", "Case Management", "Higher Ground",
              "Psychosocial Support", "Treatment & Wellness")

read_goal_sheet <- function(path, sheet) {
  # Months come from the sheet name (the date headers inside are not reliable)
  start  <- as.Date(paste0("20", str_sub(sheet, 4, 5), "-07-01"))
  months <- seq(start, by = "month", length.out = 12)
  
  raw <- read_excel(path, sheet, range = cell_cols("A:M"), col_names = FALSE,
                    col_types = "text", .name_repair = "unique_quiet")
  names(raw) <- c("label", as.character(months))
  
  raw |>
    filter(!is.na(label), !str_detect(label, "^Agency Goal")) |>
    mutate(program = if_else(label %in% programs, label, NA_character_)) |>
    fill(program) |>
    # drop program header rows and rows flagged "-not collected" etc.
    filter(!label %in% programs, !str_detect(label, "-")) |>
    mutate(population = str_squish(str_remove(label, " Population"))) |>
    pivot_longer(all_of(as.character(months)), names_to = "month", values_to = "value") |>
    mutate(month = as.Date(month), value = suppressWarnings(parse_number(value))) |>
    filter(!is.na(value)) |>
    select(program, population, month, value)
}

read_goal <- function(path) {
  excel_sheets(path) |>
    str_subset("^FY \\d\\d-\\d\\d$") |>
    map(\(s) read_goal_sheet(path, s)) |>
    bind_rows()
}

# ---- Dashboard: monthly "<Month> All Data" sheets -> tests and positives ----
# Test results are typed as "tests/positives" (e.g. "107/0"). Greensboro's
# values sit in column A (labels in C) and High Point's in column N (labels in P).
read_dash_sheet <- function(path, sheet, fy_start) {
  m     <- match(str_sub(sheet, 1, 3), month.abb)
  month <- as.Date(sprintf("%d-%02d-01", fy_start + (m < 7), m))
  
  raw <- read_excel(path, sheet, range = cell_cols("A:P"), col_names = FALSE,
                    col_types = "text", .name_repair = "unique_quiet")
  
  bind_rows(tibble(zone = "Greensboro", value = raw[[1]],  label = raw[[3]]),
            tibble(zone = "High Point", value = raw[[14]], label = raw[[16]])) |>
    filter(str_detect(value, "^\\d+\\s*/\\s*\\d+$")) |>
    mutate(infection = str_extract(str_to_lower(label), "hiv|syphilis|gonorrhea|chlamydia"),
           infection = recode(infection, hiv = "HIV", syphilis = "Syphilis",
                              gonorrhea = "Gonorrhea", chlamydia = "Chlamydia")) |>
    filter(!is.na(infection)) |>
    separate(value, c("tests", "positives"), sep = "/", convert = TRUE) |>
    mutate(month = month) |>
    select(zone, infection, month, tests, positives)
}

read_dash <- function(path, file_name) {
  # The sheets only say "July", "Aug", ... so the year comes from the file name
  fy_start <- as.numeric(str_extract(file_name, "20\\d\\d"))
  if (is.na(fy_start)) fy_start <- fy_of(Sys.Date())
  
  excel_sheets(path) |>
    str_subset("^[A-Za-z]+ All Data$") |>
    map(\(s) read_dash_sheet(path, s, fy_start)) |>
    bind_rows()
}

# ---- Sort each uploaded file into the right reader --------------------------
empty <- list(
  agg  = tibble(sheet = character(), zone = character(), metric = character(),
                month = as.Date(character()), value = numeric()),
  goal = tibble(program = character(), population = character(),
                month = as.Date(character()), value = numeric()),
  dash = tibble(zone = character(), infection = character(),
                month = as.Date(character()), tests = numeric(), positives = numeric())
)

load_files <- function(files) {
  out <- c(empty, list(found = character(), skipped = character()))
  if (is.null(files)) return(out)
  
  for (i in seq_len(nrow(files))) {
    path <- files$datapath[i]
    name <- files$name[i]
    kind <- tryCatch({
      sheets <- excel_sheets(path)
      if (any(str_detect(sheets, "^FY \\d\\d-\\d\\d$"))) {
        out$goal <- bind_rows(out$goal, read_goal(path)); "Agency Goal 1"
      } else if (any(str_detect(sheets, "^[A-Za-z]+ All Data$"))) {
        out$dash <- bind_rows(out$dash, read_dash(path, name)); "Dashboard"
      } else if (any(sheets %in% c("SHW", "HG", "GSO data only", "HP data only"))) {
        out$agg <- bind_rows(out$agg, read_agg(path)); "Data Aggregation"
      } else NA
    }, error = \(e) NA)
    
    if (is.na(kind)) out$skipped <- c(out$skipped, name)
    else             out$found   <- c(out$found, kind)
  }
  out
}


# ---- Keep only the months the user ticked -------------------------------------
# `months` can be any set: part of a year, one fiscal year, or several years,
# with gaps. Charts run from the first ticked month to the last.
select_months <- function(loaded, months) {
  keep  <- \(df) filter(df, month %in% months)
  empty <- length(months) == 0
  if (empty) {                                 # nothing ticked: blank report
    months <- as.Date(paste0(fy_of(Sys.Date()) + 0:1, c("-07-01", "-06-01")))
    keep   <- \(df) filter(df, FALSE)
  }
  span <- seq(min(months), max(months), by = "month")
  list(agg = keep(loaded$agg), goal = keep(loaded$goal), dash = keep(loaded$dash),
       from = min(months), to = max(months), empty = empty,
       left_out = if (empty) 0 else sum(!span %in% months))
}


# =============================================================================
# 2. CHARTS
#    Each function takes the filtered data `d` and returns a ggplot,
#    or NULL when its data was not uploaded (the panel is then left blank).
# =============================================================================

theme_thp <- theme_minimal(base_size = 8) +
  theme(plot.title          = element_text(face = "bold", size = 9, colour = burgundy),
        plot.subtitle       = element_text(size = 7, colour = "grey35"),
        plot.title.position = "plot",
        panel.grid.minor    = element_blank(),
        panel.grid.major.x  = element_blank(),
        strip.text          = element_text(face = "bold", hjust = 0, size = 7.5),
        legend.position     = "top",
        legend.justification = "left",
        legend.title        = element_blank(),
        legend.key.size     = unit(7, "pt"),
        legend.margin       = margin(0, 0, 0, 0),
        legend.box.spacing  = unit(2, "pt"),
        plot.margin         = margin(4, 14, 2, 4))
# Line legends up with the left edge of the whole chart instead of the plotting
# area, so they are not cut off on the right (needs ggplot2 3.5 or newer)
if (packageVersion("ggplot2") >= "3.5.0") {
  theme_thp <- theme_thp + theme(legend.location = "plot")
}
# Long titles and subtitles wrap onto a second line instead of running off the chart
wrap <- function(x, width = 50) str_wrap(x, width)
# Legends with three or four entries go on two rows so every entry fits
two_rows <- function(aes = "colour") {
  do.call(guides, set_names(list(guide_legend(nrow = 2, byrow = TRUE)), aes))
}

# Same month axis on every chart: the full span chosen in the sidebar.
# Long spans show fewer labels; the year is printed whenever it changes.
x_months <- function(d, thin = 2) {   # thin = 2: label every other month
  n_months <- length(seq(d$from, d$to, by = "month"))
  step     <- ceiling(n_months / 12) * thin
  label    <- function(x) {
    new_year <- is.na(lag(year(x))) | year(x) != lag(year(x))
    if_else(new_year, format(x, "%b\n%Y"), format(x, "%b"))
  }
  scale_x_date(breaks = seq(d$from, d$to, by = paste(step, "months")), labels = label,
               limits = c(d$from - 16, d$to + 16), name = NULL)
}
y_count <- function(...) {
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.18)),
                     name = NULL, ...)
}

# Rows of one aggregation sheet / of the two zone sheets matching a pattern
sheet_rows <- function(d, sheet_name, pattern) {
  filter(d$agg, sheet == sheet_name, str_detect(metric, pattern))
}
zone_rows <- function(d, pattern) {
  filter(d$agg, !is.na(zone), str_detect(metric, pattern))
}
total <- function(x) comma(sum(x))

# ---- Outreach ---------------------------------------------------------------
p_events <- function(d) {
  df <- sheet_rows(d, "SHW", "^Community Event|^Testing Events") |>
    mutate(type = if_else(str_detect(metric, "Tabling"), "Community tabling", "Testing events"))
  if (nrow(df) == 0) return(NULL)
  
  ggplot(df, aes(month, value, fill = type)) +
    geom_col(width = 22) +
    scale_fill_manual(values = c("Community tabling" = red, "Testing events" = burgundy)) +
    x_months(d) + y_count(breaks = breaks_pretty()) +
    labs(title = "Outreach events held",
         subtitle = wrap(paste0(total(df$value[df$type == "Community tabling"]), " tabling events · ",
                                total(df$value[df$type == "Testing events"]), " testing events")))
}

p_education <- function(d) {
  att  <- sheet_rows(d, "SHW", "individuals that attended")
  sess <- sheet_rows(d, "SHW", "^Health Education Sessions")
  if (nrow(att) == 0) return(NULL)
  
  ggplot(att, aes(month, value)) +
    geom_col(fill = red, width = 22) +
    geom_text(aes(label = value), vjust = -0.4, size = 2.3, check_overlap = TRUE) +
    x_months(d) + y_count() +
    labs(title = "Health education attendance",
         subtitle = wrap(paste0(total(att$value), " attendees across ", total(sess$value),
                                " sessions (", round(sum(att$value) / sum(sess$value), 1),
                                " per session)")))
}

p_patients <- function(d) {
  df <- sheet_rows(d, "SHW", "^Total Patients")
  if (nrow(df) == 0) return(NULL)
  
  ggplot(df, aes(month, value)) +
    geom_line(colour = burgundy, linewidth = 0.7) +
    geom_point(colour = red, size = 1.6) +
    geom_text(aes(label = value), vjust = -0.9, size = 2.3, check_overlap = TRUE) +
    x_months(d) + y_count() +
    labs(title = "Testing visits each month",
         subtitle = wrap(paste0(total(df$value), " testing visits (monthly counts, so repeat visitors count again)")))
}

# ---- Testing results (Dashboard workbook) -----------------------------------
p_positivity <- function(d) {
  
  if (isTRUE(d$empty)) return(NULL)
  
  testing <- d$dash |>
    filter(
      !is.na(tests),
      !is.na(positives)
    )
  
  if (nrow(testing) == 0) {
    return(
      ggplot() +
        annotate(
          "text",
          x = 0,
          y = 0,
          label = "No testing results available\nfor the selected months.",
          size = 3
        ) +
        labs(title = "Testing results") +
        theme(
          axis.text = element_blank(),
          axis.title = element_blank(),
          panel.grid = element_blank()
        )
    )
  }
  
  results <- testing |>
    group_by(infection) |>
    summarise(
      tests = sum(tests),
      positives = sum(positives),
      .groups = "drop"
    ) |>
    filter(tests > 0) |>
    mutate(
      positive_rate = positives / tests,
      label = paste0(
        percent(positive_rate, accuracy = 0.1),
        " (", comma(positives),
        " of ", comma(tests), ")"
      )
    )
  
  if (nrow(results) == 0) {
    return(
      ggplot() +
        annotate(
          "text",
          x = 0,
          y = 0,
          label = "Zero tests recorded.\nA percentage cannot be calculated.",
          size = 3
        ) +
        labs(title = "Testing results") +
        theme(
          axis.text = element_blank(),
          axis.title = element_blank(),
          panel.grid = element_blank()
        )
    )
  }
  
  recorded_months <- sort(unique(testing$month))
  
  date_label <- paste0(
    format(min(recorded_months), "%b %Y"),
    " – ",
    format(max(recorded_months), "%b %Y"),
    " (", length(recorded_months), " recorded months)"
  )
  
  ggplot(
    results,
    aes(
      x = positive_rate,
      y = reorder(infection, positive_rate)
    )
  ) +
    geom_col(
      fill = burgundy,
      width = 0.6
    ) +
    geom_text(
      aes(label = label),
      hjust = -0.1,
      size = 2.8
    ) +
    scale_x_continuous(
      labels = label_percent(accuracy = 1),
      expand = expansion(mult = c(0, 0.65))
    ) +
    labs(
      title = "Percentage of tests with positive results",
      subtitle = paste0("Available results: ", date_label),
      x = "Percentage positive",
      y = NULL
    )
}

# ---- Target populations (Agency Goal 1 workbook) ----------------------------
p_targets <- function(d) {
  df <- d$goal |>
    filter(program == "Testing") |>
    arrange(month) |>
    mutate(ytd = cumsum(value),
           population = paste0(population, " (", comma(sum(value)), ")"), .by = population)
  if (nrow(df) == 0) return(NULL)
  
  ggplot(df, aes(month, ytd, colour = population)) +
    geom_line(linewidth = 0.7) +
    geom_point(size = 1.3) +
    scale_colour_manual(values = c(red, gold, burgundy)) + two_rows("colour") +
    x_months(d) + y_count() +
    labs(title = "Testing reach in target populations",
         subtitle = wrap("Running total of tests since the start of the period (period total in brackets)"))
}

# ---- Resource allocation (zone sheets of the Data Aggregation workbook) -----
funding_rows <- function(d) {
  zone_rows(d, "^\\$ RW$|^MNT$|^STRMU|^\\$ other THP") |>
    mutate(source = case_when(str_detect(metric, "STRMU") ~ "STRMU",
                              str_detect(metric, "RW")    ~ "Ryan White",
                              str_detect(metric, "MNT")   ~ "MNT",
                              TRUE                        ~ "Other THP funds"),
           source = factor(source, c("STRMU", "Ryan White", "MNT", "Other THP funds")))
}

p_finance <- function(d) {
  df <- funding_rows(d)
  if (nrow(df) == 0) return(NULL)
  
  df <- df |>
    mutate(panel = paste0(zone, ": ", dollar(sum(value), accuracy = 1)), .by = zone)
  
  ggplot(df, aes(month, value, fill = source)) +
    geom_col(width = 22) +
    scale_fill_manual(values = c(red, burgundy, gold, slate)) + two_rows("fill") +
    facet_wrap(~ panel, ncol = 1, scales = "free_y") +
    x_months(d) + y_count(labels = dollar) +
    labs(title = "Financial assistance by funding source",
         subtitle = "Vertical scales differ between zones")
}

p_services <- function(d) {
  df <- zone_rows(d, "^HIV education|^Bus passes|^Toiletry|^Grocery bags|^Ensure") |>
    mutate(service = metric |> str_remove(" \\(this.*") |> str_remove(" / Tx.*") |>
             str_replace("HIV education", "HIV education & adherence")) |>
    summarise(value = sum(value), .by = c(zone, service))
  if (nrow(df) == 0) return(NULL)
  
  ggplot(df, aes(value, fct_reorder(service, value, sum), fill = zone)) +
    geom_col(position = position_dodge(0.8), width = 0.75) +
    geom_text(aes(label = comma(value)), position = position_dodge(0.8),
              hjust = -0.15, size = 2.2) +
    scale_fill_manual(values = zone_colors) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.3)), labels = comma, name = NULL) +
    labs(title = "Services and supplies provided", y = NULL) +
    theme(panel.grid.major.y = element_blank(),
          panel.grid.major.x = element_line(colour = "grey92"))
}

p_referrals <- function(d) {
  df <- zone_rows(d, "^Referral - ") |>
    filter(!str_detect(metric, "TOTAL")) |>
    mutate(type = str_remove(metric, "^Referral - ")) |>
    summarise(value = sum(value), .by = c(zone, type))
  if (nrow(df) == 0) return(NULL)
  
  ggplot(df, aes(value, fct_reorder(type, value, sum), fill = zone)) +
    geom_col(width = 0.75, position = position_stack(reverse = TRUE)) +
    geom_text(data = \(x) summarise(x, value = sum(value), .by = type),
              aes(label = comma(value), fill = NULL), hjust = -0.2, size = 2.2) +
    scale_fill_manual(values = zone_colors) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.22)), labels = comma, name = NULL) +
    labs(title = "Referrals made, by type",
         subtitle = paste0(total(df$value), " referrals in total"), y = NULL) +
    theme(panel.grid.major.y = element_blank(),
          panel.grid.major.x = element_line(colour = "grey92"))
}

# ---- Caseload ---------------------------------------------------------------
p_caseload <- function(d) {
  df <- zone_rows(d, "^Caseload$")
  if (nrow(df) == 0) return(NULL)
  
  ggplot(df, aes(month, value, colour = zone)) +
    geom_line(linewidth = 0.7) +
    geom_point(size = 1.3) +
    geom_text(data = \(x) slice_max(x, month, by = zone),
              aes(label = value), hjust = -0.35, size = 2.3, show.legend = FALSE) +
    scale_colour_manual(values = zone_colors) +
    x_months(d) + y_count() + coord_cartesian(clip = "off") +
    labs(title = "Clients on caseload")
}
# ---- Contacts per client on caseload (added by Josie) -----------------------
# How many client contacts (calls, visits, other) were logged for each client on
# the caseload, by zone and month. Dividing by caseload lets the two zones be
# compared fairly, because Greensboro has about 3x as many clients as High Point.
p_contacts <- function(d) {
  
  # DENOMINATOR: clients on the caseload each month, for each zone.
  # zone_rows() pulls the "Caseload" row from the Greensboro and High Point
  # sheets. select() keeps three columns and renames value -> caseload.
  clients <- zone_rows(d, "^Caseload$") |>
    select(zone, month, caseload = value)
  
  # NUMERATOR: total client contacts logged each month, for each zone.
  contacts <- zone_rows(d, "^TOTAL CONTACTS$") |>
    select(zone, month, contacts = value)
  
  # Put the two tables side by side (matched on zone + month), then divide.
  # filter(caseload > 0) avoids dividing by zero in a month with no caseload.
  df <- inner_join(contacts, clients, by = c("zone", "month")) |>
    filter(caseload > 0) |>
    mutate(per_client = contacts / caseload)
  
  # No zone sheets uploaded -> nothing to draw. Returning NULL tells the app to
  # leave this panel blank (the same rule every other chart follows).
  if (nrow(df) == 0) return(NULL)
  
  # The highest month for each zone. Used in the chart subtitle below, so the
  # text updates by itself whenever new data or different months are chosen.
  peaks <- df |>
    slice_max(per_client, n = 1, by = zone, with_ties = FALSE) |>
    arrange(zone)
  
  ggplot(df, aes(month, per_client, colour = zone)) +  # one line per zone
    geom_line(linewidth = 0.7) +                        # the line
    geom_point(size = 1.3) +                            # a dot for each month
    scale_colour_manual(values = zone_colors) +         # THP zone colours (set at top of app.R)
    x_months(d) +                                       # same month axis as every other chart
    y_count() +                                         # y axis starts at 0
    labs(title = "Contacts per client on caseload",
         subtitle = wrap(paste0("Peak month: ",         # built from the data, never typed in
                                str_flatten(paste0(peaks$zone, " ", round(peaks$per_client, 1),
                                                   " (", format(peaks$month, "%b %Y"), ")"), "; "))))
  # Note: the app adds theme_thp (fonts, legend position) to this chart
  # automatically, so no theme code is needed here.
}

#contact types
#contact types
p_contact_types <- function(d) {
  # CHANGE these to the exact metric names in the HG tab.
  contact_labels <- c(
    "Office visits"  = "Office visits",
    "Phone calls"    = "Phone calls",
    "Home visits"    = "Home visits",
    "Other contacts" = "Other contacts"
  )
  
  df <- d$agg |>
    filter(
      sheet == "GSO data only",
      metric %in% names(contact_labels)
    ) |>
    mutate(
      type = factor(
        unname(contact_labels[metric]),
        levels = unname(contact_labels)
      )
    ) |>
    group_by(month, type) |>
    summarise(value = sum(value), .groups = "drop")
  
  if (nrow(df) == 0) return(NULL)
  # One highest point per category; ties use the earliest month.
  peaks <- df |>
    arrange(month) |>
    group_by(type) |>
    slice_max(value, n = 1, with_ties = FALSE) |>
    ungroup()
  
  ggplot(df, aes(month, value, colour = type)) +
    geom_line(linewidth = 0.7) +
    geom_point(size = 1.6) +
    geom_text(
      data = peaks,
      aes(label = scales::comma(value)),
      vjust = -0.8,
      size = 2.3,
      show.legend = FALSE
    ) +
    scale_colour_manual(
      values = c(
        "Office visits"   = burgundy,
        "Phone calls"     = red,
        "Home visits"     = gold,
        "Other contacts"  = slate
      ),
      drop = FALSE
    ) + two_rows("colour") +
    x_months(d) +
    y_count(breaks = breaks_pretty()) +
    labs(
      title = "Visits and contacts",
    ) 
}
#higher ground demographics
# ---- Higher Ground race and ethnicity ---------------------------------------
p_hg_ethnicities <- function(d) {
  ethnicity_labels <- c(
    "African American Members" = "African American",
    "White Members"= "White",
    "Latinx Members"= "Latinx",
    "Other Race/Ethnicity Members"  = "Other race/ethnicity"
  )
  
  df <- d$agg |>
    filter(
      sheet == "HG",
      metric %in% names(ethnicity_labels)
    ) |>
    mutate(
      ethnicity = factor(
        unname(ethnicity_labels[metric]),
        levels = unname(ethnicity_labels)
      )
    ) |>
    group_by(month, ethnicity) |>
    summarise(value = sum(value), .groups = "drop")
  
  if (nrow(df) == 0) return(NULL)
  
  ggplot(df, aes(month, value, colour = ethnicity)) +
    geom_line(linewidth = 0.7) +
    geom_point(size = 1.6) +
    scale_colour_manual(
      values = c(
        "African American"     = burgundy,
        "White"                = red,
        "Latinx"               = gold,
        "Other race/ethnicity" = slate
      ),
      drop = FALSE
    ) + two_rows("colour") +
    x_months(d) +
    y_count(breaks = breaks_pretty()) +
    labs(
      title = "Higher Ground race & ethnicity",
      subtitle = "Monthly member counts"
    )
}

# ---- Where each chart goes: function, width and height in inches ------------
full  <- 7.7
half  <- 3.79     # two charts per row
third <- 2.48     # three charts per row: (7.7 - 2 gaps of 0.12) / 3
charts <- list(
  # Page 1
  events         = list(plot = p_events,         w = third, h = 1.9),
  education      = list(plot = p_education,      w = third, h = 1.9),
  patients       = list(plot = p_patients,       w = third, h = 1.9),
  positivity     = list(plot = p_positivity,     w = half,  h = 2.2),
  # Page 2
  finance        = list(plot = p_finance,        w = third, h = 2.15),
  services       = list(plot = p_services,       w = third, h = 2.15),
  referrals      = list(plot = p_referrals,      w = third, h = 2.15),
  caseload       = list(plot = p_caseload,       w = third, h = 1.75),
  contacts       = list(plot = p_contacts,       w = third, h = 1.75),
  contact_types  = list(plot = p_contact_types,  w = third, h = 1.75),
  hg_ethnicities = list(plot = p_hg_ethnicities, w = third, h = 1.75),
  targets        = list(plot = p_targets,        w = third, h = 1.75)
)
# The server loops over this list, so adding the "contacts" line is all it takes
# for the app to draw the chart. No server code needs to change.

chart_box <- function(id) {
  div(class = if (charts[[id]]$w == full) "chart full" else "chart",
      plotOutput(id, width = "100%", height = paste0(charts[[id]]$h, "in")))
}

# =============================================================================
# 3. KEY STATISTICS
#    Each function writes the sentences shown beside the charts. A sentence is
#    only written when its numbers were uploaded, so missing data stays blank.
# =============================================================================

b       <- function(...) paste0("<b>", ..., "</b>")
mon     <- function(date) format(date, "%B %Y")
and     <- function(x) str_flatten_comma(x, last = " and ")
monthly <- function(df) summarise(df, value = sum(value), .by = month)
highest <- function(df) slice_max(monthly(df), value, n = 1, with_ties = FALSE)
lowest  <- function(df) slice_min(monthly(df), value, n = 1, with_ties = FALSE)

facts_outreach <- function(d) {
  tabling <- sheet_rows(d, "SHW", "^Community Event")
  testing <- sheet_rows(d, "SHW", "^Testing Events")
  events  <- bind_rows(tabling, testing)
  att     <- sheet_rows(d, "SHW", "individuals that attended")
  sess    <- sheet_rows(d, "SHW", "^Health Education Sessions")
  condoms <- sheet_rows(d, "SHW", "^Condoms Distributed")
  visits  <- sheet_rows(d, "SHW", "^Total Patients")
  prep    <- sheet_rows(d, "SHW", "^Referred to PrEP")
  quiet   <- filter(monthly(events), value == 0)$month
  
  c(
    if (nrow(events)) paste0(
      b(total(events$value), " outreach events"), " were held: ", total(tabling$value),
      " community tabling and ", total(testing$value), " testing events. ",
      mon(highest(events)$month), " was the busiest month (", highest(events)$value, " events)",
      if (length(quiet) > 3) paste0("; ", length(quiet), " months had none")
      else if (length(quiet)) paste0("; none were recorded in ", and(mon(quiet))), "."),
    if (nrow(att) && nrow(sess)) paste0(
      b(total(sess$value), " education sessions"), " reached ", b(total(att$value), " attendees"),
      ", an average of ", round(sum(att$value) / sum(sess$value), 1), " per session. ",
      "Monthly attendance ranged from ", lowest(att)$value, " (", mon(lowest(att)$month),
      ") to ", highest(att)$value, " (", mon(highest(att)$month), ")."),
    if (nrow(condoms)) paste0(
      b(total(condoms$value), " condoms"), " were distributed, about ",
      comma(mean(monthly(condoms)$value), 1), " a month, peaking in ", mon(highest(condoms)$month),
      " (", comma(highest(condoms)$value), ")."),
    if (nrow(visits)) paste0(
      b(total(visits$value), " testing visits"), " were recorded, averaging ",
      round(mean(visits$value)), " a month: lowest in ", mon(lowest(visits)$month), " (",
      lowest(visits)$value, ") and highest in ", mon(highest(visits)$month), " (",
      highest(visits)$value, ")."),
    if (nrow(prep) && nrow(visits)) paste0(
      b(total(prep$value), " PrEP referrals"), " were made, about ",
      round(100 * sum(prep$value) / sum(visits$value)), " for every 100 testing visits.")
  )
}

facts_testing <- function(d) {
  if (nrow(d$dash) == 0) return(NULL)
  rates <- function(group) {
    d$dash |>
      summarise(tests = sum(tests), positives = sum(positives), .by = all_of(group)) |>
      mutate(rate = positives / tests) |>
      arrange(desc(rate))
  }
  inf  <- rates("infection")
  zone <- rates("zone")
  top  <- inf[1, ]
  low  <- inf[nrow(inf), ]
  
  c(
    paste0(b(comma(sum(inf$tests)), " tests"), " were run for ", and(sort(inf$infection)), ", and ",
           b(sum(inf$positives)), " came back positive (", percent(sum(inf$positives) / sum(inf$tests), 0.1), ")."),
    paste0(top$infection, " had the highest positivity at ", b(percent(top$rate, 0.1)), " (",
           top$positives, " of ", comma(top$tests), " tests); ", low$infection, " had the lowest at ",
           b(percent(low$rate, 0.1)), " (", low$positives, " of ", comma(low$tests), ")."),
    paste0("By zone: ", str_flatten(paste0(zone$zone, " ran ", comma(zone$tests), " tests with ",
                                           percent(zone$rate, 0.1), " positive"), "; "), "."),
    paste0("Monthly positives are small counts (", max(monthly(rename(d$dash, value = positives))$value),
           " at most across all infections), so month-to-month rates swing widely."),
    if (max(d$dash$month) < d$to) paste0("Results are recorded through ",
                                         format(max(d$dash$month), "%B %Y"), ".")
  )
}

facts_resources <- function(d) {
  dollars   <- zone_rows(d, "^TOTAL \\$")
  funding   <- funding_rows(d) |> summarise(value = sum(value), .by = source) |> arrange(desc(value))
  caseload  <- zone_rows(d, "^Caseload$")
  referrals <- zone_rows(d, "^Referral - ") |> filter(!str_detect(metric, "TOTAL")) |>
    summarise(value = sum(value), .by = metric) |> arrange(desc(value))
  supplies  <- zone_rows(d, "^Bus passes|^Grocery bags|^Toiletry|^Ensure") |>
    summarise(value = sum(value), .by = metric) |> arrange(desc(value)) |>
    mutate(metric = str_to_lower(str_remove(metric, " \\(this.*")))
  
  # dollars per client = zone total / that zone's average monthly caseload
  per_client <- dollars |>
    summarise(dollars = sum(value), .by = zone) |>
    inner_join(summarise(caseload, clients = mean(value), .by = zone), by = "zone") |>
    arrange(zone)
  
  c(
    if (nrow(dollars)) paste0(
      b(dollar(sum(dollars$value), 1)), " in financial assistance was given: ",
      str_flatten(paste0(per_client$zone, " ", dollar(per_client$dollars, 1), " (",
                         percent(per_client$dollars / sum(per_client$dollars), 1), ")"), ", "), "."),
    if (nrow(per_client)) paste0(
      "Per client on caseload that is ", and(paste0(b(dollar(per_client$dollars / per_client$clients, 1)),
                                                    " in ", per_client$zone)), "."),
    if (nrow(funding)) paste0(
      funding$source[1], " was the largest funding source at ", b(dollar(funding$value[1], 1)),
      " (", percent(funding$value[1] / sum(funding$value), 1), " of the total), followed by ",
      funding$source[2], " (", dollar(funding$value[2], 1), ")."),
    if (nrow(dollars)) paste0(
      "Spending was highest in ", mon(highest(dollars)$month), " (", dollar(highest(dollars)$value, 1),
      ") and lowest in ", mon(lowest(dollars)$month), " (", dollar(lowest(dollars)$value, 1), ")."),
    if (nrow(referrals)) paste0(
      b(total(referrals$value), " referrals"), " were made. The top three types (",
      and(str_squish(str_remove(referrals$metric[1:3], "^Referral - "))), ") account for ",
      percent(sum(referrals$value[1:3]) / sum(referrals$value), 1), "."),
    if (nrow(supplies)) paste0(
      "Most-provided supplies: ", b(comma(supplies$value[1]), " ", supplies$metric[1]), " and ",
      b(comma(supplies$value[2]), " ", supplies$metric[2]), ".")
  )
}

facts_caseload <- function(d) {
  caseload <- zone_rows(d, "^Caseload$")
  contacts <- zone_rows(d, "^TOTAL CONTACTS$")
  flow     <- function(pattern) sum(sheet_rows(d, "HP & GSO data", pattern)$value)
  if (nrow(caseload) == 0) return(NULL)
  
  all   <- arrange(monthly(caseload), month)
  last  <- caseload |> filter(month == max(month)) |> arrange(zone)
  rate  <- inner_join(summarise(contacts, contacts = sum(value), .by = zone),
                      summarise(caseload, clients = sum(value), .by = zone), by = "zone") |>
    arrange(zone)
  
  c(
    paste0("The combined caseload averaged ", b(round(mean(all$value)), " clients"), " a month, moving from ",
           first(all$value), " in ", mon(first(all$month)), " to ", b(last(all$value)), " in ",
           mon(last(all$month)), " (", and(paste(last$zone, last$value)), ")."),
    if (nrow(sheet_rows(d, "HP & GSO data", "^NEW clients"))) paste0(
      b(flow("^NEW clients"), " new clients"), " enrolled, ", flow("^Re-opened"), " cases were re-opened and ",
      flow("^Total discharges"), " clients were discharged."),
    if (nrow(rate)) paste0(
      b(total(contacts$value), " client contacts"), " were logged, an average of ",
      and(paste0(b(round(rate$contacts / rate$clients, 1)), " per client per month in ", rate$zone)), ".")
  )
}

facts_targets <- function(d) {
  tested  <- d$goal |> filter(program == "Testing") |> summarise(value = sum(value), .by = population)
  managed <- d$goal |> filter(program == "Case Management") |> summarise(value = mean(value), .by = population)
  meals   <- sheet_rows(d, "HG", "^Meals Served")
  groups  <- sheet_rows(d, "HG", "Participating in Support Groups")
  group_sessions <- sheet_rows(d, "HG", "^Support Group Sessions")
  
  c(
    if (nrow(tested)) paste0(
      "Tests reaching target populations: ", and(paste0(b(comma(tested$value)), " ", tested$population)), "."),
    if (nrow(managed)) paste0(
      "Case management served, on average each month, ",
      and(paste0(b(round(managed$value)), " ", managed$population)), " clients."),
    if (nrow(meals)) paste0(
      "Higher Ground served ", b(total(meals$value), " meals"), ", about ", round(mean(meals$value)),
      " a month, peaking in ", mon(highest(meals)$month), " (", highest(meals)$value, ")."),
    if (nrow(groups)) paste0(
      "Its ", total(group_sessions$value), " support group sessions drew ",
      b(total(groups$value), " participants"), " (", round(sum(groups$value) / sum(group_sessions$value), 1),
      " per session).")
  )
}

facts <- list(facts_outreach = facts_outreach, facts_testing = facts_testing,
              facts_resources = facts_resources, facts_caseload = facts_caseload,
              facts_targets = facts_targets)

facts_box <- function(id) div(class = "facts", uiOutput(id))


# =============================================================================
# 3b. NARRATIVES
#    An optional written note under each section, typed in on the upload
#    screen. A note only appears on the report when something is typed, so
#    blank sections look exactly as before. The character limits keep both
#    pages from running past the bottom when every note is filled in.
# =============================================================================

narrative_sections <- tribble(
  ~id,             ~section,                             ~max_chars, ~placeholder,
  "nar_outreach",  "Outreach & education",               450, "e.g. During March, 52 individuals were tested for STIs and 400 condoms were distributed in Greensboro!",
  "nar_testing",   "Testing results",                    450, "e.g. Context behind this period's results, such as a new testing site or event.",
  "nar_resources", "Resource allocation",                200, "e.g. Throughout March, 150 bags of food were distributed to clients.",
  "nar_caseload",  "Caseload & client contact",          200, "e.g. In March, 85 clients achieved a suppressed viral load (<200)!",
  "nar_targets",   "Target populations & Higher Ground", 200, "e.g. In March, Higher Ground served 450 meals and offered 6 supportive/educational programs."
)

# Sidebar: one typing box per section
narrative_input <- function(id) {
  row <- filter(narrative_sections, .data$id == !!id)
  textAreaInput(id, paste0(row$section, " (up to ", row$max_chars, " characters)"),
                rows = 3, resize = "vertical", placeholder = row$placeholder) |>
    tagAppendAttributes(maxlength = row$max_chars, .cssSelector = "textarea")
}

# Report: where the note sits, under its section
narrative_box <- function(id) uiOutput(paste0(id, "_box"))

narrative_css <- "
  .nar-head { font-size: 15px; font-weight: 700; color: #6B1453; margin: 18px 0 2px;
              padding-top: 14px; border-top: 1px solid #EEE; }
  .nar-inputs label { font-size: 12px; font-weight: 600; }
  .nar-inputs textarea { font-size: 12px; }
  .controls .btn-print { margin-top: 6px; }
  .narrative { background: #FAF1F3; border-left: 3px solid #6B1453; margin: 0.05in 0 0;
               padding: 0.05in 0.1in; font-size: 8pt; line-height: 1.4; color: #2B2B2B;
               white-space: pre-line; overflow-wrap: anywhere; }
  @media print {
    .narrative { background: #FAF1F3 !important; border-left-color: #6B1453 !important; }
  }
"


# =============================================================================
# 4. PAGE LAYOUT
# =============================================================================

css <- "
  body { background: #ECE8EA; font-family: 'Helvetica Neue', Helvetica, Arial, sans-serif; color: #2B2B2B; }

  /* Loading screen */
  #loading { position: fixed; inset: 0; z-index: 9999; background: #6B1453; color: white;
             display: none; flex-direction: column; align-items: center; justify-content: center; }
  #loading.show { display: flex; }
  #loading h1 { font-size: 30px; font-weight: 700; margin: 0 0 6px; }
  #loading p  { font-size: 15px; opacity: .85; margin: 0 0 28px; }
  .spinner { width: 46px; height: 46px; border: 5px solid rgba(255,255,255,.25);
             border-top-color: #C4343B; border-radius: 50%; animation: spin 0.9s linear infinite; }
  @keyframes spin { to { transform: rotate(360deg); } }

  /* Upload panel on the left */
  .controls { position: fixed; top: 0; left: 0; bottom: 0; width: 280px; padding: 22px 18px;
              background: white; border-right: 1px solid #DDD; overflow-y: auto; }
  .controls h3 { margin: 0 0 4px; font-size: 18px; font-weight: 700; color: #6B1453; }
  .controls .hint { font-size: 12px; color: #666; margin-bottom: 14px; }
  .status { font-size: 12.5px; margin: -6px 0 14px; line-height: 1.6; }
  .status .ok { color: #2E7D32; } .status .missing { color: #999; } .status .bad { color: #C4343B; }
  .months .shiny-options-group { columns: 2; margin-bottom: 14px; }
  .months .checkbox { margin-top: 0; }
  .btn-print { background: #C4343B; color: white; border: 0; width: 100%; font-weight: 600; }
  .btn-print:hover { background: #A52A31; color: white; }

  /* Report pages: US Letter */
  .report { margin-left: 280px; padding: 24px 0; }
  .page { width: 8.5in; height: 11in; margin: 0 auto 24px; padding: 0.4in; background: white;
          box-shadow: 0 2px 12px rgba(0,0,0,.15); overflow: hidden; position: relative; }
  .banner { background: #C4343B; color: white; margin: -0.4in -0.4in 0.14in; padding: 0.24in 0.4in 0.2in;
            display: flex; justify-content: space-between; align-items: flex-end;
            border-bottom: 0.07in solid #6B1453; }
  .banner .org { font-size: 10pt; letter-spacing: .12em; text-transform: uppercase; opacity: .9; }
  .banner .title { font-size: 22pt; font-weight: 700; line-height: 1.1; }
  .banner .period { font-size: 10pt; text-align: right; }
  .banner.small { padding: 0.12in 0.4in 0.1in; } .banner.small .title { font-size: 13pt; }

  .section { font-size: 9.5pt; font-weight: 700; letter-spacing: .08em; text-transform: uppercase;
             color: #C4343B; border-bottom: 1.5px solid #C4343B; margin: 0.1in 0 0.07in; padding-bottom: 2px; }
  .kpis { display: grid; grid-template-columns: repeat(4, 1fr); gap: 0.1in; }
  .kpi { background: #FAF1F3; border-left: 4px solid #C4343B; padding: 0.07in 0.1in; }
  .kpi .value { font-size: 17pt; font-weight: 700; color: #6B1453; line-height: 1.15; }
  .kpi .name { font-size: 7.5pt; color: #555; }
  .grid { display: grid; grid-template-columns: 1fr 1fr; gap: 0.06in 0.12in; }
  .grid3 { display: grid; grid-template-columns: repeat(3, 1fr); gap: 0.06in 0.12in; }
  .chart.full { grid-column: 1 / -1; }
  .facts.wide { grid-column: 1 / -1; }
  /* Full-width key statistics flow into two columns to save height */
  .facts.wide ul { column-count: 2; column-gap: 0.25in; }
  .facts.wide li { break-inside: avoid; }
  .facts ul { margin: 2px 0 0; padding-left: 14px; font-size: 8pt; line-height: 1.33; }
  .facts li { margin-bottom: 3px; } .facts li::marker { color: #C4343B; }
  .facts b { color: #6B1453; }
  .shiny-plot-output img { width: 100%; height: 100%; }
  .footer { position: absolute; bottom: 0.2in; left: 0.4in; right: 0.4in; font-size: 6.5pt; color: #888;
            display: flex; justify-content: space-between; }

  @page { size: letter; margin: 0; }
  @media print {
    * { -webkit-print-color-adjust: exact; print-color-adjust: exact; }
    body { background: white; }
    .controls, #loading { display: none !important; }
    .report { margin: 0; padding: 0; }
    .page { margin: 0; box-shadow: none; page-break-after: always; }
    .page:last-child { page-break-after: auto; }
    /* Shiny's built-in print styles strip colours; put the THP colours back */
    .banner { background: #C4343B !important; }
    .banner * { color: white !important; }
    .section { color: #C4343B !important; }
    .kpi { background: #FAF1F3 !important; }
    .kpi .value { color: #6B1453 !important; }
    .kpi .name { color: #555 !important; }
    .footer * { color: #888 !important; }
    .facts b { color: #6B1453 !important; }
  }
"

# Show the loading screen whenever the app is starting up or working
js <- "
  // Wait 0.4 s before covering the screen, so typing a narrative doesn't flash it
  var busyTimer;
  $(document).on('shiny:busy', function() {
    busyTimer = setTimeout(function() { $('#loading').addClass('show'); }, 400);
  });
  $(document).on('shiny:idle', function() {
    clearTimeout(busyTimer);
    $('#loading').removeClass('show');
  });

  // Download button: photograph each report page and place it on its own
  // US Letter page of a PDF, then save the file to the Downloads folder.
  async function downloadPdf() {
    $('#loading p').text('Preparing your PDF\u2026');
    $('#loading').addClass('show');
    try {
      const pdf   = new jspdf.jsPDF({ unit: 'in', format: 'letter' });
      const pages = document.querySelectorAll('.page');
      for (let i = 0; i < pages.length; i++) {
        const picture = await html2canvas(pages[i], { scale: 3, backgroundColor: '#FFFFFF' });
        if (i > 0) pdf.addPage();
        pdf.addImage(picture.toDataURL('image/jpeg', 0.95), 'JPEG', 0, 0, 8.5, 11);
      }
      // e.g. THP_Dashboard_July_2025-June_2026.pdf
      const period = $('.banner .period').first().text().split(' (')[0];
      pdf.save('THP_Dashboard_' + period.replace(' \u2013 ', '-').replace(/ /g, '_') + '.pdf');
    } catch (error) {
      alert('The PDF could not be created. Check your internet connection and try again.');
    }
    $('#loading').removeClass('show');
    $('#loading p').text('Building your dashboard\u2026');
  }
"

# The two small libraries the download button uses (loaded from the web)
pdf_libraries <- tagList(
  tags$script(src = "https://cdnjs.cloudflare.com/ajax/libs/html2canvas/1.4.1/html2canvas.min.js"),
  tags$script(src = "https://cdnjs.cloudflare.com/ajax/libs/jspdf/2.5.1/jspdf.umd.min.js")
)

ui <- fluidPage(
  title = "THP Dashboard",
  tags$head(tags$style(HTML(css)), tags$style(HTML(narrative_css)), tags$script(HTML(js)),
            pdf_libraries),
  
  div(id = "loading", class = "show",
      h1("Triad Health Project"), p("Building your dashboard…"), div(class = "spinner")),
  
  div(class = "controls",
      h3("THP Dashboard"),
      div(class = "hint", "Upload any of the Data Aggregation, Agency Goal 1 and Dashboard
          workbooks, for one year or several. Sections without data stay blank."),
      fileInput("files", NULL, multiple = TRUE, accept = ".xlsx",
                buttonLabel = "Choose files", placeholder = "No files yet"),
      uiOutput("status"),
      selectInput("quick", "Quick pick", choices = c("Choose a fiscal year..." = "")),
      div(class = "months",
          checkboxGroupInput("months", "Months to include", choices = NULL)),
      div(class = "nar-head", "Narratives"),
      div(class = "hint", "Optional. Anything typed here appears under that section of the
          report; boxes left blank are not shown."),
      div(class = "nar-inputs", map(narrative_sections$id, narrative_input)),
      tags$button("Download PDF", class = "btn btn-print", onclick = "downloadPdf()")
  ),
  
  div(class = "report",
      div(class = "page",
          uiOutput("banner"),
          div(class = "section", "At a glance"),
          uiOutput("kpis"),
          # Three charts in one row, key statistics in two columns underneath
          div(class = "section", "Outreach & education"),
          div(class = "grid3", chart_box("events"), chart_box("education"),
              chart_box("patients"),
              div(class = "facts wide", uiOutput("facts_outreach"))),
          narrative_box("nar_outreach"),
          div(class = "section", "Testing results"),
          div(class = "grid", facts_box("facts_testing"), chart_box("positivity")),
          narrative_box("nar_testing"),
          uiOutput("footer1")),
      
      # ---- Page 2 ----
      div(class = "page",
          uiOutput("banner2"),
          div(class = "section", "Resource allocation"),
          div(class = "grid3", chart_box("finance"), chart_box("services"),
              chart_box("referrals"),
              div(class = "facts wide", uiOutput("facts_resources"))),
          narrative_box("nar_resources"),
          div(class = "section", "Caseload & client contact"),
          div(class = "grid3", chart_box("caseload"), chart_box("contacts"),
              chart_box("contact_types"),
              div(class = "facts wide", uiOutput("facts_caseload"))),
          narrative_box("nar_caseload"),
          div(class = "section", "Target populations & Higher Ground"),
          div(class = "grid3", chart_box("hg_ethnicities"), chart_box("targets"),
              facts_box("facts_targets")),
          narrative_box("nar_targets"),
          uiOutput("footer2"))
  )
)


# =============================================================================
# 5. SERVER
# =============================================================================

server <- function(input, output, session) {
  
  # Read everything that was uploaded (re-runs when the files change)
  loaded <- reactive(load_files(input$files))
  
  # List every month covered by the uploads as a tick box. The July-June year
  # with the most data starts ticked; any combination can be chosen after that.
  all_months <- reactive({
    months <- c(loaded()$agg$month, loaded()$goal$month, loaded()$dash$month)
    if (length(months) == 0) return(as.Date(character()))
    seq(min(months), max(months), by = "month")
  })
  
  observe({
    months <- all_months()
    if (length(months) == 0) return()
    with_data <- unique(c(loaded()$agg$month, loaded()$goal$month, loaded()$dash$month))
    counts    <- rev(table(fy_of(with_data)))
    best      <- as.numeric(names(counts)[which.max(counts)])
    years     <- sort(unique(fy_of(months)), decreasing = TRUE)
    
    updateCheckboxGroupInput(session, "months",
                             choices  = set_names(as.character(months), format(months, "%b %Y")),
                             selected = as.character(months[fy_of(months) == best]))
    updateSelectInput(session, "quick",
                      choices = c("Choose a fiscal year..." = "", set_names(years, fy_label(years)),
                                  "All months" = "all", "Clear all" = "none"))
  })
  
  # Quick pick ticks a whole fiscal year (or everything, or nothing) in one go
  observeEvent(input$quick, {
    req(input$quick)
    months <- all_months()
    picked <- switch(input$quick,
                     all  = months,
                     none = months[0],
                     months[fy_of(months) == as.numeric(input$quick)])
    updateCheckboxGroupInput(session, "months", selected = as.character(picked))
    updateSelectInput(session, "quick", selected = "")
  }, ignoreInit = TRUE)
  
  # The uploaded data cut down to the ticked months
  d <- reactive(select_months(loaded(), as.Date(input$months)))
  
  # ---- Sidebar: which workbooks were recognised ----
  output$status <- renderUI({
    kinds <- c("Data Aggregation", "Agency Goal 1", "Dashboard")
    tagList(div(class = "status",
                map(kinds, \(k) {
                  n <- sum(loaded()$found == k)
                  if (n > 0) div(class = "ok", paste0("✓ ", k, if (n > 1) paste0(" (", n, " files)")))
                  else       div(class = "missing", paste0("– ", k, " not uploaded"))
                }),
                map(loaded()$skipped, \(f) div(class = "bad", paste0("✗ Not recognised: ", f)))
    ))
  })
  
  # ---- Page headers and footers ----
  period <- reactive({
    if (d()$empty) return("No months selected")
    paste0(format(d()$from, "%B %Y"), " \u2013 ", format(d()$to, "%B %Y"),
           if (d()$left_out > 0) paste0(" (", d()$left_out, " month",
                                        if (d()$left_out > 1) "s", " left out)"))
  })
  
  # "FY 2025-26 Dashboard" when exactly one July-June year is ticked, else "Dashboard"
  title <- reactive({
    whole_year <- !d()$empty && month(d()$from) == 7 && d()$to == d()$from + months(11) && d()$left_out == 0
    paste(if (whole_year) fy_label(year(d()$from)), "Dashboard") |> str_squish()
  })
  
  output$banner <- renderUI(div(class = "banner",
                                div(div(class = "org", "Triad Health Project"),
                                    div(class = "title", title())),
                                div(class = "period", period())))
  output$banner2 <- renderUI(div(class = "banner small",
                                 div(class = "title", title()),
                                 div(class = "period", period())))
  
  footer <- function(page) renderUI(div(class = "footer",
                                        span(paste0("Source: THP Data Aggregation, Agency Goal 1 and Dashboard workbooks. Generated ",
                                                    format(Sys.Date(), "%B %d, %Y"), ".")),
                                        span(paste("Page", page, "of 2"))))
  output$footer1 <- footer(1)
  output$footer2 <- footer(2)
  
  # ---- Headline numbers ----
  output$kpis <- renderUI({
    # sum of the matching rows, or a dash when that workbook is missing
    kpi <- function(label, df, format = comma) {
      value <- if (nrow(df) == 0) "—" else format(sum(df$value))
      div(class = "kpi", div(class = "value", value), div(class = "name", label))
    }
    latest_caseload <- zone_rows(d(), "^Caseload$") |> slice_max(month, n = 1, with_ties = TRUE)
    
    div(class = "kpis",
        kpi("Testing visits",                    sheet_rows(d(), "SHW", "^Total Patients")),
        kpi("Condoms distributed",               sheet_rows(d(), "SHW", "^Condoms Distributed")),
        kpi("Outreach & testing events",         sheet_rows(d(), "SHW", "^Community Event|^Testing Events")),
        kpi("Health education attendees",        sheet_rows(d(), "SHW", "individuals that attended")),
        kpi("Meals served at Higher Ground",     sheet_rows(d(), "HG", "^Meals Served")),
        kpi("Grocery bags to clients",           zone_rows(d(), "^Grocery bags")),
        kpi("Financial assistance given",        zone_rows(d(), "^TOTAL \\$"), \(x) dollar(x, accuracy = 1)),
        kpi(paste0("Clients on caseload",
                   if (nrow(latest_caseload)) format(latest_caseload$month[1], " (%b %Y)")),
            latest_caseload)
    )
  })
  
  # ---- Key statistics beside the charts ----
  for (id in names(facts)) local({
    write_facts <- facts[[id]]
    output[[id]] <- renderUI(tags$ul(map(write_facts(d()), \(x) tags$li(HTML(x)))))
  })
  
  # ---- Narratives under each section (blank box -> nothing shown) ----
  for (i in seq_len(nrow(narrative_sections))) local({
    id    <- narrative_sections$id[i]
    limit <- narrative_sections$max_chars[i]
    output[[paste0(id, "_box")]] <- renderUI({
      text <- (input[[id]] %||% "") |> str_replace_all("\n\\s*\n+", "\n") |> str_trim()
      if (!nzchar(text)) return(NULL)
      div(class = "narrative", str_sub(text, 1, limit))
    })
  })
  
  # ---- Charts: drawn at 2x so they stay sharp when printed ----
  for (id in names(charts)) local({
    chart <- charts[[id]]
    output[[id]] <- renderPlot({
      p <- chart$plot(d())
      if (is.null(p)) return(NULL)      # no data uploaded -> blank panel
      p + theme_thp
    }, width = chart$w * 192, height = chart$h * 192, res = 192)
  })
}

shinyApp(ui, server)