library(shiny)
library(readr)
library(dplyr)
library(ggplot2)
library(DT)
library(scales)
library(openxlsx)

# write.csv(growthcleanr::syngrowth, "../data/syngrowth.csv")

options(shiny.maxRequestSize = 2 * 1024^3) # 2 GB

# Histogram caption (required measures and filters): left-aligned, smaller than the axis text
caption_theme <- ggplot2::theme(plot.caption = ggplot2::element_text(hjust = 0, size = 11, colour = "grey30"))

okabe_ito <- c(
  blue      = "#0072B2",
  orange    = "#E69F00",
  green     = "#009E73",
  purple    = "#CC79A7",
  sky       = "#56B4E9",
  vermilion = "#D55E00",
  yellow    = "#F0E442",
  grey      = "#999999"
)

# The stratified histogram is limited to length(okabe_ito) groups (checked where it is drawn)
okabe_ito_values <- function(n) unname(okabe_ito[seq_len(n)])

# ---- Pure helpers (no reactivity; tested directly in tests/) ----

# Display order for strata: "< x" before ">= x" for a cutpoint; otherwise numeric order if every level is a number,
# else alphabetical; "Missing" always last.
order_strata <- function(g) {
  g <- unique(as.character(g))
  has_missing <- "Missing" %in% g
  g <- setdiff(g, "Missing")
  below <- startsWith(g, "< ")
  above <- startsWith(g, "\u2265 ")
  if (length(g) && all(below | above)) {
    g <- c(g[below], g[above])
  } else {
    num <- suppressWarnings(as.numeric(g))
    g <- if (length(g) && !anyNA(num)) g[order(num)] else sort(g)
  }
  c(g, if (has_missing) "Missing")
}

`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

filter_id <- function(i) {
  if (i <= 26) LETTERS[i] else paste0("F", i)
}

# Restricted recursive-descent parser: never evaluates user-supplied R code.
parse_boolean <- function(expression, ids) {
  expression <- toupper(trimws(expression))
  if (!nzchar(expression)) expression <- paste(ids, collapse = " AND ")
  if (!nzchar(expression)) return(NULL)
  tokens <- regmatches(expression, gregexpr("[A-Z][A-Z0-9]*|[()]|[^[:space:]]", expression, perl = TRUE))[[1]]
  pos <- 1L
  peek <- function() if (pos <= length(tokens)) tokens[pos] else ""
  take <- function() { token <- peek(); pos <<- pos + 1L; token }
  atom <- function() {
    token <- take()
    if (token == "NOT") return(list(op = "NOT", left = atom()))
    if (token == "(") {
      node <- parse_or()
      if (take() != ")") stop("Expected closing parenthesis.")
      return(node)
    }
    if (!token %in% ids) stop(paste("Expected an enabled filter ID; found", if (nzchar(token)) token else "end of expression"))
    list(op = "ID", id = token)
  }
  parse_and <- function() {
    node <- atom()
    while (peek() == "AND") { take(); node <- list(op = "AND", left = node, right = atom()) }
    node
  }
  parse_or <- function() {
    node <- parse_and()
    while (peek() == "OR") { take(); node <- list(op = "OR", left = node, right = parse_and()) }
    node
  }
  node <- parse_or()
  if (nzchar(peek())) stop(paste("Unexpected token:", peek()))
  node
}

boolean_eval <- function(node, masks) {
  switch(node$op, ID = masks[[node$id]],
         NOT = !boolean_eval(node$left, masks),
         AND = boolean_eval(node$left, masks) & boolean_eval(node$right, masks),
         OR = boolean_eval(node$left, masks) | boolean_eval(node$right, masks))
}

boolean_label <- function(node) {
  switch(node$op, ID = node$id,
         NOT = paste0("(NOT ", boolean_label(node$left), ")"),
         paste0("(", boolean_label(node$left), " ", node$op, " ", boolean_label(node$right), ")"))
}

summary_str <- function(x) {
  
  if (length(x) == 0 || all(is.na(x))) {
    return(NA_character_)
  }
  
  q <- quantile(
    x,
    probs = c(0.25, 0.50, 0.75),
    na.rm = TRUE
  )
  
  # Up to 2 decimals, half rounds up (not sprintf's half-to-even), trailing zeros dropped: 2, 2.5, 2.33, 1.75.
  r <- floor(q * 100 + 0.5 + 1e-9) / 100
  formatted <- sub("[.]?0+$", "", sprintf("%.2f", r))
  sprintf("%s (%s, %s)", formatted[2], formatted[1], formatted[3])
  
}

measure_labels <- c(
  WEIGHTKG = "Weight",
  HEIGHTCM = "Height",
  HEADCM = "Head Circumference"
)

# "Weight + Height" etc.: the measures required at each visit. Shown once in table headings, the Excel title rows
# and Metadata, not as a column (decided 2026-12-04).
required_label <- function(params) {
  if (!length(params)) return("None")
  paste(measure_labels[params], collapse = " + ")
}

make_summary_table <- function(d, selected_params) {
  
  if (is.null(selected_params) ||
      length(selected_params) == 0) {
    return(data.frame())
  }
  
  visit_keys <- c("subjid", "visit_id")
  
  make_row <- function(obs_df, visit_df) {
    
    visits_per_patient <- visit_df %>% count(subjid) %>% pull(n)
    
    data.frame(
      Participants =
        comma(n_distinct(visit_df$subjid)),
      
      `Total Visits` =
        comma(nrow(visit_df)),
      
      `Visits per Participant\nMedian (Q1, Q3)` = summary_str(visits_per_patient),
      `Visits per Participant\nMin, Max` = if (length(visits_per_patient))
        paste(min(visits_per_patient), max(visits_per_patient), sep = ", ") else NA_character_,
      `Total Measurements` = comma(nrow(obs_df)),
      
      check.names = FALSE
    )
  }
  
  rows <- list()
  
  # `d` always comes from qualifying_data(), so every visit in it already has
  # all of `selected_params`; no need to re-check per visit (slow on large data).
  combined_obs <- d %>%
    filter(param %in% selected_params)

  combined_visits <- combined_obs %>%
    distinct(subjid, visit_id)
  
  rows[[length(rows) + 1]] <- make_row(
    combined_obs,
    combined_visits
  )
  bind_rows(rows)
}

# Measurement filter columns added at mapping (decided 2026-12-08, #33b). Each holds the row's own measurement on rows
# of its param and NA elsewhere. In apply_filters, a row of that param is judged by its own value; every other row of
# the visit is judged by whether the visit has ANY row of that param that passes (so heights and HCs are not dropped
# by a weight filter). Not offered as stratifiers.
measure_filter_cols <- c(wt_filter = "WEIGHTKG", ht_filter = "HEIGHTCM", hc_filter = "HEADCM")

add_measure_filter_cols <- function(d) {
  for (col in names(measure_filter_cols))
    d[[col]] <- ifelse(d$param == measure_filter_cols[[col]], d$measurement, NA_real_)
  d
}

# Hybrid rule for a measurement filter column: own result on that param's rows; "any passing row of that param in
# the same visit" on the other rows.
measure_filter_keep <- function(d, keep, param_value) {
  is_param <- d$param == param_value & !is.na(d$param)
  visit_key <- paste(d$subjid, d$visit_id, sep = "\r")
  passing_visits <- unique(visit_key[is_param & keep])
  ifelse(is_param, keep, visit_key %in% passing_visits)
}

# Keep rows of `d` that satisfy the parsed filter expression `tree`;
# `settings` is the named list of enabled filters (id, col, type, values, lower, upper).
apply_filters <- function(d, settings, tree) {
  if (is.null(tree)) return(d)
  filter_results <- vector(
    "list",
    length(settings)
  )
  
  for (i in seq_along(settings)) {
    
    filter_setting <- settings[[i]]
    
    colname <- filter_setting$col
    filter_type <- filter_setting$type
    
    x <- d[[colname]]
    
    keep <- rep(TRUE, nrow(d))
    
    if (filter_type == "not_missing") {
      
      keep <- !is.na(x)
      
    } else if (filter_type == "missing") {
      
      keep <- is.na(x)
      
    } else if (filter_type == "disabled") {
      next
    } else {
      
      use_range <-
        if (filter_type == "continuous") {
          TRUE
        } else if (filter_type == "cat") {
          FALSE
        } else {
          is.numeric(x)
        }
      
      if (use_range) {
        
        keep <-
          !is.na(x) &
          x >= filter_setting$lower &
          x <= filter_setting$upper
        
      } else {
        
        keep <-
          as.character(x) %in%
          as.character(filter_setting$values)
        
      }
      
    }
    
    keep[is.na(keep)] <- FALSE
    if (colname %in% names(measure_filter_cols)) {
      param_value <- measure_filter_cols[[colname]]
      # "Missing" on other rows means the visit has no non-missing value of that param
      keep <- if (filter_type == "missing")
        !measure_filter_keep(d, !is.na(x), param_value) | (d$param == param_value & is.na(x))
      else measure_filter_keep(d, keep, param_value)
    }
    filter_results[[i]] <- keep
    
  }
  
  names(filter_results) <- names(settings)
  final_keep <- boolean_eval(tree, filter_results)
  final_keep[is.na(final_keep)] <- FALSE
  d[final_keep, , drop = FALSE]
}

# Measurement rows for `params` (finite, > 0) at visits that have every one of `params`.
qualifying_rows <- function(d, params) {
  if (!length(params)) return(d[0, ])
  d <- d %>% filter(param %in% params, is.finite(measurement),
                    measurement > 0, !is.na(subjid), !is.na(visit_id),
                    nzchar(as.character(subjid)), nzchar(visit_id))
  # distinct() + count() gives the same result as group_by() + n_distinct(), ~2x faster
  keys <- d %>% distinct(subjid, visit_id, param) %>%
    count(subjid, visit_id, name = "n_params") %>%
    filter(n_params == length(params)) %>% select(subjid, visit_id)
  semi_join(d, keys, by = c("subjid", "visit_id"))
}

# Non-blank values that cannot be read as numbers (e.g. "1,826", "5.1 kg", dates).
unreadable_numbers <- function(x) {
  if (is.numeric(x) && !inherits(x, "Date")) return(rep(FALSE, length(x)))
  s <- trimws(as.character(x))
  !is.na(s) & nzchar(s) & is.na(suppressWarnings(as.numeric(s)))
}

# Read one column of a CSV as text, so IDs such as "007" keep their leading zeros.
read_text_col <- function(path, col) {
  data.table::fread(path, select = col, colClasses = "character", na.strings = c("", "NA"))[[1]]
}

# Problems that stop Apply Mapping; NULL if none. `aliases` are the weight/height/HC parameter values (long) or
# columns (semi-wide) picked on Tab 2.
mapping_problem <- function(d, age_col, aliases, format) {
  bad <- unreadable_numbers(d[[age_col]])
  if (any(bad))
    return(paste0("Visit Age (Days) must be a number of days. Column '", age_col, "' has values that are not ",
                  "numbers, for example '", as.character(d[[age_col]][bad][1]), "'. Remove commas, and convert ",
                  "dates to age in days before uploading."))
  aliases <- aliases[!is.na(aliases) & nzchar(aliases)]
  dup <- aliases[duplicated(aliases) | duplicated(aliases, fromLast = TRUE)]
  if (length(dup)) {
    what <- paste(names(dup), collapse = " and ")
    return(if (format == "semiwide")
      paste0("The same column is mapped to ", what, ". Each measurement type needs its own column.")
    else paste0("The same parameter value is entered for ", what, ". Each measurement type needs its own value."))
  }
  NULL
}

# Note when one subject's Visit ID covers more than one age (those rows are counted as one visit); NULL if none.
visit_id_span_note <- function(d) {
  spans <- d %>% filter(!is.na(visit_id), is.finite(agedays)) %>% distinct(subjid, visit_id, agedays) %>%
    count(subjid, visit_id) %>% filter(n > 1)
  if (!nrow(spans)) return(NULL)
  ex <- spans[1, ]
  ages <- sort(unique(d$agedays[d$subjid == ex$subjid & d$visit_id == ex$visit_id & is.finite(d$agedays)]))
  paste0("In ", comma(n_distinct(spans$subjid)), " subject(s), one Visit ID covers more than one age (for example, ",
         "subject ", ex$subjid, ", visit ID '", ex$visit_id, "' at ages ", paste(ages, collapse = ", "),
         " days). Each of these is counted as one visit. If that is not intended, check the Visit ID column on Tab 2.")
}



ui <- fluidPage(
  
  tags$head(
    tags$style(HTML("

      body {
        background-color: #fbfbfc;
      }

      /* Sidebar panel */
      .well {
        background-color: rgba(163, 90, 189, 0.035);
        border: 1px solid rgba(163, 90, 189, 0.08);
        border-radius: 10px;
        box-shadow: none;
      }

      /* Section headers */
      h4 {
        color: #4d4d4d;
        font-weight: 600;
      }

      /* Very gentle dividers */
      hr {
        border-top: 1px solid rgba(163, 90, 189, 0.08);
        margin-top: 12px;
        margin-bottom: 12px;
      }

      /* Tabs */
      .nav-tabs {
        border-bottom: 1px solid rgba(163, 90, 189, 0.08);
      }

      .nav-tabs > li > a {
        color: #666666;
      }

      /* Each tab has its own growthcleanr color (orange, navy, green as on growthcleanr.org): tinted background + colored text; the active tab is stronger. Tab 1 text uses a darker orange (#A8470F) for readable contrast; its tint uses #F1772F */
      .nav-tabs > li > a { font-weight: 600; }
      .nav-tabs > li:nth-child(1) > a { color: #A8470F; background-color: rgba(241, 119, 47, 0.06); }
      .nav-tabs > li:nth-child(2) > a { color: #2D5DA0; background-color: rgba(45, 93, 160, 0.06); }
      .nav-tabs > li:nth-child(3) > a { color: #197D45; background-color: rgba(25, 125, 69, 0.06); }
      .nav-tabs > li:nth-child(1) > a:hover { background-color: rgba(241, 119, 47, 0.12); }
      .nav-tabs > li:nth-child(2) > a:hover { background-color: rgba(45, 93, 160, 0.12); }
      .nav-tabs > li:nth-child(3) > a:hover { background-color: rgba(25, 125, 69, 0.12); }
      .nav-tabs > li:nth-child(1).active > a,
      .nav-tabs > li:nth-child(1).active > a:hover,
      .nav-tabs > li:nth-child(1).active > a:focus { color: #A8470F; background-color: rgba(241, 119, 47, 0.18); border-color: rgba(241, 119, 47, 0.35); }
      .nav-tabs > li:nth-child(2).active > a,
      .nav-tabs > li:nth-child(2).active > a:hover,
      .nav-tabs > li:nth-child(2).active > a:focus { color: #2D5DA0; background-color: rgba(45, 93, 160, 0.18); border-color: rgba(45, 93, 160, 0.35); }
      .nav-tabs > li:nth-child(3).active > a,
      .nav-tabs > li:nth-child(3).active > a:hover,
      .nav-tabs > li:nth-child(3).active > a:focus { color: #197D45; background-color: rgba(25, 125, 69, 0.18); border-color: rgba(25, 125, 69, 0.35); }

      /* Tab 1: space between Getting started sections; tab-colored lead lines for steps 1 and 2 */
      .getting-started > li { margin-bottom: 14px; }
      .lead-tab2 { color: #2D5DA0; font-weight: 700; }
      .lead-tab3 { color: #197D45; font-weight: 700; }

      /* Tab 1: partial-width divider between Further information sections */
      hr.section-divider { width: 40%; margin: 18px 0 14px 0; border-top: 1px solid #d6d6d6; }

      /* Tab 3: note next to the Apply button */
      .apply-hint { margin: 0 8px 0 6px; font-size: 0.9em; color: #197D45; font-style: italic; }

      /* Step headings on Tab 2 */
      .step-heading { color: #0072B2; font-weight: 700; }

      /* Compact age display settings */
      .compact-settings .form-group { margin-bottom: 6px; }
      .compact-settings .radio-inline { margin-right: 6px; }

      /* Apply Mapping */
      #apply_mapping {
        background-color: rgba(46, 169, 97, 0.08);
        border-color: rgba(46, 169, 97, 0.18);
        color: #2EA961;
      }

      #apply_mapping:hover {
        background-color: rgba(46, 169, 97, 0.14);
        border-color: rgba(46, 169, 97, 0.25);
        color: #2EA961;
      }

      /* Apply all settings below */
      #apply_filters {
        background-color: rgba(46, 169, 97, 0.08);
        border-color: rgba(46, 169, 97, 0.18);
        color: #2EA961;
      }

      #apply_filters:hover {
        background-color: rgba(46, 169, 97, 0.14);
        border-color: rgba(46, 169, 97, 0.25);
        color: #2EA961;
      }

      /* Rejected Apply (shown under the Apply/Reset buttons) */
      .apply-status {
        margin-top: 10px;
        padding: 8px 10px;
        border-radius: 6px;
        background-color: rgba(213, 94, 0, 0.08);
        color: #A04400;
      }

      /* Reset */
      #reset_all {
        background-color: rgba(241, 119, 47, 0.08);
        border-color: rgba(241, 119, 47, 0.18);
        color: #F1772F;
      }

      #reset_all:hover {
        background-color: rgba(241, 119, 47, 0.14);
        border-color: rgba(241, 119, 47, 0.25);
        color: #F1772F;
      }

      /* Add buttons */
      #add_filter,
      #add_stratifier {
        background-color: rgba(163, 90, 189, 0.06);
        border-color: rgba(163, 90, 189, 0.12);
        color: #77607e;
      }

      #add_filter:hover,
      #add_stratifier:hover {
        background-color: rgba(163, 90, 189, 0.10);
      }

      /* Next-step pointer at the bottom of a step; colored like the tab it points to */
      .next-step {
        margin-top: 15px;
        font-weight: 600;
      }
      .next-step-tab2 { color: #2D5DA0; }
      .next-step-tab3 { color: #197D45; }

      /* Numbered steps in the Tab 3 sidebar (hover for details) */
      .sidebar-step {
        font-weight: 700;
        margin: 12px 0 6px 0;
        cursor: help;
        text-decoration: underline dotted;
        text-underline-offset: 3px;
      }

      .sidebar-indent {
        border-left: 3px solid rgba(163, 90, 189, 0.15);
        padding-left: 10px;
        margin-bottom: 8px;
      }

      /* Slightly soften all inputs */
      .form-control {
        border-color: rgba(163, 90, 189, 0.10);
      }

      .form-control:focus {
        border-color: rgba(163, 90, 189, 0.30);
        box-shadow: 0 0 3px rgba(163, 90, 189, 0.10);
      }

      /* Radio and checkbox label hover */
      .radio:hover,
      .checkbox:hover {
        background-color: rgba(163, 90, 189, 0.02);
        border-radius: 4px;
      }

    "))
  ),
  
  
  titlePanel("Growth Data Availability Explorer"),

  tabsetPanel(
    id = "main_tabs",

    # =============== TAB 1: Instructions ===============
    tabPanel(
      "1. Instructions",
      value = "start",

      br(),

      h3("Getting started"),
      p("See further details for each step in the 'Further information' section below."),
      tags$ol(class = "getting-started",
        tags$li(span(class = "lead-tab2", "After reading the instructions, switch to Tab 2 (Load & map data)."),
          tags$ol(type = "a",
            tags$li("Upload a .csv file (or load the demo dataset)."),
            tags$li("Select your data format: long (one row per measurement) or semi-wide (one row per visit)."),
            tags$li("Map your data to the required data elements.")
          )),
        tags$li(span(class = "lead-tab3", "Switch to Tab 3 (Explore availability)."),
          tags$ol(type = "a",
            tags$li("Select which measurement types a counted visit is required to have."),
            tags$li("Adjust age display settings."),
            tags$li("If desired, set filters and stratifiers (see #3 and #4 for more details)."),
            tags$li("Click 'Apply all settings below', and view the histogram and table.")
          )),
        tags$li("Selecting filters",
          tags$ol(type = "a",
            tags$li("Add all filters you may want to combine. Each filter will be assigned a letter."),
            tags$li("In the filter expression box, use a Boolean expression (with AND, OR, NOT, and parentheses) to assign your desired filter combination. Changes take effect when you click 'Apply all settings below'.")
          )),
        tags$li("Selecting stratifiers",
          tags$ol(type = "a",
            tags$li("You can select one primary stratifier. In the histogram, stratification will be shown as stacked bars."),
            tags$li("You can select two additional (secondary) stratifiers. These stratifications will not show in the histogram or main table. Cross-stratified results will show in the multi-stratified table.")
          )),
        tags$li("Viewing information",
          tags$ol(type = "a",
            tags$li("The histogram shows the number of visits within a given age range that have every required measurement type and meet filter criteria."),
            tags$li("The Visit Availability Summary table shows summary statistics for visits that meet measurement and filter criteria, stratified by the primary stratifier."),
            tags$li("The multi-stratified table shows summary statistics for visits that meet measurement and filter criteria, cross-tabulated by all combinations of the primary and secondary stratifiers."),
            tags$li("The Overall visits per patient table shows the number (%) of participants with at least 1, 2, 3, 4 and 5 visits that meet measurement and filter criteria. Percentages are out of participants with at least one such visit. It is not stratified.")
          )),
        tags$li("Exporting results",
          tags$ol(type = "a",
            tags$li("'Export Histogram' saves the histogram as a PNG or JPEG file. The figure shows the primary stratifier in its title and legend, and a caption lists the required measurement types, the filter expression and the filter definitions."),
            tags$li("'Export Summary Table' saves an Excel file with sheets for Visit Summary, Visits per Patient and Multi-Stratified, plus a Metadata sheet. The Metadata sheet lists the filename, filter expression, filter definitions, primary and secondary stratifiers, and required measurement types.")
          ))
      ),
      div(class = "next-step next-step-tab2", "Next: click on Tab 2 above."),

      hr(),

      h3("Further information"),

      h4("Visits"),
      p("By default, visit age is used as an identifier of a single visit, so there is a maximum of one visit per day. (Note: fractional ages such as 400.25 and 400.75 are considered the same day.) A visit can have multiple measurements for a given measurement type. If a visit ID is specified, multiple visits per day can be counted. A visit is counted only if it has every measurement type checked under 'Required to have'. Blank, N/A, zero and negative measurements are not counted."),

      hr(class = "section-divider"),
      h4("Filters"),
      p("To apply filters, you must first enter and configure each desired filter. Entered filters will receive a letter. A filter is enabled unless its type is set to 'Disable filter'. By default, all enabled filters will be combined with AND. You can modify this in the expression box using Boolean combinations with AND, OR, NOT, and parentheses. NOT is applied before AND, and AND before OR. An explicit expression must refer to enabled filters only; filters it leaves out are not used."),
      p("Range filters include both endpoints. Missing values do not satisfy a range or categorical filter. To also keep rows where the variable is missing, add a Missing Only filter on the same variable and combine the two with OR (for example, A OR B). This works for both range and categorical filters. NOT reverses the filter result, so NOT keeps rows where that filter's variable is missing, unless another filter joined by AND excludes them."),
      p("Filtering on a weight, height, or a head circumference requires a special filter to avoid interfering with the required measurement type evaluation. To filter on a measurement value, use the wt_filter, ht_filter or hc_filter column that the app adds. For example, wt_filter from 0 to 10 keeps weights from 0 to 10 kg, and keeps a visit's heights and head circumferences if that visit has at least one weight from 0 to 10 kg. Weights outside the range are dropped. These columns cannot be used as stratifiers."),
      tags$b("Example 1"),
      p("Girls under 5 years: filter A = age_years from 0 to 5; filter B = sex, value 1. Leave the expression blank (A AND B)."),
      tags$b("Example 2"),
      p("Children under 5 years with a chronic condition, counting only measurements marked Include, at visits that are not acute. Filter A = age_years from 0 to 5; filter B = chronic_condition, value yes; filter C = bin_exclude, value Include; filter D = visit_type, value acute. Expression: A AND B AND C AND NOT D. NOT D also keeps rows where visit_type is missing."),

      hr(class = "section-divider"),
      h4("Stratifiers"),
      p("The primary stratifier splits the histogram and the availability summary. Secondary stratifiers (up to 2) affect only the multi-stratified table. Use categorical/binary for discrete groups, including two-level variables. A continuous stratifier needs a cutpoint. The histogram can show up to 8 groups. Stratifiers should have one value per visit; if a value differs within a visit, the value from the visit's first row in the file is used."),

      hr(class = "section-divider"),
      h4("Preparing a CSV file"),
      p("For help getting your data into CSV format, see ",
        tags$a(href = "https://growthcleanr.org/articles/csv-format.html", target = "_blank",
               "How to get your data into CSV format and back out again"),
        " on the growthcleanr website.")
    ),

    # =============== TAB 2: Load & map data ===============
    tabPanel(
      "2. Load & map data",
      value = "map",

      br(),

      h4(class = "step-heading", "First, load your data"),

      fileInput(
        "csv_file",
        "Choose .CSV File",
        accept = ".csv"
      ),
      div(class = "apply-status", style = "margin-top: -6px; margin-bottom: 12px;",
          tags$b("Do not upload real patient data."),
          " This is a test version for co-authors; use the demo data or synthetic data only."),

      p("Or load synthetic demo data:"),
      fluidRow(
        column(4, selectInput(
          "demo_choice",
          NULL,
          choices = c(
            "Long format demo" = "long",
            "Semi-wide format demo" = "semiwide"
          )
        )),
        column(4, actionButton("use_demo", "Load demo data"))
      ),

      textOutput("file_summary"),

      hr(),

      h4(class = "step-heading", "Next, select your data format"),

      radioButtons(
        "data_format",
        NULL,
        choices = c(
          "Long (one row per measurement)" = "long",
          "Semi-wide (one row per visit)" = "semiwide"
        ),
        selected = NULL
      ),

      hr(),

      h4(class = "step-heading", "Then, map your column names"),
      p("For each data element, indicate the appropriate column or parameter name (Visit ID is optional)."),

      selectInput(
        "id_col",
        "Subject ID",
        choices = NULL
      ),

      radioButtons(
        "time_label",
        "Time variable is",
        choices = c("Age" = "age", "Time from event" = "event"),
        selected = "age",
        inline = TRUE
      ),

      selectInput(
        "age_col",
        "Visit Age (Days)",
        choices = NULL
      ),

      selectInput(
        "visit_id_col",
        "Visit ID variable (optional)",
        choices = NULL
      ),
      helpText("Without a visit ID, there is at most one visit per subject per day. See Tab 1 (Visits)."),

      conditionalPanel(
        "input.data_format == 'long'",

        selectInput(
          "param_col",
          "Parameter Column",
          choices = NULL
        ),

        selectInput(
          "measurement_col",
          "Measurement Column",
          choices = NULL
        ),

        textInput(
          "weight_alias",
          "Weight Parameter Value",
          value = "WEIGHTKG"
        ),

        textInput(
          "height_alias",
          "Height Parameter Value",
          value = "HEIGHTCM"
        ),

        textInput(
          "head_alias",
          "Head Circumference Parameter Value",
          value = "HEADCM"
        )
      ),

      conditionalPanel(
        "input.data_format == 'semiwide'",

        selectInput(
          "weight_col",
          "Weight Column",
          choices = NULL
        ),

        selectInput(
          "height_col",
          "Height Column",
          choices = NULL
        ),

        selectInput(
          "head_col",
          "Head Circumference Column",
          choices = NULL
        )
      ),

      hr(),

      h4(class = "step-heading", "Then, preview your data and click Apply Mapping"),

      helpText("First 10 rows. Mapped columns come first, labeled with their role; the rest follow."),
      DTOutput("raw_preview"),
      div(style = "margin: 8px 0 12px 0;", textOutput("recognized_rows")),

      actionButton(
        "apply_mapping",
        "Apply Mapping",
        class = "btn-primary"
      ),
      div(class = "next-step next-step-tab3", "After mapping is applied, Tab 3 opens automatically.")
    ),

    # =============== TAB 3: Explore availability ===============
    tabPanel(
      "3. Explore availability",
      value = "explore",

      br(),

      sidebarLayout(

        sidebarPanel(

          actionButton(
            "apply_filters",
            "Apply all settings below",
            class = "btn-primary"
          ),
          span(class = "apply-hint", "Click after any changes"),

          actionButton(
            "reset_all",
            "Reset Filters & Stratifiers",
            class = "btn-warning"
          ),

          uiOutput("apply_status"),

          hr(),

          h4("Measurement Types"),

          checkboxGroupInput(
            "histogram_params",
            "Required to have:",
            choices = c(
              "Weight" = "WEIGHTKG",
              "Height" = "HEIGHTCM",
              "Head Circumference" = "HEADCM"
            ),
            selected = c("WEIGHTKG", "HEIGHTCM")
          ),

          hr(),

          h4("Display Settings for Age/Time to Event"),

          div(
            class = "compact-settings",
            radioButtons(
              "age_axis_unit",
              "Units",
              choices = c(
                "Days" = "days",
                "Months" = "months",
                "Years" = "years"
              ),
              selected = "years",
              inline = TRUE
            ),
            fluidRow(
              column(6, numericInput(
                "hist_binwidth",
                "Bar width",
                value = 1,
                min = 0.001
              )),
              column(6, numericInput(
                "x_axis_frequency",
                "Axis label spacing",
                value = 5,
                min = 0.001
              ))
            )
          ),

          hr(),

          h4("Filters (optional)"),

          helpText(
            "Hover over each step's title for help. See Tab 1 (Filters) for details and examples."
          ),

          div(
            class = "sidebar-step", title = "Click 'Add Filter' once for each filter. For each one, choose a variable and a filter type (Categorical/Binary, Continuous, Not Missing, Missing Only), then the values to keep. Filters are lettered A, B, C... in the order they are added.",
            "1. Add all filters you may want to use"
          ),

          div(
            class = "sidebar-indent",
            actionButton(
              "add_filter",
              "Add Filter"
            ),
            uiOutput("dynamic_filters")
          ),

          div(
            class = "sidebar-step", title = "Type filter letters and operators separated by spaces, for example A AND (B OR C). Upper or lower case both work; the buttons insert the same text.",
            "2. Type the filter expression in the box (or use the buttons)"
          ),

          div(
            class = "sidebar-indent",
            textInput("boolean_expression", "Filter expression (blank = all filters joined by AND)", placeholder = "A AND (B OR NOT C)"),
            uiOutput("boolean_buttons"),
            div(style = "margin-top: 6px;", tags$b("Applied expression: "), textOutput("filter_expression", inline = TRUE))
          ),

          hr(),

          h4("Primary Stratifier"),

          uiOutput("dynamic_stratifiers"),

          br(),

          hr(),

          h4("Secondary Stratifiers"),

          helpText(
            "Select up to 2 secondary stratifiers for the multi-stratified table only."
          ),

          uiOutput("multi_strat_controls")
        ),

        mainPanel(

          plotOutput(
            "stratified_histogram",
            height = "450px"
          ),

          hr(),

          h4(textOutput("strat_table_heading", inline = TRUE)),

          DTOutput("visit_summary_stratified"),

          br(),

          h4("Overall visits per patient: N(%)"),

          DTOutput("visit_count_summary"),

          hr(),

          conditionalPanel(
            "output.has_secondary_strat",
            h4(textOutput("multi_table_heading", inline = TRUE)),
            DTOutput("multi_strat_summary"),
            hr()
          ),

          h4("Applied Metadata"),
          uiOutput("applied_metadata"),
          hr(),
          h4("Export"),

          radioButtons(
            "plot_format",
            "Figure Format",
            choices = c(
              "PNG" = "png",
              "JPEG" = "jpeg"
            ),
            selected = "png",
            inline = TRUE
          ),

          downloadButton(
            "download_strat_plot",
            "Export Histogram"
          ),

          downloadButton(
            "download_strat_table",
            "Export Summary Table"
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {
  
  hist_mode <- "visits"
  
  
  table_stratifiers <- reactiveVal(list())
  applied_table_stratifiers <- reactiveVal(list())
  
  stratifier <- reactiveVal(NULL)
  
  applied_stratifier <- reactiveVal(NULL)
  
  filter_count <- reactiveVal(0)
  filter_ui_state <- new.env()  # column + type each filter's shown values belong to (not reactive)
  apply_error <- reactiveVal(NULL)  # why the last Apply was rejected; NULL after a successful Apply (ADV-18)
  output$apply_status <- renderUI({
    msg <- apply_error()
    if (is.null(msg)) return(NULL)
    div(class = "apply-status", tags$b("Settings not applied: "), msg,
        " Results below are from the last successful Apply.")
  })
  
  applied_filters <- reactiveVal(NULL)
  applied_tree <- reactiveVal(NULL)
  mapped_filename <- reactiveVal(NULL)
  
  applied_presentation <- reactiveVal(
    list(
      params = c("WEIGHTKG", "HEIGHTCM"),
      # histogram_mode = "visits",
      age_axis_unit = "years",
      hist_binwidth = 1,
      x_axis_frequency = 5
    )
  )
  
  
  # Data comes from an upload or from the bundled synthetic demo files
  data_source <- reactiveVal(NULL)

  observeEvent(input$csv_file, {
    data_source(list(path = input$csv_file$datapath, name = input$csv_file$name))
  })

  observeEvent(input$use_demo, {
    path <- c(long = "data/demo_long.csv",
              semiwide = "data/demo_semiwide.csv")[[input$demo_choice]]
    data_source(list(path = path, name = basename(path)))
  })

  dat <- reactive({

    req(data_source())

    # Blank text cells are read as missing, like NA
    data.table::fread(
      data_source()$path,
      na.strings = c("", "NA")
    )

  })

  # Columns currently picked in the mapping dropdowns, named by role (updates live, before Apply Mapping)
  mapped_roles <- reactive({
    roles <- c("Subject ID" = input$id_col %||% "",
               setNames(input$age_col %||% "", paste0(time_label(), " (days)")),
               "Visit ID" = input$visit_id_col %||% "")
    if (identical(input$data_format, "semiwide")) {
      roles <- c(roles, "Weight" = input$weight_col %||% "", "Height" = input$height_col %||% "",
                 "Head circumference" = input$head_col %||% "")
    } else {
      roles <- c(roles, "Parameter" = input$param_col %||% "", "Measurement" = input$measurement_col %||% "")
    }
    roles <- roles[roles != "" & roles %in% names(dat())]
    roles[!duplicated(roles)]
  })

  output$raw_preview <- renderDT({
    d <- as.data.frame(head(dat(), 10))
    roles <- mapped_roles()
    d <- d[, c(unname(roles), setdiff(names(d), roles)), drop = FALSE]
    headers <- names(d)
    headers[seq_along(roles)] <- paste0(names(roles), ": ", roles)
    datatable(
      d,
      colnames = headers,
      rownames = FALSE,
      options = list(dom = "t", scrollX = TRUE, ordering = FALSE)
    )
  })

  # One-line check that the parameter values or measurement columns are recognized (whole file, not just the preview)
  output$recognized_rows <- renderText({
    d <- dat()
    fmt <- function(x) format(x, big.mark = ",")
    # Measurement values that are not numbers (e.g. "5,1", "5.1 kg") are not counted; say how many (ADV-03)
    unreadable_msg <- function(n) if (n > 0) paste0(" ", fmt(n), " measurement values could not be read as ",
      "numbers and will not be counted. Measurements must be numbers. Make sure to use a period for decimals ",
      "and remove units or other text.") else ""
    if (identical(input$data_format, "semiwide")) {
      cols <- c(input$weight_col, input$height_col, input$head_col)
      cols <- cols[!is.na(cols) & nzchar(cols) & cols %in% names(d)]
      n_pos <- function(col) if (is.null(col) || col == "" || !col %in% names(d)) 0L else
        sum(suppressWarnings(as.numeric(d[[col]])) > 0, na.rm = TRUE)
      n_bad <- sum(vapply(cols, function(col) sum(unreadable_numbers(d[[col]])), numeric(1)))
      paste0("Values recognized: weight ", fmt(n_pos(input$weight_col)),
             ", height ", fmt(n_pos(input$height_col)),
             ", head circumference ", fmt(n_pos(input$head_col)), ".", unreadable_msg(n_bad))
    } else {
      req(input$param_col, input$param_col %in% names(d))
      p <- as.character(d[[input$param_col]])
      n_w <- sum(p == input$weight_alias, na.rm = TRUE)
      n_h <- sum(p == input$height_alias, na.rm = TRUE)
      n_hc <- sum(p == input$head_alias, na.rm = TRUE)
      is_meas <- !is.na(p) & p %in% c(input$weight_alias, input$height_alias, input$head_alias)
      n_bad <- if (isTRUE(input$measurement_col %in% names(d)))
        sum(unreadable_numbers(d[[input$measurement_col]]) & is_meas) else 0
      paste0("Rows recognized: weight ", fmt(n_w), ", height ", fmt(n_h),
             ", head circumference ", fmt(n_hc), ", other ", fmt(length(p) - n_w - n_h - n_hc), ".",
             unreadable_msg(n_bad))
    }
  })
  
  observeEvent(input$reset_all, {

    filter_count(0)
    rm(list = ls(filter_ui_state), envir = filter_ui_state)
    apply_error(NULL)
    applied_filters(NULL)
    applied_tree(NULL)
    updateTextInput(session, "boolean_expression", value = "")
    
    stratifier(NULL)
    applied_stratifier(NULL)

    table_stratifiers(list())
    applied_table_stratifiers(list())

  })
  
  
  
  strat_data <- reactive({
    
    mapped <- analysis_dat()
    
    if (!is.null(mapped)) {
      mapped
    } else {
      dat()
    }
    
  })
  
  active_stratifier <- reactive({
    
    settings <- applied_stratifier()
    
    if (is.null(settings)) {
      return(NULL)
    }
    
    settings$col
    
  })
  
  
  observeEvent(input$add_table_stratifier, {
    
    current <- table_stratifiers()
    
    if (length(current) >= 2)
      return()
    
    d <- analysis_dat()
    
    default_col <- names(d)[1]
    
    current[[length(current) + 1]] <- list(
      col = default_col,
      type = if (is.numeric(d[[default_col]]))
        "continuous"
      else
        "categorical",
      cutpoint = if (is.numeric(d[[default_col]]))
        median(d[[default_col]], na.rm = TRUE)
      else
        NULL,
      levels = NULL
    )
    
    table_stratifiers(current)
    
  })
  
  output$multi_strat_controls <- renderUI({
    
    
    
    req(analysis_dat())
    
    current <- table_stratifiers()
    
    tagList(

      actionButton(
        "add_table_stratifier",
        "Add Stratifier"
      ),
      
      actionButton(
        "reset_table_stratifiers",
        "Reset Additional Stratifiers"
      ),
      
      
      lapply(seq_along(current), function(i) {
        
        strat <- current[[i]]
        
        tagList(
          
          selectInput(
            paste0("table_strat_", i),
            paste0("Stratifier ", i),
            choices = setdiff(names(analysis_dat()), names(measure_filter_cols)),
            selected = isolate(strat$col)
          ),
          
          selectInput(
            paste0("table_strat_type_", i),
            "Type",
            choices = c(
              "Categorical / binary" = "categorical",
              "Continuous" = "continuous"
            ),
            selected = isolate(strat$type)
          ),
          
          uiOutput(
            paste0("table_strat_options_", i)
          ),
          
          hr()
          
        )
        
      })
      
    )
    
  })
  
  
  observeEvent(
    {
      lapply(seq_along(table_stratifiers()), function(i) {
        list(
          col = input[[paste0("table_strat_", i)]],
          type = input[[paste0("table_strat_type_", i)]],
          cutpoint = input[[paste0("table_strat_cut_", i)]]
        )
      })
    },
    {
      current <- isolate(table_stratifiers())
      updated <- current
      
      for (i in seq_along(current)) {
        
        if (!is.null(input[[paste0("table_strat_", i)]])) {
          updated[[i]]$col <-
            input[[paste0("table_strat_", i)]]
        }
        
        if (!is.null(input[[paste0("table_strat_type_", i)]])) {
          updated[[i]]$type <-
            input[[paste0("table_strat_type_", i)]]
        }
        
        if (!is.null(input[[paste0("table_strat_cut_", i)]])) {
          updated[[i]]$cutpoint <-
            input[[paste0("table_strat_cut_", i)]]
        }
      }
      
      table_stratifiers(updated)
    },
    ignoreInit = TRUE
  )
  
  
  
  observe({
    
    req(analysis_dat())
    
    current <- table_stratifiers()
    
    for (i in seq_along(current)) {
      
      local({
        
        my_i <- i
        
        output[[paste0("table_strat_options_", my_i)]] <- renderUI({
          
          d <- analysis_dat()

          # Stop quietly if this stratifier was removed by a reset
          req(my_i <= length(table_stratifiers()))

          colname <- input[[paste0("table_strat_", my_i)]]
          
          req(colname)
          
          x <- d[[colname]]
          
          type <- input[[paste0("table_strat_type_", my_i)]]
          
          if (type == "continuous") {
            
            numericInput(
              paste0("table_strat_cut_", my_i),
              "Cutpoint (\u2265)",
              value = table_stratifiers()[[my_i]]$cutpoint %||%
                median(x, na.rm = TRUE)
            )
            
          } else {
            
            levs <- sort(
              unique(
                as.character(
                  x[!is.na(x)]
                )
              )
            )
            
            if (length(levs) > 20) {
              
              return(
                helpText(
                  paste0(
                    "Variable has ",
                    length(levs),
                    " levels. Use continuous mode."
                  )
                )
              )
              
            }

            # No level checkboxes: secondary strata split the shared cohort and never exclude visits (decided 2026-12-08)
            NULL

          }
          
        })
        
      })
      
    }
    
  })
  
  
  multi_stratified_table <- reactive({
    d <- visit_records()
    primary <- active_stratifier()
    specs <- applied_table_stratifiers()
    cols <- character()
    if (!is.null(primary)) {
      d[[primary]] <- d$.strat_group
      cols <- primary
    }
    for (spec in specs) {
      col <- spec$col
      if (col %in% cols || !col %in% names(d)) next
      x <- d[[col]]
      if (spec$type == "continuous") {
        validate(need(is.numeric(x), paste0(col, " must be numeric for continuous stratification.")))
        cut <- suppressWarnings(as.numeric(spec$cutpoint))
        validate(need(length(cut) == 1 && is.finite(cut),
                      paste0("A valid cutpoint is required for ", col)))
        x <- ifelse(is.na(x), NA_character_,
                    ifelse(x < cut, paste0("< ", cut), paste0("\u2265 ", cut)))
      } else {
        validate(need(n_distinct(x, na.rm = TRUE) <= 20,
                      paste0(col, " has more than 20 levels.")))
      }
      # Table-only strata partition the shared cohort; they do not exclude visits.
      d[[col]] <- ifelse(is.na(x), "Missing", as.character(x))
      cols <- c(cols, col)
    }
    if (!length(cols)) return(NULL)
    overall <- summary_for_visits(d)
    overall[cols] <- "Overall"
    groups <- d %>% group_by(across(all_of(cols))) %>% group_split()
    rows <- lapply(groups, function(ds) {
      bind_cols(ds[1, cols, drop = FALSE], summary_for_visits(ds))
    })
    rows <- bind_rows(rows)
    # Same stratum order as the primary table: numeric, "< x" before "≥ x", Missing last.
    ord <- do.call(order, lapply(cols, function(cl) {
      v <- as.character(rows[[cl]])
      match(v, order_strata(v))
    }))
    bind_rows(overall, rows[ord, , drop = FALSE]) %>% relocate(all_of(cols), .before = 1)
  })
  
  output$multi_strat_summary <- renderDT({
    
    req(multi_stratified_table())
    
    datatable(
      multi_stratified_table(),
      rownames = FALSE,
      options = list(
        pageLength = 100,
        scrollX = TRUE,
        dom = "t"
      )
    )
    
  })
  observeEvent(input$add_stratifier, {
    
    d <- strat_data()
    
    req(d)
    req(ncol(d) > 0)
    
    cols <- names(d)
    
    non_id_cols <- cols[
      !grepl(
        "^(subjid|subject|subject_id)$",
        cols,
        ignore.case = TRUE
      )
    ]
    
    default_col <- if (length(non_id_cols) > 0) {
      non_id_cols[1]
    } else {
      cols[1]
    }
    
    stratifier(list(
      col = default_col,
      type = if (is.numeric(d[[default_col]]))
        "continuous"
      else
        "categorical"
    ))
    
  })
  
  
  # Remove stratifier
  observeEvent(input$remove_stratifier, {
    
    stratifier(NULL)
    
  })
  
  observeEvent(input$reset_table_stratifiers, {
    table_stratifiers(list())
  })
  
  # Update selected column
  observeEvent(input$strat_col, {
    
    settings <- isolate(stratifier())
    
    req(settings)
    req(input$strat_col)
    
    settings$col <- input$strat_col
    
    stratifier(settings)
    
  })
  
  
  # Update selected type
  observeEvent(input$strat_type, {
    
    settings <- isolate(stratifier())
    
    req(settings)
    req(input$strat_type)
    
    settings$type <- input$strat_type
    
    stratifier(settings)
    
  })
  
  
  # Determine whether pending stratifier is continuous
  is_continuous_strat <- reactive({
    
    settings <- stratifier()
    
    if (is.null(settings)) {
      return(FALSE)
    }
    
    settings$type == "continuous"
    
  })
  
  
  # Dynamic stratifier controls
  output$dynamic_stratifiers <- renderUI({
    
    settings <- stratifier()
    
    if (is.null(settings)) {
      
      return(
        actionButton(
          "add_stratifier",
          "Add Stratifier"
        )
      )
      
    }
    
    d <- strat_data()
    
    req(d)
    
    tagList(
      
      selectInput(
        "strat_col",
        "Stratifier",
        choices = setdiff(names(d), names(measure_filter_cols)),
        selected = settings$col
      ),
      
      selectInput(
        "strat_type",
        "Type",
        choices = c(
          # "Auto" = "auto",
          "Categorical / binary" = "categorical",
          "Continuous" = "continuous"
        ),
        selected = settings$type
      ),
      
      uiOutput("stratifier_options"),
      
      actionButton(
        "remove_stratifier",
        "Remove Stratifier"
      )
      
    )
    
  })
  
  
  # Dynamic stratifier options
  output$stratifier_options <- renderUI({
    
    settings <- stratifier()
    
    req(settings)
    
    d <- strat_data()
    
    req(d)
    req(settings$col %in% names(d))
    
    x <- d[[settings$col]]
    
    # Continuous variables require a cutpoint
    if (is_continuous_strat()) {
      
      tagList(
        
        helpText("A finite numeric cutpoint is required. Groups are below (<) and at or above (\u2265) the cutpoint. Use categorical/binary for discrete or binary variables."),
        
        numericInput(
          "strat_cutpoint",
          "Cutpoint (\u2265)",
          value = if (all(is.na(x))) {
            0
          } else {
            median(x, na.rm = TRUE)
          }
        ),

        if (anyNA(x))
          checkboxInput("strat_include_missing", "Include Missing (no value)", value = TRUE)
        
      )
      
    } else {
      
      choices <- sort(
        unique(
          as.character(x[!is.na(x)])
        )
      )
      
      if (length(choices) > 20) {
        
        return(
          helpText(
            paste0(
              "This variable has ",
              length(choices),
              " unique values. Select a different stratifier or ",
              "treat this variable as continuous."
            )
          )
        )
        
      }
      
      if (anyNA(x)) choices <- c(choices, "Missing")

      checkboxGroupInput(
        "strat_levels",
        "Levels to include",
        choices = choices,
        selected = choices
      )
      
    }
    
  })
  
  
  
  # filter_count <- reactiveVal(0)
  # applied_filters <- reactiveVal(NULL)
  
  observeEvent(input$apply_filters, {
    
    filter_settings <- lapply(seq_len(filter_count()), function(i) {
      
      list(
        id = filter_id(i),
        col = input[[paste0("filter_col_", i)]],
        type = input[[paste0("filter_type_", i)]],
        values = input[[paste0("filter_value_", i)]],
        lower = input[[paste0("filter_lower_", i)]],
        upper = input[[paste0("filter_upper_", i)]]
      )
      
    })
    
    enabled <- Filter(function(x) !identical(x$type, "disabled"), filter_settings)
    names(enabled) <- vapply(enabled, function(x) x$id, character(1))
    tree <- tryCatch({
      for (f in enabled) {
        if (length(f$col) != 1 || !f$col %in% names(analysis_dat()) ||
            length(f$type) != 1) stop("Incomplete filter settings.")
        if (f$type == "continuous" &&
            (!is.numeric(analysis_dat()[[f$col]]) || length(f$lower) != 1 ||
             length(f$upper) != 1 || !is.finite(f$lower) || !is.finite(f$upper) ||
             f$lower > f$upper)) stop(paste("Invalid range in filter", f$id))
        if (f$type == "cat") {
          n_lev <- length(unique(na.omit(as.character(analysis_dat()[[f$col]]))))
          if (n_lev > 20) stop(paste0("Filter ", f$id, ": '", f$col, "' has ", comma(n_lev), " values, too many ",
                                      "for a categorical filter. Choose Continuous, or another variable."))
          if (!length(f$values)) stop(paste0("Filter ", f$id, " has no values ticked, so it would keep no rows. ",
                                             "Tick at least one value, or choose another filter type."))
        }
      }
      positive <- function(v) length(v) == 1 && is.numeric(v) && is.finite(v) && v > 0
      if (!positive(input$hist_binwidth)) stop("Bar width must be a number greater than 0.")
      if (!positive(input$x_axis_frequency)) stop("Axis label spacing must be a number greater than 0.")
      s <- stratifier()
      if (!is.null(s) && !is_continuous_strat() && s$col %in% names(strat_data())) {
        n_lev <- length(unique(na.omit(as.character(strat_data()[[s$col]]))))
        if (n_lev > 20) stop(paste0("Primary stratifier '", s$col, "' has ", comma(n_lev), " values; a categorical ",
                                    "stratifier can have up to 20. Choose Continuous with a cutpoint, or another variable."))
      }
      parse_boolean(input$boolean_expression %||% "", names(enabled))
    }, error = function(e) e)
    if (inherits(tree, "error")) {
      apply_error(conditionMessage(tree))
      showNotification(conditionMessage(tree), type = "error")
      return()
    }
    apply_error(NULL)
    applied_presentation(
      list(
        params = input$histogram_params,
        histogram_mode = input$histogram_mode,
        age_axis_unit = input$age_axis_unit,
        hist_binwidth = input$hist_binwidth,
        x_axis_frequency = input$x_axis_frequency
      )
    )
    applied_filters(enabled)
    applied_tree(tree)
    applied_table_stratifiers(
      isolate(table_stratifiers())
    )
    
    settings <- stratifier()
    
    if (is.null(settings)) {
      
      applied_stratifier(NULL)
      
    } else {

      # Use only ticks that belong to the current column; ticks left over from an earlier column are ignored (ADV-19)
      strat_levels <- input$strat_levels
      if (!is_continuous_strat()) {
        x <- strat_data()[[settings$col]]
        strat_levels <- intersect(strat_levels, c(unique(as.character(x[!is.na(x)])), if (anyNA(x)) "Missing"))
        if (!length(strat_levels)) strat_levels <- NULL
      }

      applied_stratifier(list(

        col = settings$col,
        
        type = settings$type,
        
        continuous = is_continuous_strat(),
        
        use_cutpoint = is_continuous_strat(),
        
        cutpoint = input$strat_cutpoint,
        
        levels = strat_levels,

        # Missing is offered (as a level, or the continuous checkbox) only when the stratifier has missing values
        include_missing = if (is_continuous_strat()) input$strat_include_missing %||% TRUE
                          else is.null(strat_levels) || "Missing" %in% strat_levels
        
      ))
      
    }
    
    updateTabsetPanel(session, "main_tabs", selected = "explore")
  })
  
  is_applied_continuous_strat <- reactive({
    
    settings <- applied_stratifier()
    
    if (is.null(settings)) {
      return(FALSE)
    }
    
    isTRUE(settings$continuous)
    
  })
  
  
  observeEvent(input$add_filter, {
    filter_count(filter_count() + 1)
  })
  
  observe({
    
    req(analysis_dat())
    
    if (filter_count() == 0) {
      return()
    }
    
    for (i in seq_len(filter_count())) {
      
      local({
        
        my_i <- i
        
        output[[paste0("filter_value_ui_", my_i)]] <- renderUI({
          
          req(input[[paste0("filter_col_", my_i)]])
          
          colname <- input[[paste0("filter_col_", my_i)]]
          x <- analysis_dat()[[colname]]
          
          filter_type <- input[[paste0("filter_type_", my_i)]]

          # Keep the user's values only while the column and type stay the same; otherwise start from the new
          # column's defaults (ADV-14, ADV-15). Values are read with isolate() so typing does not redraw the control.
          key <- paste0("f", my_i)
          same_col <- identical(filter_ui_state[[key]], c(colname, filter_type))
          assign(key, c(colname, filter_type), envir = filter_ui_state)
          kept <- function(id) if (same_col) isolate(input[[paste0(id, my_i)]]) else NULL

          if (filter_type == "not_missing") {
            
            return(
              helpText("Keep only non-missing values.")
            )
            
          }
          if (filter_type == "disabled") {
            return(NULL)
          }
          if (filter_type == "missing") {
            
            return(
              helpText("Keep only missing values.")
            )
            
          }
          
          use_range <-
            if (filter_type == "continuous") {
              TRUE
            } else if (filter_type == "cat") {
              FALSE
            } else {
              is.numeric(x)
            }
          
          if (use_range && !is.numeric(x))
            return(helpText(paste0("'", colname, "' is not numeric, so it cannot be a continuous filter. ",
                                   "Choose Categorical/Binary, or another variable.")))

          if (use_range) {

            # Defaults rounded outward to whole numbers so the full range is still included
            rng <- range(x, na.rm = TRUE)
            rng <- c(floor(rng[1]), ceiling(rng[2]))
            
            fluidRow(
              column(
                6,
                numericInput(
                  paste0("filter_lower_", my_i),
                  "Min",
                  value = kept("filter_lower_") %||% rng[1],
                  width = "100%"
                )
              ),
              column(
                6,
                numericInput(
                  paste0("filter_upper_", my_i),
                  "Max",
                  value = kept("filter_upper_") %||% rng[2],
                  width = "100%"
                )
              )
            )
            
          } else {
            
            choices <- sort(unique(as.character(x)))
            
            if (length(choices) > 20) {
              
              return(
                helpText(
                  paste0(
                    "This variable has ",
                    length(choices),
                    " unique values. Variables with >20 levels are not available as categorical filters. ",
                    "Use a continuous filter or choose another variable."
                  )
                )
              )
              
            }
            
            checkboxGroupInput(
              paste0("filter_value_", my_i),
              label = NULL,
              choices = choices,
              selected = kept("filter_value_") %||% choices
            )
            
          }
          
        })
        
      })
      
    }
    
  })
  
  
  # "Age" or "Time from Event" in user-facing labels; internal names (agedays, age_years, ...) do not change
  time_label <- reactive(if (identical(input$time_label, "event")) "Time from Event" else "Age")

  # New units start from widths that suit them (decided 2026-12-08, ADV-22): bar width, axis label spacing
  observeEvent(input$age_axis_unit, {
    w <- switch(input$age_axis_unit, days = c(30, 365), months = c(1, 12), years = c(1, 5))
    updateNumericInput(session, "hist_binwidth", value = w[1])
    updateNumericInput(session, "x_axis_frequency", value = w[2])
  }, ignoreInit = TRUE)

  observeEvent(input$time_label, {
    updateSelectInput(session, "age_col", label = paste0(if (time_label() == "Age") "Visit Age" else "Time from Event", " (Days)"))
  }, ignoreInit = TRUE)

  analysis_dat <- eventReactive(input$apply_mapping, {
    
    req(dat())
    req(input$data_format)
    req(input$id_col)
    req(input$age_col)
    
    d <- dat()

    visit_id_source <- input$visit_id_col

    aliases <- if (input$data_format == "long")
      c(Weight = input$weight_alias, Height = input$height_alias, `Head circumference` = input$head_alias)
    else c(Weight = input$weight_col, Height = input$height_col, `Head circumference` = input$head_col)
    problem <- mapping_problem(d, input$age_col, aliases, input$data_format)
    if (!is.null(problem)) {
      showNotification(problem, type = "error", duration = NULL)
      req(FALSE)  # stop quietly: the session keeps running and nothing downstream updates
    }
    d[[input$age_col]] <- suppressWarnings(as.numeric(d[[input$age_col]]))

    # Read ID columns as text so IDs such as "007" and "7" stay different
    d <- as.data.frame(d)
    for (col in unique(c(input$id_col, visit_id_source))) {
      if (!is.null(col) && nzchar(col) && col %in% names(d)) {
        txt <- read_text_col(data_source()$path, col)
        if (length(txt) == nrow(d)) d[[col]] <- txt
      }
    }

    if (input$data_format == "long") {
      
      req(input$param_col)
      req(input$measurement_col)
      
      out <- d %>%
        mutate(
          subjid = .data[[input$id_col]],
          agedays = .data[[input$age_col]],
          param = case_when(
            as.character(.data[[input$param_col]]) == input$weight_alias ~ "WEIGHTKG",
            as.character(.data[[input$param_col]]) == input$height_alias ~ "HEIGHTCM",
            as.character(.data[[input$param_col]]) == input$head_alias ~ "HEADCM",
            TRUE ~ as.character(.data[[input$param_col]])
          ),
          measurement = suppressWarnings(as.numeric(.data[[input$measurement_col]]))
        )
      
    } else {
      
      measurement_cols <- c(
        input$weight_col,
        input$height_col,
        input$head_col
      )
      
      measurement_cols <- measurement_cols[
        !is.null(measurement_cols) &
          !is.na(measurement_cols) &
          measurement_cols != "" &
          measurement_cols %in% names(d)
      ]
      
      validate(
        need(
          length(measurement_cols) > 0,
          "Select at least one measurement column."
        )
      )
      
      out <- d %>%
        mutate(
          subjid = .data[[input$id_col]],
          agedays = .data[[input$age_col]]
        ) %>%
        select(subjid, agedays, everything()) %>%
        tidyr::pivot_longer(
          cols = all_of(measurement_cols),
          names_to = "param",
          values_to = "measurement",
          values_transform = list(measurement = ~ suppressWarnings(as.numeric(.x)))
        ) %>% 
        mutate(
          param = case_when(
            param == input$weight_col ~ "WEIGHTKG",
            param == input$height_col ~ "HEIGHTCM",
            param == input$head_col ~ "HEADCM",
            TRUE ~ as.character(param)
          )
        )
    }
    
    if (!is.null(visit_id_source) &&
        visit_id_source != "" &&
        visit_id_source %in% names(out)) {
      
      out <- out %>%
        mutate(
          visit_id = as.character(.data[[visit_id_source]])
        )
      
    } else {
      
      out <- out %>%
        mutate(
          # Without a Visit ID, a visit is a subject + whole day of age (decided 2026-12-08, ADV-09)
          visit_id = as.character(floor(agedays))
        )
    }
    
    mapped_filename(data_source()$name)
    out %>%
      mutate(
        age_days = agedays,
        age_months = agedays / 30.4375,
        age_years = agedays / 365.25
      ) %>%
      add_measure_filter_cols()
  })
  
  observeEvent(input$apply_mapping, {
    req(analysis_dat())
    showNotification("Mapping applied successfully.", type = "message")
    if (nzchar(input$visit_id_col %||% "")) {
      note <- visit_id_span_note(analysis_dat())
      if (!is.null(note)) showNotification(note, type = "warning", duration = NULL)
    }
    updateTabsetPanel(session, "main_tabs", selected = "explore")
  }, ignoreInit = TRUE)
  
  detected_format <- reactive({
    
    req(dat())
    
    cols <- toupper(names(dat()))
    
    if (all(c("PARAM", "MEASUREMENT") %in% cols)) {
      
      "long"
      
    } else if (
      any(grepl("WEIGHT|HEIGHT|HEAD", cols))
    ) {
      
      "semiwide"
      
    } else {
      
      "unknown"
      
    }
    
  })
  
  output$dynamic_filters <- renderUI({
    
    req(analysis_dat())
    
    if(filter_count() == 0)
      return(NULL)
    
    tagList(
      
      lapply(seq_len(filter_count()), function(i) {
        
        tagList(
          
          hr(),
          tags$b(paste("Filter", filter_id(i))),
          
          div(
            
            style = "margin-bottom:4px;",
            
            fluidRow(
              
              column(
                6,
                
                selectInput(
                  paste0("filter_col_", i),
                  NULL,
                  choices = names(analysis_dat()),
                  selected =
                    input[[paste0("filter_col_", i)]] %||%
                    if(
                      i == 1 &&
                      "age_years" %in% names(analysis_dat())
                    ) {
                      "age_years"
                    } else {
                      names(analysis_dat())[1]
                    },
                  width = "100%"
                )
                
              ),
              
              column(
                6,
                
                selectInput(
                  paste0("filter_type_", i),
                  NULL,
                  choices = c(
                    "Disable filter" = "disabled",
                    "Categorical/Binary" = "cat",
                    "Continuous" = "continuous",
                    "Not Missing" = "not_missing",
                    "Missing Only" = "missing"
                  ),
                  selected =
                    input[[paste0("filter_type_", i)]] %||%
                    if (i == 1) "continuous" else "cat",
                  width = "100%"
                )
                
              )
              
            )
            
          ),
          
          uiOutput(
            paste0("filter_value_ui_", i)
          )
          
        )
        
      })
      
    )
    
  })
  
  
  
  output$download_strat_plot <- downloadHandler(
    
    filename = function() {
      
      paste0(
        "Visit_Availability_",
        Sys.Date(),
        ".",
        input$plot_format
      )
      
    },
    
    content = function(file) {
      
      ggsave(
        filename = file,
        plot = stratified_plot_obj() + caption_theme,
        device = input$plot_format,
        width = 10,
        height = 6,
        dpi = 300
      )
      
    }
    
  )
  
  output$strat_table_heading <- renderText(paste0(
    "Visit Availability Summary: ", required_label(applied_presentation()$params), " (Primary Stratifier Only)"))
  output$multi_table_heading <- renderText(paste0(
    "Multi-Stratified Summary: ", required_label(applied_presentation()$params), " (Primary and Secondary Stratifiers)"))
  # Show the multi-stratified section only after a secondary stratifier has been applied.
  output$has_secondary_strat <- reactive(length(applied_table_stratifiers()) > 0)
  outputOptions(output, "has_secondary_strat", suspendWhenHidden = FALSE)

  output$download_strat_table <- downloadHandler(
    
    filename = function() {
      paste0("Summary_Tables_", Sys.Date(), ".xlsx")
    },
    
    content = function(file) {
      
      wb <- openxlsx::createWorkbook()
      # Each table sheet starts with a title row naming the required measures; the table starts at row 3
      excel_title <- paste0("Required to have: ", required_label(applied_presentation()$params))
      
      # Sheet 1: Main table shown on screen
      # Includes filtered data and primary stratification, if applied
      openxlsx::addWorksheet(wb, "Visit Summary")
      
      main_table <- stratified_table()
      
      if (is.null(main_table)) {
        main_table <- data.frame()
      }
      
      openxlsx::writeData(wb, sheet = "Visit Summary", x = excel_title, startRow = 1)
      openxlsx::writeData(
        wb,
        sheet = "Visit Summary",
        x = main_table,
        startRow = 3
      )
      
      
      # Sheet 2: Visits per patient N(%)
      openxlsx::addWorksheet(wb, "Visits per Patient")
      
      visit_table <- visit_count_table()
      
      if (is.null(visit_table)) {
        visit_table <- data.frame()
      }
      
      openxlsx::writeData(wb, sheet = "Visits per Patient", x = excel_title, startRow = 1)
      openxlsx::writeData(
        wb,
        sheet = "Visits per Patient",
        x = visit_table,
        startRow = 3
      )
      
      
      # Sheet 3: Multi-stratified table
      openxlsx::addWorksheet(wb, "Multi-Stratified")
      
      multi_table <- multi_stratified_table()
      
      if (is.null(multi_table)) {
        multi_table <- data.frame()
      }
      
      openxlsx::writeData(wb, sheet = "Multi-Stratified", x = excel_title, startRow = 1)
      openxlsx::writeData(
        wb,
        sheet = "Multi-Stratified",
        x = multi_table,
        startRow = 3
      )
      
      
      openxlsx::addWorksheet(wb, "Metadata")
      openxlsx::writeData(wb, "Metadata", metadata_table())
      
      # Save workbook
      openxlsx::saveWorkbook(
        wb,
        file,
        overwrite = TRUE
      )
      
    }
  )
  
  
  
  
  
  observeEvent(dat(), {
    
    cols <- names(dat())
    
    updateSelectInput(
      session,
      "id_col",
      choices = cols,
      # Prefer a subject column (subjid, subject_id, ...); fall back to an id column
      selected = cols[c(
        grep("subj", cols, ignore.case = TRUE),
        grep("id", cols, ignore.case = TRUE)
      )[1]]
    )
    
    updateSelectInput(
      session,
      "visit_id_col",
      choices = c("Use Age Days as Visit ID" = "", cols),
      selected = ""
    )
    
    updateSelectInput(
      session,
      "age_col",
      choices = cols,
      selected = cols[
        grep("age.*day|agedays", cols, ignore.case = TRUE)[1]
      ]
    )
    
    updateSelectInput(
      session,
      "param_col",
      choices = cols,
      selected = cols[
        grep("param", cols, ignore.case = TRUE)[1]
      ]
    )
    
    updateSelectInput(
      session,
      "measurement_col",
      choices = cols,
      selected = cols[
        grep("measure|value", cols, ignore.case = TRUE)[1]
      ]
    )
    
    weight_match <- grep(
      "weight",
      cols,
      ignore.case = TRUE,
      value = TRUE
    )
    
    height_match <- grep(
      "height",
      cols,
      ignore.case = TRUE,
      value = TRUE
    )
    
    head_match <- grep(
      "head",
      cols,
      ignore.case = TRUE,
      value = TRUE
    )
    
    updateSelectInput(
      session,
      "weight_col",
      choices = c("None" = "", cols),
      selected = if (length(weight_match)) weight_match[1] else ""
    )
    
    updateSelectInput(
      session,
      "height_col",
      choices = c("None" = "", cols),
      selected = if (length(height_match)) height_match[1] else ""
    )
    
    updateSelectInput(
      session,
      "head_col",
      choices = c("None" = "", cols),
      selected = if (length(head_match)) head_match[1] else ""
    )
    
    updateRadioButtons(
      session,
      "data_format",
      selected = detected_format()
    )
    
  })
  
  
  output$file_summary <- renderText({
    
    req(dat())
    
    paste0(
      comma(nrow(dat())),
      " records loaded | ",
      comma(ncol(dat())),
      " columns"
    )
    
  })
  
  
  
  # Caption for the histogram (on screen and exported): what was counted, so an exported figure stands on its own
  plot_caption <- reactive({
    m <- metadata_table()
    items <- c("Required to have", "Filter expression", "Filter definitions")
    lines <- paste0(items, ": ", m$Value[match(items, m$Item)])
    paste(strwrap(lines, 110, exdent = 4), collapse = "\n")
  })

  # Why nothing is shown (ADV-05): no measure ticked, a required measure with no usable rows, or the settings
  empty_message <- reactive({
    params <- applied_presentation()$params
    if (!length(params)) return("Tick at least one measurement type under 'Required to have', then click 'Apply all settings below'.")
    d <- analysis_dat()
    have <- unique(d$param[is.finite(d$measurement) & d$measurement > 0])
    missing <- setdiff(params, have)
    if (length(missing)) {
      what <- paste(measure_labels[missing], collapse = " or ")
      return(paste0("No rows are mapped to ", what, ". Check the ", what, " parameter value (or column) on Tab 2."))
    }
    "No visits meet the current settings. Check 'Required to have', the filters, and the parameter values mapped on Tab 2."
  })

  stratified_plot_obj <- reactive({
    
    presentation <- applied_presentation()
    hist_mode <- "visits"
    
    unit <- presentation$age_axis_unit
    
    age_label <- paste0(time_label(), switch(
      unit,
      days = " (Days)",
      months = " (Months)",
      years = " (Years)"
    ))
    # Divisor from age in days to the chosen unit (same constants as age_months / age_years above)
    age_div <- switch(unit, days = 1, months = 30.4375, 365.25)

    d <- visit_records()
    
    validate(
      need(nrow(d) > 0, empty_message())
    )
    
    strat_col <- active_stratifier()
    settings <- applied_stratifier()
    
    # No stratifier applied
    if (is.null(strat_col)) {
      
      plot_dat <- if (hist_mode == "obs") {
        
        d %>%
          transmute(
            age_plot = agedays / age_div
          )
        
      } else {
        
        d %>%
          distinct(subjid, visit_id, .keep_all = TRUE) %>%
          transmute(
            age_plot = agedays / age_div
          )
        
      }
      
      return(
        
        ggplot(plot_dat, aes(x = age_plot)) +
          geom_histogram(
            binwidth = presentation$hist_binwidth,
            fill = "#0072B2",
            color = "white"
          ) +
          scale_x_continuous(
            breaks = scales::breaks_width(
              presentation$x_axis_frequency
            )
          ) +
          labs(
            title = paste(time_label(), "Distribution"),
            x = age_label,
            y = "Count",
            caption = plot_caption()
          ) +
          theme_minimal(base_size = 14)
        
      )
    }
    
    plot_dat <- if (hist_mode == "obs") {
      
      d %>%
        filter(!is.na(.strat_group)) %>%
        transmute(
          age_plot = agedays / age_div,
          group = .strat_group
        )
      
    } else {
      
      d %>%
        distinct(subjid, visit_id, .keep_all = TRUE) %>%
        filter(!is.na(.strat_group)) %>%
        transmute(
          age_plot = agedays / age_div,
          group = .strat_group
        )
      
    }

    n_groups <- n_distinct(plot_dat$group)
    if (n_groups > length(okabe_ito)) {
      # Too many groups to color: draw all visits in one color and say why (the table still shows every stratum)
      msg <- paste0("The histogram can show up to ", length(okabe_ito), " groups, but '", strat_col,
                    "' has ", n_groups, ", so it is shown without groups. Choose up to ", length(okabe_ito),
                    " levels of the primary stratifier, or use a cutpoint for a continuous variable.")
      return(
        ggplot(plot_dat, aes(x = age_plot)) +
          geom_histogram(binwidth = presentation$hist_binwidth, fill = "#0072B2", color = "white") +
          scale_x_continuous(breaks = scales::breaks_width(presentation$x_axis_frequency)) +
          labs(title = paste0("All Levels of ", strat_col, " (Visits)"),
               subtitle = paste(strwrap(msg, 90), collapse = "\n"), x = age_label, y = "Count",
               caption = plot_caption()) +
          theme_minimal(base_size = 14) +
          theme(plot.title = element_text(face = "bold"))
      )
    }
    plot_dat$group <- factor(plot_dat$group, levels = order_strata(plot_dat$group))

    plot_title <- paste0("All Levels of ", strat_col)
    
    ggplot(
      plot_dat,
      aes(
        x = age_plot,
        fill = group
      )
    ) +
      geom_histogram(
        binwidth = presentation$hist_binwidth,
        position = "stack",
        color = "white",
        linewidth = 0.2
      ) +
      scale_x_continuous(
        breaks = scales::breaks_width(
          presentation$x_axis_frequency
        )
      ) +
      # after
      scale_fill_manual(
        values = okabe_ito_values(n_distinct(plot_dat$group))
      ) +
      labs(
        title = paste0(
          plot_title,
          " (",
          ifelse(
            hist_mode == "obs",
            "Observations",
            "Visits"
          ),
          ")"
        ),
        x = age_label,
        y = "Count",
        fill = strat_col,
        caption = plot_caption()
      ) +
      theme_minimal(base_size = 14) +
      theme(
        legend.position = "bottom",
        plot.title = element_text(face = "bold")
      )
    
  })
  
  
  output$stratified_histogram <- renderPlot({
    stratified_plot_obj() + caption_theme
  })
  
  
  
  
  
  output$boolean_buttons <- renderUI({
    tokens <- c(vapply(seq_len(filter_count()), filter_id, character(1)),
                "AND", "OR", "NOT", "(", ")")
    tagList(lapply(tokens, function(token) {
      tags$button(type = "button", class = "btn btn-default btn-xs",
                  style = "margin:2px;",
                  onclick = sprintf("var e=document.getElementById('boolean_expression'); var a=e.selectionStart,b=e.selectionEnd; e.setRangeText(' %s ',a,b,'end'); e.dispatchEvent(new Event('input',{bubbles:true})); $(e).trigger('change'); e.focus();", token),
                  token)
    }), tags$button(type = "button", class = "btn btn-default btn-xs",
                    onclick = "var e=document.getElementById('boolean_expression'); e.value=''; $(e).trigger('change');", "Clear"))
  })
  
  
  
  
  output$filter_expression <- renderText({
    tree <- applied_tree()
    if (is.null(tree)) "No active filters" else boolean_label(tree)
  })
  
  metadata_table <- reactive({
    req(analysis_dat())
    tree <- applied_tree()
    filters <- applied_filters()
    describe_filter <- function(f) {
      detail <- switch(f$type,
                       continuous = paste0("[", f$lower, ", ", f$upper, "]"),
                       cat = paste0("in {", paste(f$values, collapse = ", "), "}"),
                       missing = "is missing", not_missing = "is not missing", f$type)
      paste(f$id, "=", f$col, detail)
    }
    describe_strat <- function(spec) {
      if (is.null(spec)) return("None")
      if (identical(spec$type, "continuous"))
        return(paste0(spec$col, ": < ", spec$cutpoint, " / \u2265 ", spec$cutpoint))
      paste0(spec$col, " (categorical/binary)",
             if (!is.null(spec$levels)) paste0(": ", paste(spec$levels, collapse = ", ")) else "")
    }
    secondary <- applied_table_stratifiers()
    data.frame(
      Item = c("Filename", "Filter expression", "Filter definitions", "Primary stratifier", "Secondary stratifiers",
               "Required to have"),
      Value = c(mapped_filename(),
                if (is.null(tree)) "None" else boolean_label(tree),
                if (length(filters)) paste(vapply(filters, describe_filter, character(1)), collapse = "; ") else "None",
                describe_strat(applied_stratifier()),
                if (length(secondary)) paste(vapply(secondary, function(spec) { spec$levels <- NULL; describe_strat(spec) }, character(1)), collapse = "; ") else "None",
                required_label(applied_presentation()$params)),
      stringsAsFactors = FALSE)
  })
  
  output$applied_metadata <- renderUI({
    m <- metadata_table()
    tags$dl(lapply(seq_len(nrow(m)), function(i) tagList(tags$dt(m$Item[i]), tags$dd(m$Value[i]))))
  })
  
  filtered_dat <- reactive({
    req(analysis_dat())
    d <- analysis_dat()
    settings <- applied_filters()
    for (f in settings)
      validate(need(f$col %in% names(d), paste("Filter column no longer exists:", f$col)))
    apply_filters(d, settings, applied_tree())
  })
  
  
  
  
  
  
  # Shared qualifying measurement rows and one canonical record per visit.
  qualifying_data <- reactive({
    qualifying_rows(filtered_dat(), applied_presentation()$params)
  })
  
  visit_records <- reactive({
    # Prefer the first row with a finite age; ties retain input order.
    d <- qualifying_data() %>% arrange(!is.finite(agedays)) %>%
      distinct(subjid, visit_id, .keep_all = TRUE) %>%
      filter(is.finite(agedays))
    settings <- applied_stratifier()
    if (!is.null(settings)) {
      x <- d[[settings$col]]
      if (isTRUE(settings$continuous)) {
        validate(need(is.numeric(x), "Continuous stratification requires a numeric variable."))
        validate(need(length(settings$cutpoint) == 1 && is.numeric(settings$cutpoint) &&
                        is.finite(settings$cutpoint),
                      "A finite numeric cutpoint is required for continuous stratification."))
        d$.strat_group <- ifelse(is.na(x), "Missing",
                                 ifelse(x < settings$cutpoint, paste0("< ", settings$cutpoint),
                                        paste0("\u2265 ", settings$cutpoint)))
      } else {
        d$.strat_group <- ifelse(is.na(x), "Missing", as.character(x))
      }
      # Missing stratifier values form their own "Missing" group. Unticked levels (including Missing) are left out
      # everywhere, so Overall = the sum of the strata shown (decided 2026-12-04).
      if (!isTRUE(settings$continuous) && !is.null(settings$levels))
        d <- d %>% filter(.strat_group %in% c(setdiff(settings$levels, "Missing"), "Missing"))
      if (identical(settings$include_missing, FALSE))
        d <- d %>% filter(.strat_group != "Missing")
    }
    d
  })
  
  histogram_data <- reactive({
    semi_join(qualifying_data(), visit_records(), by = c("subjid", "visit_id"))
  })
  
  summary_for_visits <- function(visits) {
    make_summary_table(semi_join(histogram_data(), visits,
                                 by = c("subjid", "visit_id")), applied_presentation()$params)
  }
  
  stratified_table <- reactive({
    d <- visit_records()
    col <- active_stratifier()
    if (is.null(col)) return(summary_for_visits(d) %>% mutate(Stratum = "Overall", .before = 1))
    overall <- summary_for_visits(d) %>%
      mutate(Stratum = "Overall", .before = 1)
    groups <- lapply(order_strata(d$.strat_group), function(g) {
      summary_for_visits(filter(d, .strat_group == g)) %>%
        mutate(Stratum = paste0(col, ": ", g), .before = 1)
    })
    bind_rows(overall, bind_rows(groups))
  })
  
  visit_count_table <- reactive({
    d <- visit_records()
    counts <- d %>% count(subjid, name = "n_visits")
    result <- sapply(1:5, function(x) {
      n <- sum(counts$n_visits >= x)
      pct <- if (nrow(counts)) 100 * n / nrow(counts) else 0
      paste0(comma(n), " (", sprintf("%.1f", pct), "%)")
    })
    result <- as.data.frame(t(result))
    names(result) <- paste0("\u2265", 1:5)
    result
  })
  
  
  output$visit_summary_stratified <- renderDT({
    
    req(stratified_table())
    
    datatable(
      stratified_table(),
      selection = "single",
      rownames = FALSE,
      options = list(
        pageLength = 100,
        scrollX = TRUE,
        dom = "t"
      )
    )
    
  })
  
  output$visit_count_summary <- renderDT({
    
    datatable(
      visit_count_table(),
      rownames = FALSE,
      options = list(
        dom = "t",
        scrollX = TRUE
      )
    )
  })
  
  
}

shinyApp(ui, server)