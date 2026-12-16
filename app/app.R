library(shiny)
library(dplyr)
library(ggplot2)
library(DT)
library(scales)
library(writexl)

options(shiny.maxRequestSize = 2 * 1024^3) # 2 GB

# Histogram caption (required measures and filters): left-aligned, smaller than the axis text
caption_theme <- ggplot2::theme(plot.caption = ggplot2::element_text(hjust = 0, size = 11, colour = "grey30"))

# Colors for the groups of the stratified histogram, used in this order. Chosen to stay distinguishable with
# color vision deficiency (deuteranopia, protanopia, tritanopia) and to be visible on white.
strat_colors <- c(
  blue       = "#0072B2",
  vermillion = "#D55E00",
  green      = "#009E73",
  gold       = "#D39D00",
  sky        = "#56B4E9",
  pink       = "#B71C5B",
  indigo     = "#332288",
  navy       = "#041E42"
)

# The stratified histogram is limited to length(strat_colors) groups (checked where it is drawn)
strat_color_values <- function(n) unname(strat_colors[seq_len(n)])

# Optional white lines or dots on the stratified bars, one kind per color. They are drawn as plain shapes on top of solid
# bars, not as R fill patterns, because patterned bars can disappear in the browser (Shinylive) version.
strat_marks <- setNames(c("none", "up", "dots", "down", "flat", "dots", "up", "none"), strat_colors)

# Marks of one kind clipped to the rectangles x0-x1, y0-y1 (0-1 panel coordinates). All rectangles share one grid with
# spacing dx, dy, so marks line up from bar to bar.
mark_grob <- function(x0, x1, y0, y1, kind, dx, dy) {
  per_bar <- function(f) do.call(rbind, Map(f, x0, x1, y0, y1))
  between <- function(lo, hi, step) {  # multiples of `step` from lo to hi
    k <- c(ceiling(lo / step), floor(hi / step))
    if (k[1] > k[2]) numeric(0) else seq(k[1], k[2]) * step
  }
  if (kind == "none") return(grid::nullGrob())
  if (kind == "dots") {
    p <- per_bar(function(a, b, c, d) {
      g <- expand.grid(x = between(a, b, dx), y = between(c, d, dy))
      g[round(g$x / dx + g$y / dy) %% 2 == 0, ]
    })
    if (!NROW(p)) return(grid::nullGrob())
    return(grid::pointsGrob(p$x, p$y, pch = 16, size = grid::unit(1, "mm"), default.units = "npc",
                            gp = grid::gpar(col = "white")))
  }
  # Lines y = slope * x + k
  slope <- c(up = 1, down = -1, flat = 0)[[kind]] * dy / dx
  p <- per_bar(function(a, b, c, d) {
    k <- between(c - max(slope * c(a, b)), d - min(slope * c(a, b)), 2 * dy)
    if (slope == 0) return(data.frame(x = rep(a, length(k)), xend = rep(b, length(k)), y = k, yend = k))
    from <- pmax(a, pmin((c - k) / slope, (d - k) / slope))
    to <- pmin(b, pmax((c - k) / slope, (d - k) / slope))
    data.frame(x = from, xend = to, y = slope * from + k, yend = slope * to + k)[to > from, ]
  })
  if (!NROW(p)) return(grid::nullGrob())
  grid::segmentsGrob(p$x, p$y, p$xend, p$yend, default.units = "npc", gp = grid::gpar(col = "white", lwd = 1.1))
}

# Histogram bars with marks, in the plot and in the legend keys
GeomMarkedBar <- ggproto("GeomMarkedBar", GeomBar,
  draw_panel = function(self, data, panel_params, coord, ...) {
    bars <- coord$transform(data, panel_params)
    bars <- bars[bars$ymax > bars$ymin, ]
    marks <- lapply(split(bars, bars$fill), function(b)
      mark_grob(b$xmin, b$xmax, b$ymin, b$ymax, strat_marks[[b$fill[1]]], dx = 0.008, dy = 0.016))
    outline <- transform(data, fill = NA)
    # Fill, then marks, then the outline on top
    grid::grobTree(GeomRect$draw_panel(data, panel_params, coord), do.call(grid::gList, unname(marks)),
                   GeomRect$draw_panel(outline, panel_params, coord))
  },
  draw_key = function(data, params, size) grid::grobTree(
    grid::rectGrob(gp = grid::gpar(fill = data$fill, col = NA)),
    mark_grob(0, 1, 0, 1, strat_marks[[data$fill]], dx = 0.17, dy = 0.17),
    grid::rectGrob(gp = grid::gpar(fill = NA, col = data$colour, lwd = data$linewidth * .pt)))
)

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

# Masks are TRUE (keep), FALSE (drop) or NA (the filter does not apply to this row). Where one side of AND / OR is NA,
# the other side decides; NOT leaves NA as it is.
boolean_eval <- function(node, masks) {
  combine <- function(op) {
    a <- boolean_eval(node$left, masks)
    b <- boolean_eval(node$right, masks)
    ifelse(is.na(a), b, ifelse(is.na(b), a, op(a, b)))
  }
  switch(node$op, ID = masks[[node$id]],
         NOT = !boolean_eval(node$left, masks),
         AND = combine(`&`),
         OR = combine(`|`))
}

boolean_label <- function(node) {
  switch(node$op, ID = node$id,
         NOT = paste0("(NOT ", boolean_label(node$left), ")"),
         paste0("(", boolean_label(node$left), " ", node$op, " ", boolean_label(node$right), ")"))
}

# Up to 2 decimals, half rounds up (not sprintf's half-to-even), trailing zeros dropped: 2, 2.5, 2.33, 1.75.
format_2dp <- function(x) sub("[.]?0+$", "", sprintf("%.2f", floor(x * 100 + 0.5 + 1e-9) / 100))

median_q1_q3 <- function(median, q1, q3) {
  ifelse(is.na(median), NA_character_, sprintf("%s (%s, %s)", format_2dp(median), format_2dp(q1), format_2dp(q3)))
}

summary_str <- function(x) {
  q <- if (all(is.na(x))) rep(NA_real_, 3) else unname(quantile(x, probs = c(0.25, 0.50, 0.75), na.rm = TRUE))
  median_q1_q3(q[2], q[1], q[3])
}

# Percentages to 1 decimal, on a 0-100 scale; 0 if the total is 0. Shown on screen and exported as is.
pct_of <- function(n, total) as.numeric(sprintf("%.1f", if (total > 0) 100 * n / total else 0 * n))

# ---- Measurement slots ----
# Up to 5 measurement types. Each slot has a code (the measurement type value in long data, or the column name in
# semi-wide data), a label, and a "counts as present" mode. After mapping, every row carries the internal columns
# .meastype (slot id "m1"-"m5", NA for rows of no slot), .value (the value as read) and .present (counts as present).
n_slots <- 5L
slot_ids <- paste0("m", seq_len(n_slots))
slot_filter_cols <- setNames(slot_ids, paste0(slot_ids, "_filter"))  # m1_filter -> m1, ...
internal_cols <- c(".meastype", ".value", ".present")
default_slot_codes <- c("WEIGHTKG", "HEIGHTCM", "", "", "")           # growthcleanr format by default
default_slot_labels <- c("Weight", "Height", "", "", "")
present_modes <- c("Positive numbers only" = "positive",
                   "Any number, including 0 and negative" = "number",
                   "Any non-blank value, including text" = "any")
present_mode_text <- c(positive = "positive numbers only", number = "any number", any = "any non-blank value")
# Text that counts as missing for "any non-blank value" slots (case and surrounding spaces ignored)
missing_tokens <- c("", "na", "n/a", ".", "null", "missing")

# Active slots as a data frame (id, code, label, mode): slots with a code only. A blank label falls back to the code.
make_slots <- function(codes, labels = NULL, modes = NULL) {
  codes <- trimws(as.character(codes))
  codes[is.na(codes)] <- ""
  k <- length(codes)
  labels <- trimws(as.character(labels %||% rep("", k)))
  labels[is.na(labels) | !nzchar(labels)] <- codes[is.na(labels) | !nzchar(labels)]
  modes <- as.character(modes %||% rep("positive", k))
  modes[is.na(modes) | !modes %in% present_modes] <- "positive"
  s <- data.frame(id = slot_ids[seq_len(k)], code = codes, label = labels, mode = modes, stringsAsFactors = FALSE)
  s[nzchar(s$code), , drop = FALSE]
}

# Text values with missing tokens set to NA
clean_text <- function(x) {
  s <- trimws(as.character(x))
  s[is.na(s) | tolower(s) %in% missing_tokens] <- NA
  s
}

# Does each value count as present under `mode`? Numeric modes still require a number.
value_present <- function(x, mode) {
  if (mode == "any") return(!is.na(clean_text(x)))
  v <- if (is.numeric(x)) x else suppressWarnings(as.numeric(trimws(as.character(x))))
  if (mode == "number") is.finite(v) else is.finite(v) & v > 0
}

# Add .meastype, .value and .present. Long: rows are matched to slots by the measurement type column.
# Semi-wide: the slot columns are stacked into rows (text if any slot column is text).
map_measures <- function(d, format, slots, type_col = NULL, value_col = NULL) {
  if (format == "long") {
    d$.meastype <- slots$id[match(as.character(d[[type_col]]), slots$code)]
    d$.value <- d[[value_col]]
  } else {
    # One block of rows per slot column, then ordered by original row, then slot (base R + data.table; no tidyr)
    cols <- slots$code
    as_text <- !all(vapply(cols, function(cc) is.numeric(d[[cc]]), logical(1)))
    d <- as.data.frame(d)
    rest <- d[setdiff(names(d), cols)]
    n <- nrow(d)
    blocks <- lapply(seq_along(cols), function(k) {
      b <- rest
      b$.meastype <- rep(slots$id[k], n)
      b$.value <- if (as_text) as.character(d[[cols[k]]]) else d[[cols[k]]]
      b$.row <- seq_len(n)
      b$.slot <- rep(k, n)
      b
    })
    d <- as.data.frame(data.table::rbindlist(blocks))
    d <- d[order(d$.row, d$.slot), setdiff(names(d), c(".row", ".slot")), drop = FALSE]
    rownames(d) <- NULL
  }
  d$.present <- FALSE
  for (k in seq_len(nrow(slots))) {
    rows <- which(d$.meastype == slots$id[k])
    d$.present[rows] <- value_present(d$.value[rows], slots$mode[k])
  }
  d
}

# Labels for slot ids, from the mapped slots (falls back to the id)
slot_label <- function(ids, slots) {
  lab <- if (is.null(slots)) character(0) else setNames(slots$label, slots$id)
  out <- unname(lab[ids])
  out[is.na(out)] <- ids[is.na(out)]
  out
}

# "Weight + Height" etc.: the measures required at each visit. Shown once in table headings
# and Metadata, not as a column.
required_label <- function(params, slots = NULL) {
  if (!length(params)) return("None")
  paste(slot_label(params, slots), collapse = " + ")
}

# Stratify by presence: each measurement is set to Require, Stratify or Neither on Tab 3
measure_roles_choices <- c("Require" = "require", "Stratify" = "stratify", "Neither" = "neither")
max_presence <- 2L  # measurements that can be set to Stratify at once (up to 4 groups)

# Problem with the Require / Stratify / Neither settings that stops Apply; NULL if none
roles_problem <- function(roles) {
  n <- sum(roles == "stratify")
  if (n > max_presence)
    return(paste0("Up to ", max_presence, " measurements can be set to Stratify, but ", n, " are. Change the others to ",
                  "Require or Neither."))
  if (n > 0 && !any(roles == "require"))
    return("To use Stratify, set at least one measurement to Require.")
  NULL
}

# "Presence of Height, BP": the name of the presence stratifier in tables, the legend and Metadata
presence_name <- function(ids, slots) paste("Presence of", paste(slot_label(ids, slots), collapse = ", "))

# Every presence group in its fixed display order: "Height-Y", "Height-N"; for two measurements
# "Height-Y | BP-Y", "Height-Y | BP-N", "Height-N | BP-Y", "Height-N | BP-N"
presence_levels <- function(ids, slots) {
  each <- lapply(slot_label(ids, slots), function(l) paste0(l, c("-Y", "-N")))
  Reduce(function(a, b) as.vector(t(outer(a, b, paste, sep = " | "))), each)
}

# Presence group of each visit in `visits`. `d` holds the rows left after filters, so a value that was filtered out or
# does not count as present is absent (the same rule as Require).
presence_groups <- function(visits, d, ids, slots) {
  key <- function(x) paste(x$subjid, x$visit_id, sep = "\r")
  parts <- lapply(ids, function(id) {
    has <- key(visits) %in% key(d[d$.present & d$.meastype %in% id, , drop = FALSE])
    paste0(slot_label(id, slots), ifelse(has, "-Y", "-N"))
  })
  do.call(paste, c(parts, sep = " | "))
}

# "Weight = WEIGHTKG (positive numbers only); ..." for the Metadata sheet
slot_definitions <- function(slots) {
  if (is.null(slots) || !nrow(slots)) return("None")
  paste0(slots$label, " = ", slots$code, " (", present_mode_text[slots$mode], ")", collapse = "; ")
}

# One row of counts, as plain numbers, for the rows `d`. `d` always comes from qualifying_data(), so every visit in it
# already has all of `params`; no need to re-check per visit (slow on large data). These numbers are exported as is;
# display_summary() turns them into the on-screen columns.
summary_numbers <- function(d, params) {
  obs <- d %>% filter(.meastype %in% params)
  visits <- obs %>% distinct(subjid, visit_id)
  per_patient <- visits %>% count(subjid) %>% pull(n)
  q <- if (length(per_patient)) unname(quantile(per_patient, probs = c(0.25, 0.50, 0.75))) else rep(NA_real_, 3)
  data.frame(
    n_patients = length(per_patient),
    n_visits = nrow(visits),
    visits_median = q[2], visits_q1 = q[1], visits_q3 = q[3],
    visits_min = if (length(per_patient)) min(per_patient) else NA_integer_,
    visits_max = if (length(per_patient)) max(per_patient) else NA_integer_,
    n_measurements = nrow(obs)
  )
}

# Patients and visits as percentages of the Overall row (the first row)
add_pct <- function(numbers) {
  numbers %>%
    mutate(pct_patients = pct_of(n_patients, n_patients[1]), .after = n_patients) %>%
    mutate(pct_visits = pct_of(n_visits, n_visits[1]), .after = n_visits)
}

# On-screen columns for summary_numbers(); percentage columns only if add_pct() has been applied
pct_count_cols <- c("Unique Patients", "Total Visits")
pct_col <- function(col) paste0(col, " (% of total N)")
display_summary <- function(numbers) {
  pct_text <- function(x) if (is.null(x)) NULL else sprintf("%.1f%%", x)
  cols <- list(
    "Unique Patients" = comma(numbers$n_patients),
    "Unique Patients (% of total N)" = pct_text(numbers$pct_patients),
    "Total Visits" = comma(numbers$n_visits),
    "Total Visits (% of total N)" = pct_text(numbers$pct_visits),
    "Visits per Patient\nMedian (Q1, Q3)" = median_q1_q3(numbers$visits_median, numbers$visits_q1, numbers$visits_q3),
    "Visits per Patient\nMin, Max" = ifelse(is.na(numbers$visits_min), NA_character_,
                                            paste(numbers$visits_min, numbers$visits_max, sep = ", ")),
    "Total Measurements" = comma(numbers$n_measurements)
  )
  as.data.frame(Filter(Negate(is.null), cols), check.names = FALSE, optional = TRUE)
}

make_summary_table <- function(d, params) display_summary(summary_numbers(d, params))

# Export sheet for a stratified table: stratum columns, then the numbers. Repeated column names (for example, a
# stratifier named n_visits) get a suffix.
export_table <- function(strata, numbers) {
  out <- cbind(strata, numbers)
  names(out) <- make.unique(c(names(strata), names(numbers)), sep = "_")
  out
}

# On-screen summary table: percentages (if any) are shown under their count, in the same cell
summary_datatable <- function(tab, ...) {
  shown <- intersect(pct_count_cols, names(tab)[pct_col(names(tab)) %in% names(tab)])
  for (col in shown) {
    tab[[col]] <- paste0(tab[[col]], "<br>(", tab[[pct_col(col)]], ")")
    tab[[pct_col(col)]] <- NULL
  }
  at <- match(shown, names(tab))
  headers <- names(tab)
  headers[at] <- paste0(headers[at], "<br>(% of total N)")
  # Only the cells and headers built here hold HTML; everything else, such as stratifier values, is escaped
  datatable(tab, colnames = headers, rownames = FALSE, escape = setdiff(seq_along(tab), at),
            options = list(pageLength = 100, scrollX = TRUE, dom = "t"), ...)
}

# Measurement filter columns (m*_filter: m1_filter-m5_filter) added at mapping. Each
# holds the row's own value on rows of its slot and NA elsewhere: a number for numeric slots, text (missing tokens as
# NA) for "any non-blank value" slots. In apply_filters, a filter on one of these columns applies only to that slot's
# rows, so a weight filter does not affect heights. Not offered as stratifiers.
add_measure_filter_cols <- function(d, slots) {
  for (k in seq_len(nrow(slots))) {
    on_slot <- !is.na(d$.meastype) & d$.meastype == slots$id[k]
    col <- paste0(slots$id[k], "_filter")
    if (slots$mode[k] == "any") {
      d[[col]] <- NA_character_
      d[[col]][on_slot] <- clean_text(d$.value[on_slot])
    } else {
      d[[col]] <- NA_real_
      d[[col]][on_slot] <- if (is.numeric(d$.value)) d$.value[on_slot] else
        suppressWarnings(as.numeric(trimws(as.character(d$.value[on_slot]))))
    }
    # Values that do not count as present are blank, so filters see only counted values
    d[[col]][on_slot & !d$.present] <- NA
  }
  d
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
    # A measurement filter column applies only to its own slot's rows; on other rows the result is NA
    if (colname %in% names(slot_filter_cols)) keep[!d$.meastype %in% slot_filter_cols[[colname]]] <- NA
    filter_results[[i]] <- keep
    
  }
  
  names(filter_results) <- names(settings)
  final_keep <- boolean_eval(tree, filter_results)
  final_keep[is.na(final_keep)] <- TRUE  # no filter applies to this row
  d[final_keep, , drop = FALSE]
}

# Measurement rows of slots `params` that count as present, at visits that have every one of `params`.
qualifying_rows <- function(d, params) {
  if (!length(params)) return(d[0, ])
  d <- d %>% filter(.meastype %in% params, .present, !is.na(subjid), !is.na(visit_id),
                    nzchar(as.character(subjid)), nzchar(visit_id))
  # distinct() + count() gives the same result as group_by() + n_distinct(), ~2x faster
  keys <- d %>% distinct(subjid, visit_id, .meastype) %>%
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

# Problems that stop Apply Mapping; NULL if none. `aliases` are the active slots' measurement type values (long) or
# columns (semi-wide) picked on Tab 2, named by label.
mapping_problem <- function(d, age_col, aliases, format, param_col = NULL, detected = NULL) {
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
    else paste0("The same measurement type value is entered for ", what, ". Each measurement needs its own value."))
  }
  dup_label <- unique(names(aliases)[duplicated(tolower(names(aliases)))])
  if (length(dup_label))
    return(paste0("The label '", dup_label[1], "' is used for more than one measurement. Each measurement needs its ",
                  "own label."))
  # Nothing mapped to a measurement: say so, and point to the format if the file looks like the other one
  hint <- function(other) if (identical(detected, other)) paste0(" This file looks like ", if (other == "long")
    "long format (one row per measurement); try selecting Long as the data format." else
    "semi-wide format (one row per visit); try selecting Semi-wide as the data format.") else ""
  if (format == "semiwide" && !any(aliases %in% names(d)))
    return(paste0("No measurement columns are mapped. Choose at least one measurement column.", hint("long")))
  if (format == "long" && !length(aliases))
    return("No measurement type values are entered. Enter at least one measurement type value.")
  if (format == "long" && !is.null(param_col)) {
    if (!nzchar(param_col) || !param_col %in% names(d))
      return(paste0("Choose a Measurement type column.", hint("semiwide")))
    if (!any(as.character(d[[param_col]]) %in% aliases))
      return(paste0("None of the measurement type values entered (", paste(aliases, collapse = ", "),
                    ") appear in column '", param_col, "'. Check the measurement type values and the Measurement ",
                    "type column.", hint("semiwide")))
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
  paste0("In ", comma(n_distinct(spans$subjid)), " patient(s), one Visit ID covers more than one age (for example, ",
         "patient ", ex$subjid, ", visit ID '", ex$visit_id, "' at ages ", paste(ages, collapse = ", "),
         " days). Each of these is counted as one visit. If that is not intended, check the Visit ID column on Tab 2.")
}

# Each visit's start age: the earliest whole day among all rows with that visit ID, before filters and before the
# required-measurement check. Visits with no finite age are left out.
visit_start_ages <- function(d) {
  d %>% filter(!is.na(visit_id), is.finite(agedays)) %>%
    group_by(subjid, visit_id) %>% summarise(.visit_age = floor(min(agedays)), .groups = "drop")
}

# Message if stratifier `col` takes more than one non-missing value within any visit of `d`; NULL if none. A stratifier
# must have one value per visit (missing values are ignored); filters may vary within a visit.
stratifier_conflict <- function(d, col) {
  if (is.null(col) || !col %in% names(d)) return(NULL)
  v <- d %>% distinct(subjid, visit_id, .val = .data[[col]]) %>% filter(!is.na(.val)) %>%
    add_count(subjid, visit_id) %>% filter(n > 1) %>% arrange(subjid, visit_id, .val)
  if (!nrow(v)) return(NULL)
  ex <- v %>% filter(subjid == v$subjid[1], visit_id == v$visit_id[1])
  paste0("The stratifier '", col, "' has more than one value within a visit in ",
         comma(nrow(distinct(v, subjid, visit_id))), " visit(s) (for example, patient ", ex$subjid[1],
         ", visit '", ex$visit_id[1], "': ", paste(ex$.val, collapse = ", "), "). A stratifier must have one value ",
         "per visit. Choose a different stratifier, or use this variable as a filter.")
}

# Set column `col` of the one-row-per-visit table `d` to each visit's non-missing value of `col` in the rows `q` (NA if
# the visit has none). Assumes stratifier_conflict(q, col) is NULL.
set_visit_value <- function(d, q, col) {
  v <- q %>% filter(!is.na(.data[[col]])) %>% distinct(subjid, visit_id, .val = .data[[col]])
  d[[col]] <- v$.val[match(paste(d$subjid, d$visit_id, sep = "\r"), paste(v$subjid, v$visit_id, sep = "\r"))]
  d
}



# Tab 1: link from a How to use step to its Further information block (opens the block; see the script in ui)
info_link <- function(id, text = "Additional info") tags$a(href = paste0("#", id), class = "info-link", text)

# Tab 1: a collapsed Further information block; `tab` ("tab2" or "tab3") colors the title like the tab it is about
info_block <- function(id, title, tab, ...) {
  tags$details(id = id, class = "info-block", tags$summary(span(class = paste0("lead-", tab), title)), ...)
}

ui <- fluidPage(
  
  tags$head(
    tags$link(rel = "icon", type = "image/png", href = "coavail-favicon-64px.png"),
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

      /* Tab 1: space between How to use sections; tab-colored lead lines for steps 1 and 2 */
      .getting-started > li { margin-bottom: 14px; }
      .lead-tab2 { color: #2D5DA0; font-weight: 700; }
      .lead-tab3 { color: #197D45; font-weight: 700; }

      /* Tab 1: partial-width divider between Further information sections */
      hr.section-divider { width: 40%; margin: 18px 0 14px 0; border-top: 1px solid #d6d6d6; }

      /* Tab 1: collapsible steps and Further information blocks */
      details > summary { cursor: pointer; display: block; list-style: none; }
      details > summary::-webkit-details-marker { display: none; }
      details > summary::before { content: '\\25B8'; display: inline-block; width: 1.1em; color: #777777; }
      details[open] > summary::before { content: '\\25BE'; }
      details.info-block { margin: 0 0 12px 0; }
      details.info-block > summary { font-size: 1.1em; margin-bottom: 6px; }
      details.step-collapse > summary { margin-bottom: 4px; }
      .info-link { font-size: 0.9em; white-space: nowrap; }
      .next-step-button { margin-top: 10px; font-weight: 600; color: #2D5DA0; background-color: rgba(45, 93, 160, 0.08); border-color: rgba(45, 93, 160, 0.35); }
      .next-step-button:hover { color: #2D5DA0; background-color: rgba(45, 93, 160, 0.16); }

      /* Tab 3: note next to the Apply button */
      .apply-hint { margin: 0 8px 0 6px; font-size: 0.9em; color: #197D45; font-style: italic; }

      /* Step headings on Tab 2 */
      .step-heading { color: #0072B2; font-weight: 700; }
      .step-subheading { color: #0072B2; font-weight: 700; font-size: 1.05em; margin: 12px 0 6px 0; }

      /* Measurement slot rows on Tab 2 */
      .slot-header { margin-bottom: 4px; }
      .slot-row .form-group { margin-bottom: 6px; }
      .slot-name { padding-top: 7px; font-weight: 600; }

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
      #apply_filters, #apply_filters_bottom {
        background-color: rgba(46, 169, 97, 0.08);
        border-color: rgba(46, 169, 97, 0.18);
        color: #2EA961;
      }

      #apply_filters:hover, #apply_filters_bottom:hover {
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
      .sidebar-step .help-icon { color: #2D5DA0; margin-left: 5px; }

      /* Sub-label under 'Measurements required' */
      .required-label { font-size: 0.9em; font-weight: 400; }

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

    ")),
    # Tab 1: an 'Additional info' link opens its collapsed block and scrolls to it
    tags$script(HTML("document.addEventListener('click', function(e) {
      var a = e.target.closest('a.info-link'); if (!a) return; e.preventDefault();
      var el = document.getElementById(a.getAttribute('href').slice(1));
      if (el) { el.open = true; el.scrollIntoView({behavior: 'smooth', block: 'start'}); }
    });"))
  ),
  
  
  titlePanel(tags$img(src = "coavail-logo.svg", alt = "CoAvail", height = "58"), windowTitle = "CoAvail"),

  tabsetPanel(
    id = "main_tabs",

    # =============== TAB 1: Instructions ===============
    tabPanel(
      "1. Instructions",
      value = "start",

      br(),

      h3("What the app does"),
      p("CoAvail is an interactive application for evaluating data availability for research using EHR data, to support feasibility assessment and study design. Analyses often require the co-availability of multiple measurements, whether on the same day, at the same visit, or across a multi-day visit. This app provides a way to visualize and tabulate the number of patients and visits with all required measurements available, with options to filter and stratify."),

      h3("How to use"),
      tags$ol(class = "getting-started",
        tags$li(span(class = "lead-tab2", "After reading the instructions, switch to Tab 2 (Load & map data)."),
          tags$ol(type = "a",
            tags$li("Upload a .csv file (or load the demo dataset). ", info_link("info-csv")),
            tags$li("Select your data format: long (one row per measurement) or semi-wide (one row per visit)."),
            tags$li("Map your data to the required data elements, including up to 5 measurements and, optionally, a visit ID. ",
                    info_link("info-visits", "Additional info: visits"), " · ",
                    info_link("info-measurements", "Additional info: measurements"))
          )),
        tags$li(span(class = "lead-tab3", "Switch to Tab 3 (Explore availability)."),
          tags$ol(type = "a",
            tags$li("For each measurement, choose Require (every counted visit must have it), Stratify (compare visits with and without it) or Neither. ",
                    info_link("info-required", "Additional info: Require"), " · ",
                    info_link("info-stratifiers", "Additional info: Stratify")),
            tags$li("Adjust age (or time from event) display settings."),
            tags$li("If desired, set filters and stratifiers (see #3, #4, and the 'Further information' section for more details)."),
            tags$li("Click the 'Apply all settings below' button to view the histogram and tables. Click the button again after any change in settings.")
          )),
        tags$li(tags$details(class = "step-collapse",
          tags$summary(span(class = "lead-tab3", "Selecting filters")),
          tags$ol(type = "a",
            tags$li("Add all filters you may want to combine. Each filter will be assigned a letter. To filter on a measurement value, choose its m*_filter variable (for example, m1_filter for Measurement 1)."),
            tags$li("In the filter expression box, use a Boolean expression (with AND, OR, NOT, and parentheses) to assign your desired filter combination. Changes take effect when you click 'Apply all settings below'. ", info_link("info-filters"))
          ))),
        tags$li(tags$details(class = "step-collapse",
          tags$summary(span(class = "lead-tab3", "Selecting stratifiers")),
          tags$ol(type = "a",
            tags$li("You can select one primary stratifier. In the histogram, stratification will be shown as stacked bars. For figures printed in grayscale, you can add lines and dots to the bars. If any measurement is set to Stratify, the primary stratifier is filled in automatically."),
            tags$li("You can select up to two secondary stratifiers. These stratifications will not show in the histogram or main table. Cross-stratified results will show in the multi-stratified table. ", info_link("info-stratifiers"))
          ))),
        tags$li(tags$details(class = "step-collapse",
          tags$summary(span(class = "lead-tab3", "Viewing information")),
          tags$ol(type = "a",
            tags$li("The histogram shows the number of visits within a given age (or time from event) range that have every required measurement type and meet filter criteria."),
            tags$li("The Visit Availability Summary table shows summary statistics for patients, visits, and measurements that meet measurement and filter criteria, stratified by the primary stratifier."),
            tags$li("The Overall visits per patient table shows the number (%) of patients with at least 1, 2, 3, 4 and 5 visits that meet measurement and filter criteria. Percentages are out of patients with at least one such visit. It is not stratified."),
            tags$li("The multi-stratified table shows cross-tabulated summary statistics for all combinations of the primary and secondary stratifiers. It appears only if at least one secondary stratifier is selected.")
          ))),
        tags$li(tags$details(class = "step-collapse",
          tags$summary(span(class = "lead-tab3", "Exporting results")),
          tags$ol(type = "a",
            tags$li("'Export Histogram' saves the histogram as a PNG or JPEG file. The figure shows the primary stratifier in its title and legend, and a caption lists the required measurement types, any measurements stratified by presence, the filter expression and the filter definitions."),
            tags$li("'Export Summary Table' saves an Excel file set up for analysis, with plain numbers and one value per column. It has sheets for Visit Summary, Visits per Patient and (if a secondary stratifier is selected) Multi-Stratified, plus a Metadata sheet. The Metadata sheet lists the filename, filter expression, filter definitions, primary and secondary stratifiers, required measurement types, and measurements stratified by presence.")
          )))
      ),
      actionButton("go_tab2", "Next: go to Tab 2 (Load & map data)", class = "next-step-button",
                   onclick = "window.scrollTo(0, 0);"),

      hr(),

      h3("Further information"),

      info_block("info-csv", "1. Preparing a CSV file", "tab2",
        p("For help getting your data into CSV format, see ",
          tags$a(href = "https://growthcleanr.org/articles/csv-format.html", target = "_blank",
                 "How to get your data into CSV format and back out again"),
          " on the growthcleanr website.")),

      info_block("info-visits", "1. Visits", "tab2",
        p("There are three ways to define visits."),
        tags$ol(
          tags$li(tags$b("Age as visit (default)."), " Without a visit ID, the age (or time from event) in days identifies a single visit, so there is at most one visit per patient per day. Fractional ages such as 400.25 and 400.75 are considered the same day."),
          tags$li(tags$b("Multiple visits on one day."), " Requires a visit ID variable, mapped on Tab 2. Each visit ID is counted as a separate visit in the table and histogram, even if two visits are on the same day."),
          tags$li(tags$b("Multiple days per visit."), " Requires a visit ID variable. A visit ID can span multiple days. The visit is shown on the histogram at the lowest age (or time from event) day with that visit ID, whether or not that day has an eligible value.")
        ),
        p("Options 2 and 3 can be combined: with a visit ID, each visit ID is one visit, whatever days it covers. Visit IDs with overlapping days are still separate visits.")),

      info_block("info-measurements", "1. Measurements", "tab2",
        p("On Tab 2, you can map up to 5 measurements. Each has a measurement type value (long format) or a column (semi-wide format), and a label that is used on Tab 3 and in exports. By default, the first two are set up for growthcleanr format: weight (WEIGHTKG) and height (HEIGHTCM)."),
        p("'Counts as present' sets which values count for each measurement. Positive numbers only (the default): blank, non-numeric, zero and negative values are not counted. Any number: zero and negative numbers also count. Any non-blank value: text also counts; blank, NA, N/A, '.', NULL and Missing do not (upper or lower case). For the two number settings, values must be numbers: use a period for decimals and remove units or other text.")),

      info_block("info-required", "2. What does 'required' mean?", "tab3",
        p("To be counted, a visit must have at least one eligible value for every measurement type set to Require under 'Measurements required'. After mapping, every measurement starts as Require; change any that a visit does not need to Stratify or Neither. Which values are eligible is set by 'Counts as present' on Tab 2 (see 1. Measurements); with the default, blank, N/A, non-numeric, zero and negative values are not eligible."),
        p("A visit can have more than one value for a measurement type. A visit with multiple values for one measurement type is counted only once in the histogram and in the visit columns of the table. A separate column counts all measurement values.")),

      info_block("info-filters", "3. Filters", "tab3",
        p("To apply filters, you must first enter and configure each desired filter. Entered filters will receive a letter. A filter is enabled unless its type is set to 'Disable filter'. By default, all enabled filters will be combined with AND. You can modify this in the expression box using Boolean combinations with AND, OR, NOT, and parentheses. NOT is applied before AND, and AND before OR. An explicit expression must refer to enabled filters only; filters it leaves out are not used. Filters apply to each row, so a filter on age can drop some days of a multi-day visit; the visit is still counted if its remaining rows have every required measurement type."),
        p("Range filters include both endpoints. Missing values do not satisfy a range or categorical filter. To also keep rows where the variable is missing, add a Missing Only filter on the same variable and combine the two with OR (for example, A OR B). This works for both range and categorical filters. NOT reverses the filter result, so NOT keeps rows where that filter's variable is missing, unless another filter joined by AND excludes them."),
        p("To filter on a measurement value, use its m*_filter variable. The app adds one for each mapped measurement, where * is the measurement number on Tab 2: m1_filter holds the values of Measurement 1, m2_filter the values of Measurement 2, and so on up to m5_filter. A filter on an m*_filter variable applies only to that measurement: values that do not pass are dropped, and other measurements at the same visit are not affected. For example, if Measurement 1 is weight in kg, m1_filter from 0 to 10 drops weights above 10 kg and keeps all heights. A visit left with no weight is then not counted if weight is set to Require, and is counted in 'Weight-N' if weight is set to Stratify. If weight is set to Neither, the filter has no effect on the results."),
        p("For a measurement set to count any non-blank value, the m*_filter variable holds text and is a categorical filter. Values that do not count as present (see 1. Measurements) are blank in the m*_filter variables. In an expression with other filters, filters based on m*_filter variables are ignored for rows of other measurements. The m*_filter variables cannot be used as stratifiers."),
        tags$b("Example 1"),
        p("Girls under 5 years: filter A = age_years from 0 to 5; filter B = sex, value 1. Leave the expression blank (A AND B)."),
        tags$b("Example 2"),
        p("Patients under 5 years with a chronic condition, counting only measurements marked Include, at visits that are not acute. Filter A = age_years from 0 to 5; filter B = chronic_condition, value yes; filter C = bin_exclude, value Include; filter D = visit_type, value acute. Expression: A AND B AND C AND NOT D. NOT D also keeps rows where visit_type is missing.")),

      info_block("info-stratifiers", "4. Stratifiers", "tab3",
        p("The primary stratifier splits the histogram and the availability summary. Secondary stratifiers (up to 2) affect only the multi-stratified table. Use categorical/binary for discrete groups, including two-level variables. A continuous stratifier needs a cutpoint and cannot have multiple cutpoints. The histogram can show up to 8 groups. A stratifier must have the same value (or be missing) for all rows of the same visit. If a visit has more than one value, the app stops with a message; consider using that variable as a filter instead."),
        p(tags$b("Percentages."), " In both the Visit Availability Summary table and the multi-stratified table, each percentage is out of the total in the Overall row. Visit percentages add up to 100% (apart from rounding). Patient percentages can add up to more than 100%, because a patient can have visits in more than one group; for example, a patient with a height at some visits but not others is counted in both 'Height-Y' and 'Height-N'."),
        p(tags$b("Stratifying by the presence of a measurement."), " Set up to 2 measurements to Stratify to split the counted visits by whether they also have those measurements, for example 'Height-Y' and 'Height-N'. At least one other measurement must be set to Require. Only visits with every required measurement are counted, so the visits in the groups add up to the overall total, and a group with no visits is shown as 0. 'Total Measurements' counts the required measurements only. While any measurement is set to Stratify, these groups are the primary stratifier; no other primary stratifier can be set, but secondary stratifiers still work."),
        p("A measurement is present under the same rule as Require: its value must count as present and must not be removed by a filter. For example, if a height is removed by a filter on bin_exclude or on its m*_filter variable (see 3. Filters), and the visit still has every required measurement, the visit is counted in 'Height-N'."))
    ),

    # =============== TAB 2: Load & map data ===============
    tabPanel(
      "2. Load & map data",
      value = "map",

      br(),

      h4(class = "step-heading", "First, load data"),

      h5(class = "step-subheading", "Load your own data"),
      fileInput(
        "csv_file",
        "Choose .CSV File",
        accept = ".csv"
      ),
      div(class = "apply-status", style = "margin-top: -6px; margin-bottom: 12px;",
          tags$b("Do not upload real patient data."),
          " This is a test version for co-authors; use the demo data or synthetic data only."),

      h5(class = "step-subheading", "Or load synthetic demo dataset"),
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
        "Patient ID",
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
      helpText("Without a visit ID, there is at most one visit per patient per day. See Tab 1 (Visits)."),

      conditionalPanel(
        "input.data_format == 'long'",

        selectInput(
          "param_col",
          "Measurement type column",
          choices = NULL
        ),

        selectInput(
          "measurement_col",
          "Value column",
          choices = NULL
        )
      ),

      # Up to 5 measurements: code (long: measurement type value; semi-wide: column), label,
      # and what counts as present
      h5(class = "step-subheading", "Measurements"),
      helpText("Map up to 5 measurements; leave the rest blank. A blank label uses the value or column name."),
      fluidRow(class = "slot-header",
        column(2, ""),
        column(3, conditionalPanel("input.data_format == 'long'", tags$b("Measurement type value")),
                  conditionalPanel("input.data_format == 'semiwide'", tags$b("Column"))),
        column(3, tags$b("Label")),
        column(4, tags$b("Counts as present"))
      ),
      lapply(seq_len(n_slots), function(i) fluidRow(class = "slot-row",
        column(2, div(class = "slot-name", paste("Measurement", i))),
        column(3,
          conditionalPanel("input.data_format == 'long'",
            textInput(paste0("meas_code_", i), NULL, value = default_slot_codes[i], width = "100%")),
          conditionalPanel("input.data_format == 'semiwide'",
            selectInput(paste0("meas_col_", i), NULL, choices = c("None" = ""), width = "100%"))),
        column(3, textInput(paste0("meas_label_", i), NULL, value = default_slot_labels[i], width = "100%")),
        column(4, selectInput(paste0("meas_mode_", i), NULL, choices = present_modes, selected = "positive",
                              width = "100%"))
      )),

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
          span(class = "apply-hint", "Click \"Apply\" after any changes"),

          actionButton(
            "reset_all",
            "Reset Filters & Stratifiers",
            class = "btn-warning"
          ),

          uiOutput("apply_status"),

          hr(),

          h4("Measurements required"),

          p(class = "required-label", tags$b("Require:"), " each counted visit must have it. ", tags$b("Stratify:"),
            " compare visits with and without it (up to 2). ", tags$b("Neither:"), " not used."),
          # One Require / Stratify / Neither row per mapped measurement
          div(class = "compact-settings", uiOutput("measure_role_controls")),

          hr(),

          h4("Display Settings for Age/Time from event"),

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
            "Hover over each step's title or ? icon for help. See Tab 1 (Filters) for details and examples."
          ),

          div(
            class = "sidebar-step", title = "Click 'Add Filter' once for each filter. For each one, choose a variable and a filter type (Categorical/Binary, Continuous, Not Missing, Missing Only), then the values to keep. To filter on a measurement value, choose its m*_filter variable (for example, m1_filter for Measurement 1). Filters are lettered A, B, C... in the order they are added.",
            "1. Add all filters you may want to use", icon("circle-question", class = "help-icon")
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
            "2. Type the filter expression in the box (or use the buttons)", icon("circle-question", class = "help-icon")
          ),

          div(
            class = "sidebar-indent",
            textInput("boolean_expression", "Filter expression (blank = all filters joined by AND)", placeholder = "A AND (B OR NOT C)"),
            uiOutput("boolean_buttons"),
            div(style = "margin-top: 6px;", tags$b("Applied expression: "), textOutput("filter_expression", inline = TRUE))
          ),

          hr(),

          h4("Primary Stratifier"),

          # Hidden, not removed, while a measurement is set to Stratify, so the user's own choices are kept
          conditionalPanel("!output.presence_on", uiOutput("dynamic_stratifiers")),
          conditionalPanel("output.presence_on", uiOutput("presence_note")),
          checkboxInput("bar_marks", "Add lines and dots to the histogram bars", value = FALSE),

          br(),

          hr(),

          h4("Secondary Stratifiers"),

          helpText(
            "Select up to 2 secondary stratifiers for the multi-stratified table only."
          ),

          uiOutput("multi_strat_controls"),

          hr(),

          # Second Apply at the bottom; it clicks the top button, so there is one handler
          tags$button(
            id = "apply_filters_bottom", type = "button", class = "btn btn-default btn-primary",
            onclick = "document.getElementById('apply_filters').click();",
            "Apply all settings above"
          ),
          span(class = "apply-hint", "Click \"Apply\" after any changes")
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

  observeEvent(input$go_tab2, updateTabsetPanel(session, "main_tabs", selected = "map"))
  
  
  table_stratifiers <- reactiveVal(list())
  applied_table_stratifiers <- reactiveVal(list())
  
  stratifier <- reactiveVal(NULL)
  
  applied_stratifier <- reactiveVal(NULL)
  
  filter_count <- reactiveVal(0)
  filter_ui_state <- new.env()  # column + type each filter's shown values belong to (not reactive)
  apply_error <- reactiveVal(NULL)  # why the last Apply was rejected; NULL after a successful Apply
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
      params = c("m1", "m2"),
      presence = character(0),  # measurements set to Stratify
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

  # Measurement slots as currently set on Tab 2 (before Apply Mapping); mapped_slots() holds the set used at the
  # last Apply Mapping, so labels on Tab 3 always match the mapped data.
  current_slots <- reactive({
    by_slot <- function(prefix) vapply(seq_len(n_slots), function(i) input[[paste0(prefix, i)]] %||% "", character(1))
    codes <- if (identical(input$data_format, "semiwide")) by_slot("meas_col_") else by_slot("meas_code_")
    make_slots(codes, by_slot("meas_label_"), by_slot("meas_mode_"))
  })
  mapped_slots <- reactiveVal(NULL)

  # Require / Stratify / Neither for each mapped measurement as currently set on Tab 3 (before Apply)
  measure_roles <- reactive({
    ids <- as.character(mapped_slots()$id)
    vapply(setNames(ids, ids), function(id) input[[paste0("role_", id)]] %||% "neither", character(1))
  })
  pending_presence <- reactive(names(which(measure_roles() == "stratify")))

  # Every Apply Mapping redraws the rows with all measurements set to Require
  output$measure_role_controls <- renderUI({
    req(analysis_dat())
    s <- isolate(mapped_slots())
    lapply(seq_len(nrow(s)), function(k)
      radioButtons(paste0("role_", s$id[k]), s$label[k], choices = measure_roles_choices, selected = "require",
                   inline = TRUE))
  })

  # While a measurement is set to Stratify, the presence groups replace the user's primary stratifier
  presence_on <- reactiveVal(FALSE)
  observe(presence_on(length(pending_presence()) > 0))
  output$presence_on <- reactive(presence_on())
  outputOptions(output, "presence_on", suspendWhenHidden = FALSE)
  set_aside_text <- function(col) paste0("Your primary stratifier '", col, "' is set aside while a measurement is set to ",
                                         "Stratify. It comes back when none is.")
  observeEvent(presence_on(), {
    s <- stratifier()
    if (is.null(s)) return()
    showNotification(if (presence_on()) set_aside_text(s$col) else
      paste0("Your primary stratifier '", s$col, "' is back. Click Apply to use it."), type = "message", duration = 10)
  }, ignoreInit = TRUE)
  output$presence_note <- renderUI({
    req(presence_on())
    s <- stratifier()
    tagList(p("Filled in automatically: ", tags$b(presence_name(pending_presence(), mapped_slots()))),
            if (!is.null(s)) helpText(set_aside_text(s$col)))
  })

  # Columns currently picked in the mapping dropdowns, named by role (updates live, before Apply Mapping)
  mapped_roles <- reactive({
    roles <- c("Patient ID" = input$id_col %||% "",
               setNames(input$age_col %||% "", paste0(time_label(), " (days)")),
               "Visit ID" = input$visit_id_col %||% "")
    if (identical(input$data_format, "semiwide")) {
      s <- current_slots()
      roles <- c(roles, setNames(s$code, s$label))
    } else {
      roles <- c(roles, "Measurement type" = input$param_col %||% "", "Value" = input$measurement_col %||% "")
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

  # One-line check that the measurement type values or columns are recognized (whole file, not just the preview)
  output$recognized_rows <- renderText({
    d <- dat()
    s <- current_slots()
    fmt <- function(x) format(x, big.mark = ",")
    # Values that are not numbers (e.g. "5,1", "5.1 kg") are not counted in numeric slots; say how many, per slot.
    # Slots set to "any non-blank value" skip this check.
    unreadable_msg <- function(n_bad) {
      n_bad <- n_bad[n_bad > 0]
      if (!length(n_bad)) return("")
      paste0(" ", paste0(fmt(n_bad), " ", names(n_bad), ifelse(n_bad == 1, " value", " values"), collapse = ", "),
             " could not be read as numbers and will not be counted. Measurements must be numbers. Make sure to ",
             "use a period for decimals and remove units or other text.")
    }
    if (!nrow(s)) return("No measurements are mapped yet.")
    if (identical(input$data_format, "semiwide")) {
      s <- s[s$code %in% names(d), , drop = FALSE]
      if (!nrow(s)) return("No measurement columns are mapped yet.")
      n_ok <- vapply(seq_len(nrow(s)), function(k) sum(value_present(d[[s$code[k]]], s$mode[k])), numeric(1))
      n_bad <- setNames(vapply(seq_len(nrow(s)), function(k)
        if (s$mode[k] == "any") 0 else sum(unreadable_numbers(d[[s$code[k]]])), numeric(1)), s$label)
      paste0("Values recognized: ", paste0(s$label, " ", fmt(n_ok), collapse = ", "), ".", unreadable_msg(n_bad))
    } else {
      req(input$param_col, input$param_col %in% names(d))
      p <- as.character(d[[input$param_col]])
      n_rows <- vapply(s$code, function(cc) sum(p == cc, na.rm = TRUE), numeric(1))
      has_value <- isTRUE(input$measurement_col %in% names(d))
      n_bad <- setNames(vapply(seq_len(nrow(s)), function(k)
        if (s$mode[k] == "any" || !has_value) 0 else
          sum(unreadable_numbers(d[[input$measurement_col]]) & !is.na(p) & p == s$code[k]), numeric(1)), s$label)
      paste0("Rows recognized: ", paste0(s$label, " ", fmt(n_rows), collapse = ", "),
             ", other ", fmt(length(p) - sum(n_rows)), ".", unreadable_msg(n_bad))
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

    # Stratify goes back to Neither; Require is not a filter or stratifier, so it stays
    for (id in pending_presence()) updateRadioButtons(session, paste0("role_", id), selected = "neither")
    p <- applied_presentation()
    p$presence <- character(0)
    applied_presentation(p)

  })
  
  
  
  strat_data <- reactive({
    
    mapped <- analysis_dat()
    
    if (!is.null(mapped)) {
      mapped
    } else {
      dat()
    }
    
  })
  
  # Applied presence stratification: measurement ids (none if not in use)
  applied_presence <- reactive(applied_presentation()$presence)

  active_stratifier <- reactive({

    if (length(applied_presence())) return(presence_name(applied_presence(), mapped_slots()))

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
            choices = setdiff(names(analysis_dat()), c(names(slot_filter_cols), internal_cols)),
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

            # No level checkboxes: secondary strata split the shared cohort and never exclude visits
            NULL

          }
          
        })
        
      })
      
    }
    
  })
  
  
  # Multi-stratified results: stratum columns and numbers; NULL if nothing is stratified
  multi_stratified_numbers <- reactive({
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
      if (col %in% cols || !col %in% names(qualifying_data())) next
      msg <- stratifier_conflict(qualifying_data(), col)
      validate(need(is.null(msg), msg))
      d <- set_visit_value(d, qualifying_data(), col)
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
    groups <- distinct(as.data.frame(d)[cols])
    # Every presence group is listed for each combination of secondary strata, with 0 if it has no visits
    if (length(applied_presence()))
      groups <- distinct(merge(setNames(data.frame(stratum_levels()), primary), groups[cols[-1]], by = NULL))
    # Same stratum order as the primary table: numeric, "< x" before "≥ x", Missing last; presence groups in fixed order.
    ord <- do.call(order, lapply(cols, function(cl) {
      v <- as.character(groups[[cl]])
      match(v, if (identical(cl, primary)) stratum_levels() else order_strata(v))
    }))
    groups <- groups[ord, , drop = FALSE]
    rows <- lapply(seq_len(nrow(groups)), function(i)
      summary_for_visits(semi_join(d, groups[i, , drop = FALSE], by = cols)))
    overall <- setNames(as.data.frame(as.list(rep("Overall", length(cols)))), cols)
    list(strata = bind_rows(overall, mutate(groups, across(everything(), as.character))),
         numbers = add_pct(bind_rows(summary_for_visits(d), rows)))
  })

  multi_stratified_table <- reactive({
    m <- multi_stratified_numbers()
    if (is.null(m)) return(NULL)
    cbind(m$strata, display_summary(m$numbers))
  })

  output$multi_strat_summary <- renderDT({
    
    req(multi_stratified_table())
    
    summary_datatable(multi_stratified_table())
    
  })
  observeEvent(input$add_stratifier, {
    
    d <- strat_data()
    
    req(d)
    req(ncol(d) > 0)
    
    cols <- setdiff(names(d), c(names(slot_filter_cols), internal_cols))
    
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
        choices = setdiff(names(d), c(names(slot_filter_cols), internal_cols)),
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
      problem <- roles_problem(measure_roles())
      if (!is.null(problem)) stop(problem)
      s <- if (length(pending_presence())) NULL else stratifier()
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
        params = names(which(measure_roles() == "require")),
        presence = pending_presence(),
        age_axis_unit = input$age_axis_unit,
        hist_binwidth = input$hist_binwidth,
        x_axis_frequency = input$x_axis_frequency,
        bar_marks = isTRUE(input$bar_marks)
      )
    )
    applied_filters(enabled)
    applied_tree(tree)
    applied_table_stratifiers(
      isolate(table_stratifiers())
    )
    
    settings <- if (length(pending_presence())) NULL else stratifier()

    if (is.null(settings)) {

      applied_stratifier(NULL)
      
    } else {

      # Use only ticks that belong to the current column; ticks left over from an earlier column are ignored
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
          # column's defaults. Values are read with isolate() so typing does not redraw the control.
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
          
          # A text measurement filter column (slot set to "any non-blank value") defaults to Categorical
          if (use_range && !is.numeric(x) && colname %in% names(slot_filter_cols)) {
            updateSelectInput(session, paste0("filter_type_", my_i), selected = "cat")
            return(NULL)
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
                    # A text measurement filter column cannot be continuous
                    if (colname %in% names(slot_filter_cols) && !is.numeric(x))
                      "Use a Not Missing or Missing Only filter, or choose another variable."
                    else "Use a continuous filter or choose another variable."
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
  time_label <- reactive(if (identical(input$time_label, "event")) "Time from event" else "Age")

  # New units start from widths that suit them: bar width, axis label spacing
  observeEvent(input$age_axis_unit, {
    w <- switch(input$age_axis_unit, days = c(30, 365), months = c(1, 12), years = c(1, 5))
    updateNumericInput(session, "hist_binwidth", value = w[1])
    updateNumericInput(session, "x_axis_frequency", value = w[2])
  }, ignoreInit = TRUE)

  observeEvent(input$time_label, {
    updateSelectInput(session, "age_col", label = paste0(if (time_label() == "Age") "Visit Age" else "Time from event", " (Days)"))
  }, ignoreInit = TRUE)

  analysis_dat <- eventReactive(input$apply_mapping, {
    
    req(dat())
    req(input$data_format)
    req(input$id_col)
    req(input$age_col)
    
    d <- dat()

    visit_id_source <- input$visit_id_col

    slots <- current_slots()
    aliases <- setNames(slots$code, slots$label)
    problem <- mapping_problem(d, input$age_col, aliases, input$data_format,
                               param_col = if (input$data_format == "long") input$param_col %||% "",
                               detected = detected_format())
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
        mutate(subjid = .data[[input$id_col]], agedays = .data[[input$age_col]]) %>%
        map_measures("long", slots, type_col = input$param_col, value_col = input$measurement_col)
    } else {
      out <- d %>%
        mutate(subjid = .data[[input$id_col]], agedays = .data[[input$age_col]]) %>%
        select(subjid, agedays, everything()) %>%
        map_measures("semiwide", slots)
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
          # Without a Visit ID, a visit is a subject + whole day of age
          visit_id = as.character(floor(agedays))
        )
    }
    
    mapped_filename(data_source()$name)
    mapped_slots(slots)
    out %>%
      mutate(
        age_days = agedays,
        age_months = agedays / 30.4375,
        age_years = agedays / 365.25
      ) %>%
      add_measure_filter_cols(slots)
  })
  
  observeEvent(input$apply_mapping, {
    req(analysis_dat())
    showNotification("Mapping applied successfully.", type = "message")
    # Every mapped measurement starts as Require (the rows are redrawn by measure_role_controls)
    p <- applied_presentation()
    p$params <- mapped_slots()$id
    p$presence <- character(0)
    applied_presentation(p)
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
                  choices = setdiff(names(analysis_dat()), internal_cols),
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
        "CoAvail_Histogram_",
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
    "Visit Availability Summary: ", required_label(applied_presentation()$params, mapped_slots()), " (Primary Stratifier Only)"))
  output$multi_table_heading <- renderText(paste0(
    "Multi-Stratified Summary: ", required_label(applied_presentation()$params, mapped_slots()), " (Primary and Secondary Stratifiers)"))
  # Show the multi-stratified section only after a secondary stratifier has been applied.
  output$has_secondary_strat <- reactive(length(applied_table_stratifiers()) > 0)
  outputOptions(output, "has_secondary_strat", suspendWhenHidden = FALSE)

  # Sheets of the Excel file: analysis-ready tables starting at row 1, then Metadata
  export_sheets <- function() {
    main <- stratified_numbers()
    sheets <- list("Visit Summary" = export_table(main$strata, main$numbers),
                   "Visits per Patient" = visit_count_numbers())
    if (length(applied_table_stratifiers())) {
      multi <- multi_stratified_numbers()
      # A short name for the presence column; Metadata lists the measurements
      if (length(applied_presence())) names(multi$strata)[1] <- "presence"
      sheets[["Multi-Stratified"]] <- export_table(multi$strata, multi$numbers)
    }
    c(sheets, list("Metadata" = metadata_table()))
  }

  output$download_strat_table <- downloadHandler(
    
    filename = function() {
      paste0("CoAvail_Summary_Tables_", Sys.Date(), ".xlsx")
    },
    
    content = function(file) {
      
      writexl::write_xlsx(export_sheets(), file)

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
      choices = c("None (one visit per day)" = "", cols),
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
    
    # Semi-wide measurement columns: slots 1 and 2 start on a weight and a height column if there is one
    # (growthcleanr-style defaults); the other slots start at None.
    starts <- c(grep("weight", cols, ignore.case = TRUE, value = TRUE)[1],
                grep("height", cols, ignore.case = TRUE, value = TRUE)[1])
    for (i in seq_len(n_slots)) {
      updateSelectInput(
        session,
        paste0("meas_col_", i),
        choices = c("None" = "", cols),
        selected = if (i <= 2 && !is.na(starts[i])) starts[i] else ""
      )
    }
    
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
    items <- c("Measurements required", "Filter expression", "Filter definitions")
    if (length(applied_presence())) items <- append(items, "Stratified by presence of", after = 1)
    lines <- paste0(items, ": ", m$Value[match(items, m$Item)])
    paste(strwrap(lines, 110, exdent = 4), collapse = "\n")
  })

  # Why nothing is shown: no measure ticked, a required measure with no usable rows, or the settings
  empty_message <- reactive({
    params <- applied_presentation()$params
    if (!length(params)) return("Set at least one measurement to Require under 'Measurements required', then click 'Apply all settings below'.")
    d <- analysis_dat()
    have <- unique(d$.meastype[d$.present])
    missing <- setdiff(params, have)
    if (length(missing)) {
      what <- paste(slot_label(missing, mapped_slots()), collapse = " or ")
      return(paste0("No rows are mapped to ", what, ". Check the ", what, " measurement type value (or column) and ",
                    "'Counts as present' on Tab 2."))
    }
    paste0("No visits meet the current settings. ",
           if (length(params) > 1) "No visit may have every required measurement; try changing some to Neither. ",
           "Check 'Measurements required', the filters, and the measurements mapped on Tab 2.")
  })

  stratified_plot_obj <- reactive({
    
    presentation <- applied_presentation()
    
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
      
      plot_dat <- d %>% transmute(age_plot = .visit_age / age_div)
      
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
            title = paste(time_label(), "distribution"),
            x = age_label,
            y = "Count",
            caption = plot_caption()
          ) +
          theme_minimal(base_size = 14)
        
      )
    }
    
    plot_dat <- d %>% filter(!is.na(.strat_group)) %>%
      transmute(age_plot = .visit_age / age_div, group = .strat_group)

    n_groups <- n_distinct(plot_dat$group)
    if (n_groups > length(strat_colors)) {
      # Too many groups to color: draw all visits in one color and say why (the table still shows every stratum)
      msg <- paste0("The histogram can show up to ", length(strat_colors), " groups, but '", strat_col,
                    "' has ", n_groups, ", so it is shown without groups. Choose up to ", length(strat_colors),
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
    # Each group keeps its color, and stays in the legend, even if a presence group has no visits
    group_levels <- if (length(applied_presence())) stratum_levels() else order_strata(plot_dat$group)
    plot_dat$group <- factor(plot_dat$group, levels = group_levels)

    plot_title <- if (length(applied_presence())) paste0("By ", sub("^P", "p", strat_col)) else
      paste0("All Levels of ", strat_col)
    
    ggplot(
      plot_dat,
      aes(
        x = age_plot,
        fill = group
      )
    ) +
      # Black outlines keep the groups apart in grayscale; empty bars are dropped so they leave no line at 0
      stat_bin(
        geom = if (isTRUE(presentation$bar_marks)) GeomMarkedBar else "bar",
        binwidth = presentation$hist_binwidth,
        position = "stack",
        color = "black",
        linewidth = 0.3,
        drop = "all",
        show.legend = TRUE
      ) +
      scale_x_continuous(
        breaks = scales::breaks_width(
          presentation$x_axis_frequency
        )
      ) +
      scale_fill_manual(
        values = setNames(strat_color_values(length(group_levels)), group_levels),
        drop = FALSE
      ) +
      labs(
        title = paste0(plot_title, " (Visits)"),
        x = age_label,
        y = "Count",
        fill = strat_col,
        caption = plot_caption()
      ) +
      theme_minimal(base_size = 14) +
      theme(
        legend.position = "bottom",
        plot.title = element_text(face = "bold")
      ) +
      # Presence group names are long: title above the keys, at most 2 groups per row
      if (length(applied_presence())) list(
        guides(fill = guide_legend(ncol = 2)),
        theme(legend.title.position = "top", legend.byrow = TRUE)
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
               "Measurements required", "Stratified by presence of", "Measurement definitions"),
      Value = c(mapped_filename(),
                if (is.null(tree)) "None" else boolean_label(tree),
                if (length(filters)) paste(vapply(filters, describe_filter, character(1)), collapse = "; ") else "None",
                if (length(applied_presence())) active_stratifier() else describe_strat(applied_stratifier()),
                if (length(secondary)) paste(vapply(secondary, function(spec) { spec$levels <- NULL; describe_strat(spec) }, character(1)), collapse = "; ") else "None",
                required_label(applied_presentation()$params, mapped_slots()),
                if (length(applied_presence())) paste(slot_label(applied_presence(), mapped_slots()), collapse = ", ") else "None",
                slot_definitions(mapped_slots())),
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
    q <- qualifying_data()
    settings <- applied_stratifier()
    msg <- stratifier_conflict(q, settings$col)
    validate(need(is.null(msg), msg))
    d <- q %>% distinct(subjid, visit_id) %>%
      inner_join(visit_start_ages(analysis_dat()), by = c("subjid", "visit_id"))
    if (length(applied_presence())) {
      d$.strat_group <- presence_groups(d, filtered_dat(), applied_presence(), mapped_slots())
    } else if (!is.null(settings)) {
      d <- set_visit_value(d, q, settings$col)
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
      # everywhere, so Overall = the sum of the strata shown.
      if (!isTRUE(settings$continuous) && !is.null(settings$levels))
        d <- d %>% filter(.strat_group %in% c(setdiff(settings$levels, "Missing"), "Missing"))
      if (identical(settings$include_missing, FALSE))
        d <- d %>% filter(.strat_group != "Missing")
    }
    d
  })
  
  # Primary strata in display order. Presence groups are all listed, including any with no visits.
  stratum_levels <- reactive({
    if (length(applied_presence())) presence_levels(applied_presence(), mapped_slots())
    else order_strata(visit_records()$.strat_group)
  })

  histogram_data <- reactive({
    semi_join(qualifying_data(), visit_records(), by = c("subjid", "visit_id"))
  })
  
  summary_for_visits <- function(visits) {
    summary_numbers(semi_join(histogram_data(), visits,
                              by = c("subjid", "visit_id")), applied_presentation()$params)
  }

  # Primary table: stratum columns and numbers, Overall first
  stratified_numbers <- reactive({
    d <- visit_records()
    col <- active_stratifier()
    groups <- if (is.null(col)) character(0) else stratum_levels()
    rows <- lapply(groups, function(g) summary_for_visits(filter(d, .strat_group == g)))
    list(strata = data.frame(stratifier = c("Overall", rep(col, length(groups))), stratum = c("Overall", groups)),
         numbers = add_pct(bind_rows(summary_for_visits(d), rows)))
  })

  stratified_table <- reactive({
    s <- stratified_numbers()
    # No percentages without a stratifier. Presence group names ("Height-Y") already say what they are.
    if (is.null(active_stratifier())) s$numbers <- select(s$numbers, -pct_patients, -pct_visits)
    label <- if (length(applied_presence())) s$strata$stratum else paste0(s$strata$stratifier, ": ", s$strata$stratum)
    label[1] <- "Overall"
    cbind(Stratum = label, display_summary(s$numbers))
  })

  # Patients with at least 1-5 visits, out of patients with at least one
  visit_count_numbers <- reactive({
    n_visits <- visit_records() %>% count(subjid, name = "n_visits") %>% pull(n_visits)
    n <- vapply(1:5, function(x) sum(n_visits >= x), integer(1))
    data.frame(min_visits = 1:5, n_patients = n, pct_patients = pct_of(n, length(n_visits)))
  })

  visit_count_table <- reactive({
    v <- visit_count_numbers()
    result <- as.data.frame(as.list(paste0(comma(v$n_patients), " (", sprintf("%.1f", v$pct_patients), "%)")))
    names(result) <- paste0("≥", v$min_visits)
    result
  })


  output$visit_summary_stratified <- renderDT({
    
    req(stratified_table())
    
    summary_datatable(stratified_table(), selection = "single")
    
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
