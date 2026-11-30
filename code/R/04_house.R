# Step 4. House look of the exhibits: the chart colours of the report (a few deliberate colours, as in the editions before), the chart theme
# with black x and y axes, number formats, and the helpers that write the numbers behind every exhibit to outputs/tables/ (the ggplot wrapper,
# addXL and ex_tab). Reads R/arc_style.R (through R/02_setup.R) and the objects of R/03_load.R; writes nothing by itself.

## ---- House chart theme (black x and y axes, no grid) from R/arc_style.R; the report keeps its own restrained colours -----------------
th   <- function(b = 12) theme_arc(b)
NAVY <- "#1e3a5f"; BLUE <- "#2d5a9e"; RED <- "#dc2626"; AMBER <- "#d97706"
TEAL <- "#0f766e"; GREY <- "#6b7280"; GREEN <- "#16a34a"; PURPLE <- "#7c3aed"; ORANGE <- "#ea580c"
COLS7 <- c(NAVY, BLUE, TEAL, AMBER, RED, PURPLE, GREY)

fmt <- function(x) formatC(round(x), format = "d", big.mark = ",")
pctn <- function(x, d = 1) formatC(x, format = "f", digits = d, big.mark = ",")   # a number with decimals and no per cent sign (table cells)
yrx <- function() scale_x_continuous(breaks = 2015:2024, labels = function(x) paste0("'", substr(x, 3, 4)))
# JKN members at year end, as used by every edition of the report (the 2024 figure has no published source on disk, see Methods)
denom <- tibble::tibble(yr = 2015:2024, jkn = c(156.79, 171.94, 187.98, 208.05, 224.15, 222.46, 235.72, 248.77, 267.31, 277.86) * 1e6)
jkn24 <- denom$jkn[denom$yr == 2024]
per100k <- function(wt, yr) { d <- denom$jkn[match(yr, denom$yr)]; round(wt / d * 1e5, 0) }

## ---- Companion tables: every exhibit writes the numbers it shows to outputs/tables/<name>.csv ---------------------------------------
`%||%` <- function(a, b) if (is.null(a) || !length(a) || (length(a) == 1 && is.na(a))) b else a
XL <- list(); .fign <- list()
addXL <- function(name, df) {
  d <- as.data.frame(df); d[] <- lapply(d, function(c) if (is.factor(c)) as.character(c) else c)
  XL[[name]] <<- d
  utils::write.csv(d, file.path(OUT_DIR, "tables", paste0(name, ".csv")), row.names = FALSE)
  invisible(df) }
.fig_csv <- function(data) {                       # writes the data of the figure of the current chunk to outputs/tables/<label>_fig<n>.csv
  lab <- sub("^fig-", "", knitr::opts_current$get("label")); if (is.null(lab) || !length(lab)) lab <- "fig"
  .fign[[lab]] <<- (.fign[[lab]] %||% 0L) + 1L
  addXL(paste0(lab, "_fig", .fign[[lab]]), data) }
ggplot <- function(data = NULL, mapping = ggplot2::aes(), ..., environment = parent.frame()) {
  if (is.data.frame(data)) .fig_csv(data)
  ggplot2::ggplot(data, mapping, ..., environment = environment) }

## ---- A table of the paper: the data it shows go to outputs/tables/<name>.csv and the workbook; the table is a pipe table -----------
## `data` is written as it stands (before any formatting); `digits` names the columns shown with a fixed number of decimals and a
## thousands separator; `labels` renames columns for the reader; numeric columns are right-aligned, text columns left-aligned.
ex_tab <- function(data, name, labels = NULL, digits = NULL, show = NULL, right = NULL) {
  addXL(name, data)
  d <- as.data.frame(data, check.names = FALSE); d[] <- lapply(d, function(c) if (is.factor(c)) as.character(c) else c)
  if (!is.null(show)) d <- d[, show, drop = FALSE]
  align <- ifelse(vapply(d, is.numeric, logical(1)) | names(d) %in% right, "r", "l")
  for (cn in names(d)) if (is.numeric(d[[cn]]))                   # fixed decimals where named, otherwise as stored (years, counts)
    d[[cn]] <- if (cn %in% names(digits)) ifelse(is.na(d[[cn]]), "-", formatC(d[[cn]], format = "f", digits = digits[[cn]], big.mark = ","))
               else ifelse(is.na(d[[cn]]), "-", as.character(d[[cn]]))
  if (!is.null(labels)) names(d)[match(names(labels), names(d))] <- unlist(labels)
  knitr::kable(d, format = "pipe", align = align, row.names = FALSE)
}
