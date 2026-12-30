# 00_functions_tables.R -- Helpers for the LaTeX tables and the numbers quoted in the text. Sourced by 16_tables.R.
# Input:  output/estimates/*.csv (through the functions)
# Output: tab_*.tex, numbers.tex (through the functions)

# ------------------------------------------------------------------------------
# 1. Read results and format numbers
# ------------------------------------------------------------------------------
# Table name -> data.table read from output/estimates
rd_ <- function(x) fread(file.path(EST, paste0(x, ".csv")))
# Number -> LaTeX text with d decimals (halves rounded up); NA -> empty
f <- function(x, d = 2) {
  ifelse(
    is.na(x),
    "",
    paste0(
      ifelse(x < 0 & round(x, d) != 0, "$-$", ""),
      formatC(floor(abs(x) * 10^d + .5 + 1e-9) / 10^d, format = "f", digits = d, big.mark = "{,}")
    )
  )
}
# p-value -> significance stars
st <- function(p) {
  fifelse(
    is.na(p),
    "",
    fcase(
      p < .01 , "\\textsuperscript{***}" , p < .05 , "\\textsuperscript{**}" , p < .1 , "\\textsuperscript{*}" ,
      default = ""
    )
  )
}
# Standard error in parentheses; interval in brackets
se <- function(x, d = 2) ifelse(is.na(x), "", paste0("(", f(x, d), ")"))
ci <- function(a, b, d = 2) paste0("[", f(a, d), ", ", f(b, d), "]")
SIG <- "*~$p<0.10$, **~$p<0.05$, ***~$p<0.01$."

# ------------------------------------------------------------------------------
# 2. Write one LaTeX table
# ------------------------------------------------------------------------------
# In: label, caption, alignment, header, rows, note. Out: TX/tab_<name>.tex
# number of columns of an alignment string, p{} columns included
ncols <- function(align) nchar(gsub("\\{[^}]*\\}", "", align))
tab <- function(name, caption, align, head, rows, note, size = "\\small") {
  # rows: character vectors; "MID" = rule; a row that starts with "" belongs to the row above
  b <- character()
  for (i in seq_along(rows)) {
    r <- rows[[i]]
    if (identical(r, "MID")) {
      b <- c(b, "\\midrule")
      next
    }
    if (length(r) == 1) {
      b <- c(b, sprintf("\\multicolumn{%d}{l}{\\textit{%s}} \\\\", ncols(align), r), "\\rowsep")
      next
    }
    stopifnot(length(r) == ncols(align))
    b <- c(b, paste0(paste(r, collapse = " & "), " \\\\"))
    nx <- if (i < length(rows)) rows[[i + 1]] else NULL
    if (!is.null(nx) && !identical(nx, "MID") && r[1] != "" && length(nx) > 1 && nx[1] == "") {
      next
    }
    if (!is.null(nx) && !identical(nx, "MID")) b <- c(b, "\\rowsep")
  }
  dir.create(TX, FALSE, TRUE)
  writeLines(
    c(
      "\\begin{table}",
      "\\centering",
      sprintf("\\caption{%s}\\label{tab:%s}", caption, name),
      size,
      sprintf("\\begin{tabular}{%s}", align),
      "\\toprule",
      head,
      "\\midrule",
      b,
      "\\bottomrule",
      "\\end{tabular}",
      sprintf("\\par\\vspace{3pt}\\parbox{\\linewidth}{\\footnotesize \\textit{Notes:} %s}", note),
      "\\end{table}"
    ),
    file.path(TX, paste0("tab_", name, ".tex")),
    useBytes = TRUE
  )
}

# ------------------------------------------------------------------------------
# 3. Numbers quoted in the text
# ------------------------------------------------------------------------------
NUMS <- list()
# Store one value under key k
num <- function(k, v) {
  stopifnot(length(v) == 1, !is.na(v))
  NUMS[[k]] <<- v
}
# Write the stored values as \resdef macros
save_num <- function() {
  writeLines(
    sprintf("\\resdef{%s}{%s}", names(NUMS), unlist(NUMS)),
    file.path(TAB, "numbers.tex"),
    useBytes = TRUE
  )
  cat(length(NUMS), "numbers written\n")
}
