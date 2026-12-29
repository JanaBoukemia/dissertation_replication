# Number formats and Word tables shared by all chapters of the dissertation.
# This file is identical in the replication packages of Chapters 2, 3 and 4;
# change it in all three or not at all. Needs dplyr, flextable and officer, and
# fig_width_text and table_dir (dissertation_style.R and 00_Setup.R).

# Number formats ---------------------------------------------------------------
# Values that can exceed 1 (b, SE, means, MAE, t) keep the leading zero; values
# that cannot (r, p, R2, precision, recall) drop it. Three decimals for
# coefficients and correlations, two for means, one for percentages and
# percentage points. Negative values use a true minus sign.

fmt_num <- function(x, digits = 3) {
  out <- formatC(abs(x), format = "f", digits = digits)
  out <- ifelse(round(x, digits) < 0, paste0("−", out), out)
  ifelse(is.na(x), "", out)
}
fmt_nz   <- function(x, digits = 3) sub("^(−?)0\\.", "\\1.", fmt_num(x, digits))
fmt_p    <- function(p) ifelse(is.na(p), "", ifelse(p < .001, "< .001", fmt_nz(p, 3)))
fmt_p_eq <- function(p) ifelse(p < .001, "p < .001", paste0("p = ", fmt_nz(p, 3)))
fmt_pct  <- function(x, digits = 1) {
  ifelse(is.na(x), "", paste0(formatC(x, format = "f", digits = digits), "%"))
}
fmt_pp   <- function(x) fmt_num(100 * x, 1)
fmt_int  <- function(x) ifelse(is.na(x), "", formatC(x, format = "d", big.mark = ","))
fmt_ci   <- function(lo, hi, f = fmt_nz, ...) paste0("[", f(lo, ...), ", ", f(hi, ...), "]")
fmt_msd  <- function(x) paste0(fmt_num(mean(x, na.rm = TRUE), 2), " (", fmt_num(sd(x, na.rm = TRUE), 2), ")")

stars <- function(p) {
  case_when(p < .001 ~ "***", p < .01 ~ "**", p < .05 ~ "*", p < .10 ~ "†", TRUE ~ "")
}
stars_note <- "† p < .10, * p < .05, ** p < .01, *** p < .001."


# Font sizes of all tables (the Word macro uses the same sizes)
table_font_size <- 11
note_font_size  <- 10


# Table layout -----------------------------------------------------------------
# Times New Roman, booktabs lines, 11 pt body, 10 pt note, text left-aligned,
# numbers right-aligned, header cells aligned at the bottom, full text width.
# After pasting into Word, FormatDissertationTables (Word/FormatDissertationTables.bas)
# removes what Word adds from its own "Standard" style (indent, 1.5 spacing).

add_note <- function(ft, note) {
  para <- if (inherits(note, "paragraph")) note else as_paragraph(as_i("Note. "), note)
  ft %>%
    add_footer_lines(para) %>%
    fontsize(size = note_font_size, part = "footer") %>%
    font(fontname = "Times New Roman", part = "footer") %>%
    align(align = "left", part = "footer")
}

numeric_like <- function(x) {
  x <- trimws(as.character(x))
  x <- x[!is.na(x) & x != ""]
  length(x) > 0 && all(grepl("^[0-9.<\\[(−—-]", x))
}

make_table <- function(df, caption, note = NULL, labels = NULL, width = fig_width_text) {
  right_cols <- which(vapply(df, numeric_like, logical(1)))
  right_cols <- right_cols[right_cols > 1]
  ft <- flextable(df)
  if (!is.null(labels)) ft <- set_header_labels(ft, values = labels)
  ft <- ft %>%
    theme_booktabs() %>%
    fontsize(size = table_font_size, part = "all") %>%
    align(align = "left", part = "all") %>%
    align(j = right_cols, align = "right", part = "all") %>%
    valign(valign = "center", part = "body") %>%
    valign(valign = "bottom", part = "header") %>%
    font(fontname = "Times New Roman", part = "all") %>%
    padding(padding.top = 3, padding.bottom = 3, padding.left = 6, padding.right = 6, part = "all") %>%
    line_spacing(space = 1, part = "all") %>%
    set_caption(caption)
  # Columns as wide as their content, then stretched to the full text width.
  # Wide tables get less space between columns first, so that nothing wraps.
  w <- dim_pretty(ft, part = "all")$widths
  if (sum(w) > width) {
    ft <- padding(ft, padding.left = 2, padding.right = 2, part = "all")
    w  <- dim_pretty(ft, part = "all")$widths
  }
  ft <- ft %>%
    width(width = w * width / sum(w)) %>%
    set_table_properties(layout = "fixed")
  if (!is.null(note)) ft <- add_note(ft, note)
  ft
}

# Second header row above groups of columns, e.g. spanner(ft, c("", "Warmth", "Competence"), c(1, 2, 2))
spanner <- function(ft, values, widths) {
  ft %>%
    add_header_row(values = values, colwidths = widths) %>%
    fontsize(size = table_font_size, part = "header") %>%
    align(i = 1, align = "center", part = "header") %>%
    hline_top(border = fp_border(width = 1), part = "header") %>%
    hline(i = 1, j = which(rep(values, widths) != ""), border = fp_border(width = 0.5), part = "header")
}

# Thin line under row i of the body (e.g. between coefficients and N/R2)
rule_below <- function(ft, i) hline(ft, i = i, border = fp_border(color = "grey60", width = 0.5))

write_tables <- function(file, ...) {
  tables <- list(...)
  doc <- read_docx()
  for (i in seq_along(tables)) {
    if (i > 1) doc <- body_add_par(doc, "")
    # header rows added after make_table() get the same font
    doc <- body_add_flextable(doc, font(tables[[i]], fontname = "Times New Roman", part = "all"))
  }
  print(doc, target = file.path(table_dir, file))
  message("Exported: ", file)
}


# Regression tables ---------------------------------------------------------------
# One column per model. Each cell holds the coefficient with stars and the
# standard error below it. `terms` is a named vector (model term = row label)
# and sets the row order; a term that is not in a model is shown as "—".

coef_cell <- function(model, term) {
  s <- summary(model)$coefficients
  if (!term %in% rownames(s)) return("—")
  paste0(fmt_num(s[term, "Estimate"]), stars(s[term, "Pr(>|t|)"]),
         "\n(", fmt_num(s[term, "Std. Error"]), ")")
}

reg_table <- function(models, terms) {
  coefs <- tibble(Term = unname(terms))
  for (m in names(models)) coefs[[m]] <- vapply(names(terms), function(t) coef_cell(models[[m]], t), "")
  fits <- tibble(Term = c("N", "R²"))
  for (m in names(models)) {
    fits[[m]] <- c(fmt_int(nobs(models[[m]])), fmt_nz(summary(models[[m]])$r.squared))
  }
  bind_rows(coefs, fits)
}

reg_ft <- function(models, terms, caption, note, labels = NULL) {
  make_table(reg_table(models, terms), caption, note, labels = labels) %>%
    rule_below(length(terms))
}
