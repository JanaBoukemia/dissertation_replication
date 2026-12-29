# Figure style shared by all chapters. The same meaning always gets the same
# color: navy = women or the women-related level, grey = men or the reference level.
library(ggplot2)
library(scales)
library(grid)

# ---- COLOR PALETTE ----------------------------------------------------------
color_women <- "#1a3a6b"
color_men   <- "#b0b8c8"
color_other <- "#E0E0E0"
color_ci    <- "grey80"
color_line  <- "black"
color_text  <- "black"

# ---- PARTY COMMITMENT COLORS (High vs. Low, H3) -----------------------------
color_high_commitment <- "#2C6E6A"
color_low_commitment  <- "#A8CEC9"

commitment_fill <- c("High" = color_high_commitment, "Low" = color_low_commitment)

party_colors <- c(
  "Labour"       = "#E4003B",
  "Conservative" = "#0087DC",
  "Lib Dem"      = "#FAA61A",
  "SNP"          = "#FDF38E",
  "Other"        = "#888888"
)

gender_fill_mp    <- c("Women MPs" = color_women, "Men MPs" = color_men)
gender_fill_short <- c("Women" = color_women, "Men" = color_men)
face_fill         <- c("Women's Faces" = color_women, "Men's Faces" = color_men)
pq_fill           <- c("Women-Specific" = color_women, "Other PQs" = color_other)

# ---- COUNTRY COLORS ----------------------------------------------------------
# Kept apart from navy/grey so the country contrast is not read as women/men.
color_ch     <- "slategray4"
color_de     <- "cadetblue3"
country_cols <- c("Switzerland" = color_ch, "Germany" = color_de)

# ---- TYPOGRAPHY SIZES (ggplot units) ----------------------------------------
size_title    <- 16
size_subtitle <- 18
size_strip    <- 18
size_axis_t   <- 18
size_axis_x   <- 16
size_legend_t <- 18
size_legend_x <- 16
size_caption  <- 14
size_pct      <- 6

# ---- GEOM SIZES -------------------------------------------------------------
point_size   <- 3.5
point_alpha  <- 0.7
line_width   <- 1.2
bar_width    <- 0.6
ribbon_alpha <- 1

# ---- FIGURE WIDTHS ---------------------------------------------------------
fig_width_text <- 6.3
fig_width_full <- 8.3

# ---- SHARED THEME -----------------------------------------------------------
theme_pixels <- function() {
  theme_minimal(base_size = size_axis_x) +
    theme(
      plot.title         = element_text(hjust = 0.5, face = "bold",
                                        size = size_title, color = color_text,
                                        margin = margin(b = 8, t = 4)),
      plot.subtitle      = element_text(hjust = 0.5, size = size_subtitle,
                                        face = "plain", color = color_text,
                                        margin = margin(b = 8)),
      strip.text         = element_text(face = "bold", size = size_strip,
                                        color = color_text,
                                        margin = margin(t = 4, b = 4)),
      axis.title.x       = element_text(size = size_axis_t, face = "plain",
                                        color = color_text,
                                        margin = margin(t = 8)),
      axis.title.y       = element_text(size = size_axis_t, face = "plain",
                                        color = color_text,
                                        margin = margin(r = 10)),
      axis.text.x        = element_text(size = size_axis_x, face = "plain",
                                        color = color_text),
      axis.text.y        = element_text(size = size_axis_x, face = "plain",
                                        color = color_text),
      legend.title       = element_text(size = size_legend_t, face = "plain",
                                        color = color_text),
      legend.text        = element_text(size = size_legend_x, face = "plain",
                                        color = color_text),
      legend.key.size    = unit(0.9, "cm"),
      legend.position    = "bottom",
      plot.caption       = element_text(size = size_caption, face = "plain",
                                        color = color_text, hjust = 1,
                                        margin = margin(t = 6)),
      plot.margin        = margin(t = 10, r = 14, b = 8, l = 14),
      panel.grid.major.x = element_blank()
    )
}

pct_axis <- function() scales::percent_format(accuracy = 1)

# ---- EFFECT PLOTS (AMCEs and marginal means) ---------------------------------

# ---- LEVEL COLORS: same logic for every attribute ---------------------------
# reference / no appeal -> grey, "neutral" level -> mid blue,
# women-related level   -> navy (= color_women)
color_ref <- "grey60"
color_mid <- "#5b7db1"

level_cols <- c(
  # Chapter 3: MP gender
  "Women MPs"     = color_women,
  "Men MPs"       = color_men,
  # Chapter 3: issue-based appeals
  "No appeal"     = color_ref,
  "General topic" = color_mid,
  "Women's topic" = color_women,
  # Chapter 3: identity-based appeals
  "Depicts men"   = color_mid,
  "Depicts women" = color_women
)

# ---- Recode cregg level names into display labels ---------------------------
label_levels <- function(level) {
  lv <- sub("^(gender|att1|att2)_", "", as.character(level))
  dplyr::recode(lv,
    "female"        = "Women MPs",
    "male"          = "Men MPs",
    "Women topic"   = "Women's topic",
    "Depict men"    = "Depicts men",
    "Depict women"  = "Depicts women",
    .default = lv
  )
}

# ---- Recode outcome names into display labels -------------------------------
label_outcomes <- function(outcome) {
  dplyr::recode(as.character(outcome),
    "chosen_trust" = "Trustworthiness",
    "chosen_fobr"  = "Feeling represented",
    .default = as.character(outcome)
  )
}

# ---- Colors for subgroup / robustness comparisons ---------------------------
# Kept apart from navy/grey so a subgroup split is never read as women/men.
color_uk     <- "#8C6D8C"
country_cols <- c(country_cols, "United Kingdom" = color_uk)
subgroup_cols <- c("Left"    = color_high_commitment, "Right"  = color_low_commitment,
                   "Desktop" = color_high_commitment, "Mobile" = color_low_commitment)
sample_cols   <- c("All women respondents"   = color_women,
                   "At least one correct"    = color_mid,
                   "At least half correct"   = "#93a9cf",
                   "All checks correct"      = color_men)

# ---- Generic effect plot ----------------------------------------------------
# df needs: estimate + either (lower, upper) or std.error, and a label column.
#   label     column shown on the y-axis (top-to-bottom order = `order`)
#   color     column mapped to color. If it differs from `label` (e.g. a
#             subgroup or sample column), the groups are drawn side by side.
#   facet     optional column for panels (e.g. outcome)
#   ref_line  0 for AMCEs, 0.5 for marginal means
plot_effects <- function(df,
                         label    = "label",
                         color    = label,
                         facet    = NULL,
                         order    = NULL,
                         palette  = level_cols,
                         ref_line = 0,
                         xlab     = "AMCE",
                         xlim     = NULL,
                         title    = NULL,
                         dodge    = 0.5,
                         x_step   = 0.05,
                         facet_ncol = 1) {

  df <- as.data.frame(df)
  df <- df[!is.na(df$estimate), ]
  if (!all(c("lower", "upper") %in% names(df))) {
    df$lower <- df$estimate - 1.96 * df$std.error
    df$upper <- df$estimate + 1.96 * df$std.error
  }
  # reference categories have no CI: draw the point only, without a warning
  df$lower <- ifelse(is.na(df$lower), df$estimate, df$lower)
  df$upper <- ifelse(is.na(df$upper), df$estimate, df$upper)

  lv   <- if (is.null(order)) unique(as.character(df[[label]])) else order
  cols <- intersect(names(palette), unique(as.character(df[[color]])))
  df$.col <- factor(df[[color]], levels = cols)
  grouped <- !identical(color, label)

  # y position: first label at the top; groups side by side within a label
  df$.y <- length(lv) + 1 - match(as.character(df[[label]]), lv)
  if (grouped && length(cols) > 1) {
    off   <- seq(dodge / 2, -dodge / 2, length.out = length(cols))
    df$.y <- df$.y + off[as.integer(df$.col)]
  }
  if (!is.null(facet))
    df[[facet]] <- factor(df[[facet]], levels = unique(as.character(df[[facet]])))

  p <- ggplot(df, aes(x = estimate, y = .y, color = .col)) +
    geom_vline(xintercept = ref_line, linetype = "dashed",
               color = color_line, linewidth = 0.5) +
    geom_errorbarh(aes(xmin = lower, xmax = upper),
                   height = 0, linewidth = line_width) +
    geom_point(size = point_size) +
    scale_color_manual(values = palette, name = NULL, drop = TRUE) +
    scale_y_continuous(breaks = seq_along(lv), labels = rev(lv),
                       expand = expansion(add = 0.5)) +
    scale_x_continuous(breaks = seq(-1, 1, by = x_step)) +
    labs(x = xlab, y = NULL, title = title) +
    theme_pixels() +
    theme(panel.grid.major.y = element_blank(),
          panel.grid.minor   = element_blank(),
          panel.grid.major.x = element_line(color = "grey92"))

  if (!grouped) p <- p + theme(legend.position = "none")
  if (grouped && length(cols) > 3)
    p <- p + guides(color = guide_legend(nrow = 2, byrow = TRUE))
  if (!is.null(xlim)) p <- p + coord_cartesian(xlim = xlim)
  if (!is.null(facet)) p <- p + facet_wrap(stats::as.formula(paste("~", facet)),
                                           ncol = facet_ncol)
  p
}

# ---- Tidy cregg output for plotting -----------------------------------------
# Adds display labels for levels and outcomes; keeps every other column.
tidy_cj <- function(x) {
  x %>% dplyr::mutate(label   = label_levels(level),
                      Outcome = label_outcomes(outcome))
}

# ---- Saving: same size and resolution everywhere ----------------------------
save_fig <- function(plot, filename, width = fig_width_full, height = 6) {
  ggsave(filename, plot = plot, width = width, height = height, dpi = 600, bg = "white")
  if (requireNamespace("svglite", quietly = TRUE))
    ggsave(sub("\\.png$", ".svg", filename), plot = plot,
           width = width, height = height, bg = "white")
  cat("Saved:", filename, "\n")
}
