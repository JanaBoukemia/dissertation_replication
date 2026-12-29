# Figures for main results
# - Figure_4.6_Warmth_Competence.docx
# - Figure_4.8_Suppression.docx
# - Figure_4.9_Single_Viability_Items.docx

source(file.path("Scripts", "00_Setup.R"))

CH_img <- images_only(load_country("CH"))
DE_img <- images_only(load_country("DE"))

order_cond <- c("Maternal appeal (home)", "Maternal appeal (work)", "Feminine image")

# OLS coefficients of the three portrayals (reference: masculine image)
coefs <- function(outcomes, conds = c("mat", "mat_work", "fem")) {
  expand_grid(country = c("CH", "DE"), outcome = names(outcomes)) %>%
    pmap_dfr(function(country, outcome) {
      d <- if (country == "CH") CH_img else DE_img
      tidy(lm(as.formula(paste(outcome, "~ cond")), data = d)) %>%
        filter(term %in% paste0("cond", conds)) %>%
        mutate(Country = country_names[[country]], Outcome = outcomes[[outcome]],
               label = cond_labels[sub("^cond", "", term)])
    })
}
plot_dir

# Figure 4.6: warmth and competence --------------------------------------------------

fig_4.6 <- plot_effects(coefs(c(warmth = "Warmth", competence = "Competence")),
                        label = "label", color = "Country", facet = "Outcome",
                        order = order_cond, palette = country_cols,
                        xlab = "Coefficient (reference: masculine image)", x_step = 0.25)
save_fig(fig_4.6, file.path(plot_dir, "Figure_4.6_Warmth_Competence.png"), height = 7)


# Figure 4.8: suppression structure ----------------------------------------------------
# Green arrow: indirect effect through warmth (ACME); red arrow: direct effect
# (ADE); dot: total effect. Colors encode the direction of the effect.

med <- read.csv(file.path(results_dir, "Mediation_main.csv")) %>%
  filter(mediator == "warmth") %>%
  mutate(model = paste0(country_names[country], "\n", if_else(setting == "home", "at home", "at work")),
         sig   = if_else(total_p < .05, "p < .05", "n.s."),
         model = factor(model, levels = rev(model[order(setting, country)])))

col_pos <- "#1D9E75"
col_neg <- "#E24B4A"

fig_4.8 <- ggplot(med) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey60") +
  geom_segment(aes(x = 0, xend = ade, y = model, yend = model, color = "Direct effect (ADE)"),
               linewidth = 1.5, key_glyph = draw_key_rect,
               arrow = arrow(length = unit(0.22, "cm"), type = "closed")) +
  geom_segment(aes(x = 0, xend = acme, y = model, yend = model, color = "Warmth pathway (ACME)"),
               linewidth = 1.5, key_glyph = draw_key_rect,
               arrow = arrow(length = unit(0.22, "cm"), type = "closed")) +
  geom_point(aes(x = total_b, y = model, color = "Total effect"), size = 4) +
  geom_text(aes(x = total_b, y = model,
                label = paste0("total ", fmt_num(total_b, 2), " (", sig, ")")),
            vjust = -1.4, size = 5, color = "black") +
  scale_color_manual(name = NULL,
                     values = c("Direct effect (ADE)" = col_neg, "Warmth pathway (ACME)" = col_pos,
                                "Total effect" = "black"),
                     breaks = c("Direct effect (ADE)", "Warmth pathway (ACME)", "Total effect")) +
  scale_x_continuous(breaks = seq(-0.6, 0.4, by = 0.2), labels = function(x) fmt_num(x, 1),
                     limits = c(-0.6, 0.45)) +
  labs(x = "Effect on viability  (← less viable     more viable →)", y = NULL) +
  theme_pixels()
save_fig(fig_4.8, file.path(plot_dir, "Figure_4.8_Suppression.png"), width = 10, height = 7)


# Figure 4.9: single viability items (maternal appeals only; all conditions in Table C.9) ----

fig_4.9 <- plot_effects(coefs(c(qual = "Qualification", comm = "Commitment", time = "Time"),
                              conds = c("mat", "mat_work")),
                        label = "label", color = "Country", facet = "Outcome",
                        order = order_cond[1:2], palette = country_cols,
                        xlab = "Coefficient (reference: masculine image)", x_step = 0.25)

save_fig(fig_4.9, file.path(plot_dir, "Figure_4.9_Viability_Items.png"), height = 7)
