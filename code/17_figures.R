# 17_figures.R -- Figures of the paper.
# Input:  days_by_age.csv, age_profile.csv, productivity_pay.csv, theta_profile.csv,
#         theta_ml_profile.csv, value_controls.csv, value_day.csv, cover.csv, need.csv,
#         farms.rds, map layers
# Output: fig1_age, fig2_productivity_pay, fig3_value, fig4_pay, fig5_payment, figA1_districts
#         (PDF and PNG)

# ------------------------------------------------------------------------------
# 1. Setup
# ------------------------------------------------------------------------------
source("code/00_setup.R")
source("code/00_functions_figures.R")

# ------------------------------------------------------------------------------
# 2. Figure 1: farm work and crop output by age
# ------------------------------------------------------------------------------
a <- rd_("days_by_age")[age >= 5 & age <= 30][, pan := "A. Farm work of one person in a season"]
b <- rd_("age_profile")[outcome == "ly" & to <= 45]
b[, x := (from + to) / 2][, pan := "B. Crop output and one more member"]
p1 <- ggplot(a, aes(age, days)) +
  annotate("rect", xmin = 9.5, xmax = 17.5, ymin = 0, ymax = 72, fill = "#DCE6F0", alpha = .6) +
  geom_line(colour = NAVY, linewidth = .7) +
  geom_point(colour = NAVY, size = 1.7) +
  facet_wrap(~pan) +
  scale_x_continuous(breaks = c(5, 10, 15, 20, 25, 30), limits = c(4.5, 30.5), expand = c(0, 0)) +
  scale_y_continuous(limits = c(0, 72), breaks = seq(0, 60, 20), expand = c(0, 0)) +
  labs(x = "Age", y = "Days") +
  card
p2 <- ggplot(b, aes(x, 100 * b)) +
  annotate("rect", xmin = 9.5, xmax = 17.5, ymin = -9, ymax = 13, fill = "#DCE6F0", alpha = .6) +
  geom_hline(yintercept = 0, colour = "#8894A0", linewidth = .4) +
  geom_errorbar(
    aes(ymin = 100 * (b - 1.96 * se), ymax = 100 * (b + 1.96 * se)),
    width = 0,
    linewidth = .5,
    colour = TEAL
  ) +
  geom_point(colour = TEAL, size = 2) +
  facet_wrap(~pan) +
  scale_x_continuous(breaks = seq(0, 40, 10)) +
  scale_y_continuous(breaks = seq(-5, 10, 5), expand = c(0, 0), limits = c(-9, 13)) +
  labs(x = "Age of the member", y = "Difference in output (%)") +
  card
save(p1 + p2, "fig1_age", 7.3, 3.2)

# ------------------------------------------------------------------------------
# 3. Figure 2: productivity and pay relative to adults
# ------------------------------------------------------------------------------
Q <- rd_("productivity_pay")[unit %in% c("day", "hour")]
Q <- rbind(
  Q[, .(unit, group, v = theta, lo, hi, w = "Productivity on the family farm")],
  Q[, .(unit, group, v = ratio, lo = rlo, hi = rhi, w = "Pay for casual work")]
)
Q[, w := factor(w, c("Productivity on the family farm", "Pay for casual work"))]
Q[, pan := fifelse(unit == "day", "A. By day", "B. By hour")]
Q[, g := fifelse(group == "k1", "Ages 10\u201313", "Ages 14\u201317")]
o <- ggplot(Q, aes(g, v, colour = w, shape = w)) +
  geom_hline(yintercept = 1, colour = "#8894A0", linewidth = .4) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0, linewidth = .8, position = position_dodge(width = .4)) +
  geom_point(size = 2.8, position = position_dodge(width = .4)) +
  facet_wrap(~pan) +
  scale_colour_manual(values = c(NAVY, TEAL)) +
  scale_shape_manual(values = c(16, 15)) +
  scale_y_continuous(limits = c(0, 2), breaks = seq(0, 2, .5), expand = c(0, 0)) +
  labs(x = NULL, y = "Relative to an adult") +
  card +
  theme(panel.spacing = unit(1, "lines"))
save(o, "fig2_productivity_pay", 6.8, 3.3)

# ------------------------------------------------------------------------------
# 4. Figure 3: GMM objective and value of a child's day
# ------------------------------------------------------------------------------
P <- rbind(
  rd_("theta_profile")[, .(grid, J, k = "Baseline controls")],
  rd_("theta_ml_profile")[, .(grid, J, k = "Boosted trees")]
)
P[, dJ := J - min(J), k][, pan := "A. Objective over the ratio"]
P <- P[dJ <= 16 & grid >= 0 & grid <= 2.5]
q1 <- ggplot(P, aes(grid, dJ, colour = k, linetype = k)) +
  geom_hline(yintercept = 3.84, colour = "#8894A0", linewidth = .4) +
  annotate(
    "text",
    x = 1.48,
    y = 4.6,
    label = "95% limit",
    hjust = .5,
    size = 3,
    colour = "grey30"
  ) +
  geom_line(linewidth = .9) +
  facet_wrap(~pan) +
  scale_colour_manual(values = c(NAVY, TEAL)) +
  scale_linetype_manual(values = c("solid", "42")) +
  scale_x_continuous(limits = c(0, 2.5), breaks = seq(0, 2.5, .5), expand = c(0, 0)) +
  scale_y_continuous(limits = c(0, 16), breaks = seq(0, 15, 5), expand = c(0, 0)) +
  labs(x = "Adult days in a child's day", y = "Distance from the minimum") +
  card
V <- rd_("value_controls")
vl <- c(
  main = "Baseline controls",
  "flexible controls" = "Flexible controls",
  "mean schooling of adults added" = "Schooling of adults",
  "boosted trees" = "Boosted trees",
  "own children" = "Own children",
  "fertiliser held constant" = "Fertiliser constant",
  "boosted trees, inputs and crops" = "Trees with inputs",
  "reported days at face value" = "Reported days"
)
V <- V[spec %in% names(vl)]
V[, l := factor(vl[spec], rev(vl))][, pan := "B. Value of a child's day"]
q2 <- ggplot(V, aes(day, l)) +
  geom_errorbar(
    data = V[!is.na(day_lo)],
    aes(xmin = day_lo, xmax = day_hi),
    orientation = "y",
    width = 0,
    linewidth = .7,
    colour = NAVY
  ) +
  geom_point(
    aes(shape = l == "Reported days", colour = l == "Reported days"),
    size = 2.6,
    show.legend = FALSE
  ) +
  facet_wrap(~pan) +
  scale_colour_manual(values = c("FALSE" = NAVY, "TRUE" = PURP)) +
  scale_shape_manual(values = c("FALSE" = 16, "TRUE" = 17)) +
  scale_x_continuous(limits = c(0, 860), breaks = seq(0, 800, 200), expand = c(0, 0)) +
  labs(x = "MWK of 2024", y = NULL) +
  card
save(q1 + q2, "fig3_value", 7.3, 3.4)

# ------------------------------------------------------------------------------
# 5. Figure 4: value on the farm and casual pay by round
# ------------------------------------------------------------------------------
Y <- rd_("value_day")
Z <- rbind(
  Y[, .(year, v = child, lo, hi, w = "On the family farm", k = "Children")],
  Y[, .(year, v = pay1417, lo = NA, hi = NA, w = "Casual work", k = "Children")],
  Y[, .(year, v = adult, lo = NA, hi = NA, w = "On the family farm", k = "Adults")],
  Y[, .(year, v = pay2564, lo = NA, hi = NA, w = "Casual work", k = "Adults")]
)
Z[, pan := factor(fifelse(k == "Children", "A. Children", "B. Adults"))][,
  w := factor(w, c("On the family farm", "Casual work"))
]
r <- ggplot(Z, aes(year, v, colour = w, shape = w)) +
  geom_errorbar(
    data = Z[!is.na(lo)],
    aes(ymin = lo, ymax = hi),
    width = 0,
    linewidth = .6,
    show.legend = FALSE
  ) +
  geom_line(linewidth = .8) +
  geom_point(size = 2.2) +
  facet_wrap(~pan) +
  scale_colour_manual(values = c(NAVY, GREY)) +
  scale_shape_manual(values = c(16, 15)) +
  scale_x_continuous(breaks = c(2010, 2013, 2016, 2019, 2024)) +
  scale_y_continuous(
    limits = c(0, 3800),
    breaks = seq(0, 3000, 1000),
    labels = c("0", "1,000", "2,000", "3,000"),
    expand = c(0, 0)
  ) +
  labs(x = NULL, y = "Median, MWK of 2024 a day") +
  card +
  theme(panel.spacing = unit(1, "lines"))
save(r, "fig4_pay", 7.0, 3.3)

# ------------------------------------------------------------------------------
# 6. Figure 5: families covered by a payment, and need by land and consumption
# ------------------------------------------------------------------------------
V <- rd_("cover")[pay <= 80000]
V[, k := fifelse(estimate == "base", "Baseline controls", "Fertiliser held constant")]
V[, pan := "A. Families whose loss is covered"]
u1 <- ggplot(V, aes(pay / 1000, child, colour = k, linetype = k)) +
  geom_vline(xintercept = 25, colour = "#8894A0", linewidth = .4) +
  geom_line(linewidth = .9) +
  facet_wrap(~pan) +
  scale_colour_manual(values = c(NAVY, TEAL)) +
  scale_linetype_manual(values = c("solid", "42")) +
  scale_x_continuous(limits = c(0, 80), breaks = seq(0, 75, 25), expand = c(0, 0)) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 25), expand = c(0, 0)) +
  labs(x = "Payment per child and season (thousand MWK)", y = "Share of families (%)") +
  card
G <- rd_("need")[grepl("^land|^consumption", group)]
G[, k := factor(
  fifelse(grepl("^land", group), "Cropped area", "Consumption per person"),
  c("Cropped area", "Consumption per person")
)]
G[, t := factor(
  fcase(
    grepl("lowest", group) , "Lowest third" , grepl("middle", group) , "Middle third" ,
    default = "Highest third"
  ),
  c("Lowest third", "Middle third", "Highest third")
)]
G[, pan := "B. Need of a family by land and consumption"]
u2 <- ggplot(G, aes(t, base_p50 / 1000, colour = k, shape = k)) +
  geom_errorbar(
    aes(ymin = base_p25 / 1000, ymax = base_p75 / 1000),
    width = 0,
    linewidth = .8,
    position = position_dodge(width = .45)
  ) +
  geom_point(size = 2.6, position = position_dodge(width = .45)) +
  facet_wrap(~pan) +
  scale_colour_manual(values = c("Cropped area" = NAVY, "Consumption per person" = PURP)) +
  scale_shape_manual(values = c("Cropped area" = 16, "Consumption per person" = 15)) +
  scale_y_continuous(limits = c(0, 80), breaks = seq(0, 75, 25), expand = c(0, 0)) +
  labs(x = NULL, y = "Thousand MWK a season") +
  card
save(u1 + u2, "fig5_payment", 7.3, 3.4)

# ------------------------------------------------------------------------------
# 7. Figure A1: children's share of family farm labour by district
# ------------------------------------------------------------------------------
Z <- readRDS(file.path(CLEAN, "farms.rds"))
Z[, `:=`(
  NAME_1 = DN[as.character(district)],
  pan = fifelse(
    year <= 2013,
    "A. 2010 and 2013",
    fifelse(year == 2016, "B. 2016", "C. 2019 and 2024")
  )
)]
# without the 2019 round of the panel, in which days of work are incomplete
w <- Z[!is.na(NAME_1) & s != "ph19", .(value = 100 * sum(dkid * wgt) / sum((dkid + dad) * wgt)), .(NAME_1, pan)]
print(summary(w$value))
m <- maps(
  layers(),
  w,
  c("A. 2010 and 2013", "B. 2016", "C. 2019 and 2024"),
  c(0, 12, 15, 18, 21, 100),
  c("Below 12", "12–15", "15–18", "18–21", "21 and above"),
  "Children's share of\nfamily labour days (%)",
  3
)
save(m, "figA1_districts", 7.3, 5.6)
