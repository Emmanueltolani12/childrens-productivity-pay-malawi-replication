# 16_tables.R -- LaTeX tables and quoted numbers of the paper, all from CSV files in output/estimates.
# Input:  csv files in output/estimates
# Output: latex/tab_*.tex (all tables of the paper), numbers.tex

# ------------------------------------------------------------------------------
# 1. Setup
# ------------------------------------------------------------------------------
source("code/00_setup.R")
source("code/00_functions_tables.R")
TX <- file.path(TAB, "latex")
us <- "\\_"

# ------------------------------------------------------------------------------
# 2. Table 1: farm households (tab_farms)
# ------------------------------------------------------------------------------
D <- rd_("sample")
o <- c("2010", "2016", "2019", "2024", "panel")
D <- D[match(o, p)]
r <- function(l, v, d) c(l, f(D[[v]], d))
tab(
  "farms",
  "Farm households in the rainy season",
  "lrrrrr",
  "& 2010 & 2016 & 2019 & 2024 & Panel \\\\",
  list(
    r("Cropped area (hectares)", "ha", 2),
    r("Crop output, median (MWK of 2024)", "out", 0),
    r("Fertiliser (kg)", "fkg", 0),
    "MID",
    "Days of work",
    r("Children", "dkid", 1),
    r("\\quad under 10", "d59", 1),
    r("\\quad aged 10--13", "d1013", 1),
    r("\\quad aged 14--17", "d1417", 1),
    r("Adults of the household", "dad", 1),
    r("Hired and exchanged", "hired", 1),
    r("Farms on which children work (percent)", "use", 0),
    r("\\quad days of children on these farms", "dkid_use", 1),
    r("Farms with hired or exchanged work (percent)", "anyh", 0),
    "MID",
    "Members",
    r("Aged 0--4", "k4", 2),
    r("Aged 5--9", "k59", 2),
    r("Aged 10--13", "k1", 2),
    r("Aged 14--17", "k2", 2),
    r("Aged 18--64", "ad", 2),
    r("Aged 65 and over", "ol", 2),
    r("Head is a woman (percent)", "hfem", 0),
    "MID",
    r("Farms", "farms", 0)
  ),
  "Weighted means, for output the weighted median. The panel column pools the rounds of 2013, 2016, 2019 and 2024, for work without 2019 (\\appref{app:data}). The households of 2010 that became the panel are left out. The estimates also leave out \\res{j_single} farms that are alone in their area and round.",
  "\\footnotesize"
)
num("j_use", f(weighted.mean(D$use[1:4], c(1, 1, 1, 1)), 0))
num("j_use_ph", f(D$use[5], 0)) # panel rounds
num("j_farms", f(sum(D$farms), 0))
FC <- fread(file.path(CLEAN, "farm_counts.csv"))
num("j_noplot", f(FC$noplot, 0))
num("j_someplots", f(FC$someplots, 0))

# ------------------------------------------------------------------------------
# 3. Table 2: casual work by age and sex (tab_casual)
# ------------------------------------------------------------------------------
CW <- rd_("casual_work")
cw <- function(l, v, d) c(l, f(CW[match(c("10-13", "14-17", "women", "men"), g)][[v]], d))
tab(
  "casual",
  "Casual work for pay by age and sex",
  "lrrrr",
  c("& \\multicolumn{2}{c}{Children} & \\multicolumn{2}{c}{Adults 18--64} \\\\", "\\cmidrule(lr){2-3}\\cmidrule(lr){4-5}", "& 10--13 & 14--17 & Women & Men \\\\"),
  list(
    cw("Casual work in the last 12 months (percent)", "casual", 0),
    cw("Farm work of the family only (percent)", "farm_only", 0),
    "MID",
    "Persons with casual work",
    cw("Days in 12 months", "days", 0),
    cw("Hours per day", "hours", 1),
    cw("Pay per day, median (MWK of 2024)", "pay", 0),
    cw("Also work on the family farm (percent)", "farm", 0),
    "MID",
    cw("Persons", "persons", 0)
  ),
  "Rural residents, all rounds, survey weights. Hours per day are the hours of the last seven days divided by the usual days per week, at most 16.",
  "\\footnotesize"
)
for (k in list(c("10-13", "k1"), c("14-17", "k2"), c("women", "w"), c("men", "m"))) {
  x <- CW[g == k[1]]
  num(paste0("cw_", k[2]), f(x$casual, 0))
  num(paste0("cw_", k[2], "_days"), f(x$days, 0))
  num(paste0("cw_", k[2], "_h"), f(x$hours, 1))
  num(paste0("cw_", k[2], "_pay"), f(x$pay, 0))
  num(paste0("cw_", k[2], "_farm"), f(x$farm, 0))
  num(paste0("cw_", k[2], "_only"), f(x$farm_only, 0))
}
x <- rd_("casual_hours")[sample == "one day"]
num("ch_k2", f(x[age3 == "14-17", mean], 1))
num("ch_a", f(x[age3 == "18-64", mean], 1))
CWH <- x[age3 == "18-64", mean]

# ------------------------------------------------------------------------------
# 4. Table 3: one more household member (tab_members)
# ------------------------------------------------------------------------------
M <- rd_("members_pooled")
m2 <- rd_("members_controls")
a <- c(
  k4 = "Aged 0--4",
  k59 = "Aged 5--9",
  k1013 = "Aged 10--13",
  k1417 = "Aged 14--17",
  a1864 = "Aged 18--64",
  ol = "Aged 65 and over"
)
mm <- c(k4 = "0-4", k59 = "5-9", k1013 = "10-13", k1417 = "14-17", a1864 = "18-64")
# p-value from coefficient and standard error
pv <- function(b, s) 2 * pnorm(-abs(b / s))
# Cell of columns 1-3 and 5: estimate (i = 1) or standard error (i = 2)
g <- function(ou, ef, k, i) {
  x <- M[outcome == ou & effects == ef & member == k]
  d <- if (ou == "ly") 3 else 1
  if (i == 1) paste0(f(x$b, d), st(pv(x$b, x$se))) else se(x$se, d)
}
# Cell of column 4 (schooling of adults added)
g2 <- function(k, i) {
  if (!k %in% names(mm)) {
    return("")
  }
  x <- m2[ctrl == "mean" & member == mm[[k]]]
  if (i == 1) paste0(f(x$b, 3), st(pv(x$b, x$se))) else se(x$se, 3)
}
nn <- function(ou, ef) f(M[outcome == ou & effects == ef, n[1]], 0)
SP <- rd_("separation")
gs <- function(ou, ef, k, i) {
  x <- SP[outcome == ou & effects == ef & member == k]
  if (i == 1) paste0(f(x$b, 1), st(pv(x$b, x$se))) else se(x$se, 1)
}
fs <- function(ou, ef) f(SP[outcome == ou & effects == ef, f[1]], 0)
tab(
  "members",
  "One more household member: days of work and crop output",
  "lrrrrrrr",
  c(
    "& \\multicolumn{4}{c}{Days of work on the farm} & \\multicolumn{3}{c}{Log crop output} \\\\",
    "\\cmidrule(lr){2-5}\\cmidrule(lr){6-8}",
    "& Children & Adults & Hired & All & & Schooling & Household \\\\",
    "& & & & & & of adults & effects \\\\",
    "& (1) & (2) & (3) & (4) & (5) & (6) & (7) \\\\"
  ),
  c(
    unlist(
      lapply(names(a), function(k) {
        lapply(1:2, function(i) {
          c(
            if (i == 1) a[[k]] else "",
            g("dkid", "eas", k, i),
            g("dad", "eas", k, i),
            gs("hired", "eas", k, i),
            gs("total", "eas", k, i),
            g("ly", "eas", k, i),
            g2(k, i),
            g("ly", "line", k, i)
          )
        })
      }),
      recursive = FALSE
    ),
    list(
      "MID",
      c("Farms", nn("dkid", "eas"), nn("dad", "eas"), nn("dad", "eas"), nn("dad", "eas"), nn("ly", "eas"), nn("ly", "eas"), nn("ly", "line"))
    )
  ),
  paste(
    "Hired days include exchange labour. All columns control for log area cropped and its square and the sex, age, squared age and schooling of the head. Columns (1) to (6) have effects of enumeration area by round, column (7) of household and round. Column (6) adds the mean schooling of the adults and does not report members over 64. Standard errors clustered by enumeration area in parentheses.",
    SIG
  ),
  "\\footnotesize\\setlength{\\tabcolsep}{4pt}"
)
num("sp_f", fs("total", "eas"))
num("sp_f_hh", fs("total", "line"))
num("sp_fhired", fs("hired", "eas"))
for (k in c("k1013", "k1417", "a1864")) {
  num(paste0("sp_t_", k), f(SP[outcome == "total" & effects == "eas" & member == k, b], 1))
  num(paste0("sp_t_", k, "_h"), f(SP[outcome == "total" & effects == "line" & member == k, b], 1))
  num(paste0("sp_h_", k), f(abs(SP[outcome == "hired" & effects == "eas" & member == k, b]), 1))
}
for (k in names(a)) {
  for (e in c("eas", "line")) {
    x <- M[outcome == "ly" & effects == e & member == k]
    num(paste0("m_", k, if (e == "line") "_h" else ""), f(100 * abs(x$b), 1))
    num(paste0("m_", k, if (e == "line") "_h" else "", "_se"), f(100 * x$se, 1))
  }
}
for (k in names(mm)) {
  x <- m2[ctrl == "mean" & member == mm[[k]]]
  num(paste0("ms_", k), f(100 * abs(x$b), 1))
  num(paste0("ms_", k, "_se"), f(100 * x$se, 1))
}
num("dy_k1013", f(M[outcome == "dkid" & effects == "eas" & member == "k1013", b], 1))
num("dy_k1417", f(M[outcome == "dkid" & effects == "eas" & member == "k1417", b], 1))
# days of adults with one more young child
for (k in c("k4", "k59", "k1013", "k1417")) {
  num(paste0("da_", k), f(M[outcome == "dad" & effects == "eas" & member == k, b], 1))
  num(paste0("da_", k, "_se"), f(M[outcome == "dad" & effects == "eas" & member == k, se], 1))
}
num("dy_a", f(M[outcome == "dad" & effects == "eas" & member == "a1864", b], 1))

# ------------------------------------------------------------------------------
# 5. Table A6: boys, girls, men and women (tab_members_sex)
# ------------------------------------------------------------------------------
B <- rd_("members")
bl <- c(
  k4 = "Aged 0--4",
  b59 = "Boys aged 5--9",
  g59 = "Girls aged 5--9",
  b1 = "Boys aged 10--13",
  g1 = "Girls aged 10--13",
  b2 = "Boys aged 14--17",
  g2 = "Girls aged 14--17",
  am = "Men aged 18--64",
  af = "Women aged 18--64",
  ol = "Aged 65 and over"
)
gb <- function(ou, k, i) {
  x <- B[outcome == ou & member == k]
  d <- if (ou %in% c("ly", "lf")) 3 else 1
  if (i == 1) paste0(f(x$b, d), st(pv(x$b, x$se))) else se(x$se, d)
}
tab(
  "members_sex",
  "One more boy, girl, man or woman",
  "lrrrrr",
  c(
    "& Days of & Days of & Hired & Log & Log \\\\",
    "& children & adults & days & fertiliser & output \\\\"
  ),
  c(unlist(
    lapply(names(bl), function(k) {
      lapply(1:2, function(i) {
        c(
          if (i == 1) bl[[k]] else "",
          sapply(c("dkid", "dad", "hired", "lf", "ly"), gb, k = k, i = i)
        )
      })
    }),
    recursive = FALSE
  )),
  paste(
    "Same sample and controls as column (5) of \\tabref{tab:members}. Standard errors clustered by enumeration area in parentheses.",
    SIG
  ),
  "\\footnotesize"
)
for (k in c("b1", "g1", "b2", "g2")) {
  num(paste0("ms_", k), f(100 * B[outcome == "ly" & member == k, b], 1))
}

# ------------------------------------------------------------------------------
# 6. Table 4: a child's day in adult days (tab_theta)
# ------------------------------------------------------------------------------
I <- rd_("theta_iv")
C <- rd_("theta_controls")
L1 <- rd_("theta_ml")
L2 <- rd_("theta_inputs_ml")
# Row of Table 4, and lookups of one specification in the result files
# Values of theta from -0.2 to 8 are tried; limits outside 0 to 2.5 are not given as numbers
ct <- function(lo, hi) {
  paste0("[", if (lo < 0) "$<$0" else f(lo, 2), ", ", if (hi > 2.5) "$>$2.50" else f(hi, 2), "]")
}
rr <- function(l, x) c(l, f(x$theta, 2), ct(x$lo, x$hi), f(x$beta, 2), f(x$p, 2), f(x$n, 0))
i_ <- function(s) I[spec == s]
c_ <- function(s) C[spec == s]
w_ <- function(k) rd_("theta_own")[spec == k]
tab(
  "theta",
  "A child's day of farm work in adult days",
  "lrcrrr",
  "& Adult days & 95\\% interval & Labour & Test & Farms \\\\ & $\\theta$ & & $\\beta$ & $p$ & \\\\",
  list(
    "A. Controls",
    rr("Land and characteristics of the head (baseline)", c_("main")),
    rr("Flexible in land and the head's age, sex, schooling", c_("flexible controls")),
    rr("Schooling of adults added", c_("mean schooling of adults added")),
    rr("Boosted trees, schooling of adults included", L1),
    rr("Boosted trees, also inputs and crops", L2),
    rr("Household effects, panel", i_("panel")),
    rr("Own children of the head as instruments", w_("own as instruments")),
    rr("\\quad schooling of adults added", w_("own as instruments, schooling")),
    "MID",
    "B. Baseline controls",
    rr("Members aged 5--9 also as instruments", i_("ages59")),
    rr("Only ages 10--13", i_("only1013")),
    rr("Only ages 14--17", i_("only1417")),
    rr("Fertiliser held constant", i_("fert")),
    rr("Family labour only", i_("famonly")),
    rr("Hours instead of days", i_("hours")),
    rr("Farms without girls aged 10--17", i_("boys")),
    rr("Farms without boys aged 10--17", i_("girls")),
    rr("2010 and 2013", i_("early")),
    rr("2016, 2019 and 2024", i_("late")),
    rr(
      "At most four members aged 10 and over",
      c_("households with at most four members of working age")
    ),
    rr("Farms on which all children are the head's own", w_("own only")),
    rr(
      "Without the 2019 panel round",
      rd_("theta_rounds")[spec == "without the 2019 panel round"]
    )
  ),
  "Estimates of \\eqnref{eq:gmm}. Intervals invert the GMM objective; the test is of the overidentifying restrictions. Moments are clustered by enumeration area. Days of work are incomplete in the 2019 panel round (\\appref{app:data}).",
  "\\footnotesize"
)
# Store theta, its set, beta and p-value of one specification for the text
nm <- function(k, x) {
  num(paste0("th_", k), f(x$theta, 2))
  num(paste0("th_", k, "_lo"), f(x$lo, 2))
  num(paste0("th_", k, "_hi"), f(x$hi, 2))
  num(paste0("th_", k, "_b"), f(x$beta, 2))
  num(paste0("th_", k, "_p"), f(x$p, 2))
}
nm("main", c_("main"))
nm("sch", c_("mean schooling of adults added"))
nm("max", c_("highest schooling among adults added"))
nm("land", c_("land only"))
nm("ml", L1)
nm("ml2", L2)
nm("hh", i_("panel"))
nm("early", i_("early"))
nm("late", i_("late"))
nm("four", c_("households with at most four members of working age"))
nm("boys", i_("boys"))
nm("girls", i_("girls"))
nm("k1", i_("only1013"))
nm("k2", i_("only1417"))
num("n_farms", f(c_("main")$n, 0))
num("j_single", f(sum(D$farms) - c_("main")$n, 0))
num("n_panel", f(i_("panel")$n, 0))
num("th_main_blo", f(c_("main")$blo, 2))
num("th_main_bhi", f(c_("main")$bhi, 2))
num("th_sw_lo", f(i_("main")$swlo, 2))
num("th_sw_hi", f(i_("main")$swhi, 2))
nm("fert", i_("fert"))

# ------------------------------------------------------------------------------
# 7. Table 5: productivity and pay relative to adults (tab_prodpay)
# ------------------------------------------------------------------------------
PP_ <- rd_("productivity_pay")
PV <- rd_("productivity_pay_versions")
cs <- function(lo, hi) paste0("[", f(lo, 2), ", ", if (hi >= 4) "$>$4.00" else f(hi, 2), "]")
pr_ <- function(l, x, y = NULL) {
  z <- if (is.null(y)) x else y
  c(l, f(x$theta, 2), cs(x$lo, x$hi), f(z$ratio, 2), f(z$inhouse, 2), if (x$p_equal < .005) "$<$0.01" else f(x$p_equal, 2))
}
x1 <- function(u, g_) PP_[unit == u & group == g_]
v1 <- function(u, g_) PV[version == u & group == g_]
two <- function(l1, u) {
  list(
    l1,
    pr_("\\quad Ages 10--13", v1(u, "k1"), x1("day", "k1")),
    pr_("\\quad Ages 14--17", v1(u, "k2"), x1("day", "k2"))
  )
}
tab(
  "prodpay",
  "Productivity on the family farm and pay for casual work, relative to adults",
  "lrcrrr",
  c(
    "& \\multicolumn{2}{c}{Productivity} & \\multicolumn{2}{c}{Pay} & Equal, \\\\",
    "\\cmidrule(lr){2-3}\\cmidrule(lr){4-5}",
    "& Ratio & 95\\% set & Same area & Same & $p$ \\\\",
    "& & & and round & household & \\\\"
  ),
  c(
    list(
      "A. Children relative to adults",
      "By day",
      pr_("\\quad Ages 10--13", x1("day", "k1")),
      pr_("\\quad Ages 14--17", x1("day", "k2")),
      "By hour",
      pr_("\\quad Ages 10--13", x1("hour", "k1")),
      pr_("\\quad Ages 14--17", x1("hour", "k2")),
      "MID",
      "B. Children relative to adults by day, other versions"
    ),
    two("Schooling of adults added", "schooling"),
    two("Fertiliser held constant", "fertiliser"),
    two("Rounds from 2016", "late"),
    list("MID", "C. Women relative to men", pr_("By day", x1("sex", "women")))
  ),
  "Productivity is estimated by GMM with one weight for each group of workers and the controls of \\tabref{tab:theta}; hired days have the weight of adults (in panel C of men) and count as six hours. Pay ratios come from regressions of log daily or hourly pay on age group (in panel C with sex). $p$: distance test that productivity equals the pay ratio of the same area and round.",
  "\\footnotesize"
)
for (u in c("day", "hour")) for (g_ in c("k1", "k2")) {
  x <- x1(u, g_)
  z <- paste0("pp_", u, "_", g_)
  num(z, f(x$theta, 2))
  num(paste0(z, "_lo"), f(x$lo, 2))
  num(paste0(z, "_hi"), f(x$hi, 2))
  num(paste0(z, "_pay"), f(x$ratio, 2))
  num(paste0(z, "_payh"), f(x$inhouse, 2))
  num(paste0(z, "_p"), f(x$p_equal, 2))
  num(paste0(z, "_pct"), f(100 * x$ratio, 0))
  num(paste0(z, "_th"), f(100 * x$theta, 0))
}
num("pp_hour_k1_p3", f(x1("hour", "k1")$p_equal, 3))
num("pp_day_both", f(x1("day", "k1")$p_both, 2))
num("pp_hour_both", f(x1("hour", "k1")$p_both, 2))
num("pp_J", f(x1("day", "k1")$p, 2))
x <- x1("sex", "women")
num("pp_w", f(x$theta, 2))
num("pp_w_lo", f(x$lo, 2))
num("pp_w_hi", f(x$hi, 2))
num("pp_w_pay", f(x$ratio, 2))
num("pp_w_p", f(x$p_equal, 2))
for (u in c("schooling", "fertiliser", "late")) for (g_ in c("k1", "k2")) {
  x <- v1(u, g_)
  z <- paste0("pv_", substr(u, 1, 1), "_", g_)
  num(z, f(x$theta, 2))
  num(paste0(z, "_lo"), f(x$lo, 2))
  num(paste0(z, "_hi"), f(x$hi, 2))
  num(paste0(z, "_p"), f(x$p_equal, 2))
}
SU <- rd_("substitution")
num("su_max", f(max(SU$distance), 2))

# ------------------------------------------------------------------------------
# 8. Table 7: farm value and pay by position in the labour market (tab_position)
# ------------------------------------------------------------------------------
PO <- rd_("position")[match(c("all", "sells", "neither", "sells and hires", "hires"), group)]
po <- function(l, v, d, m = 1) c(l, f(m * PO[[v]], d))
tab(
  "position",
  "Value of an adult's day on the family farm and local casual pay",
  "lrrrrr",
  c(
    "& All & Sells casual & Neither & Sells and & Hires \\\\",
    "& & work only & & hires & only \\\\"
  ),
  list(
    po("Share of farms (percent)", "share", 0),
    po("Cropped area (hectares)", "ha", 2),
    po("Farm days of adults of the household", "adults", 0),
    po("Casual days of adults in 12 months", "casual", 0),
    "MID",
    po("Value of an adult's day (MWK)", "value", 0),
    po("Local casual pay of adults (MWK)", "pay", 0),
    po("Value relative to pay (percent)", "ratio", 0, 100),
    c("", mapply(ci, 100 * PO$lo, 100 * PO$hi, 0)),
    "MID",
    po("Average output per day relative to pay (percent)", "average", 0, 100),
    po("Farms with average output below pay (percent)", "below", 0),
    "MID",
    po("Farms", "farms", 0)
  ),
  "Medians for values, pay and ratios, means otherwise; survey weights, MWK of 2024. Local pay is the median daily casual pay of adults in the enumeration area and round. In brackets, 95\\% confidence intervals for given farms. Hired work includes exchange labour. Families sell casual work if a member aged 18 or over had such work in the last 12 months. Average output is per adult day, with a child's day at the baseline ratio.",
  "\\footnotesize\\setlength{\\tabcolsep}{4pt}"
)
for (z in list(c("all", "all"), c("sells", "s"), c("neither", "n"), c("sells and hires", "sh"), c("hires", "h"))) {
  x <- PO[group == z[1]]
  num(paste0("po_", z[2]), f(100 * x$ratio, 0))
  num(paste0("po_", z[2], "_lo"), f(100 * x$lo, 0))
  num(paste0("po_", z[2], "_hi"), f(100 * x$hi, 0))
  num(paste0("po_", z[2], "_sh"), f(x$share, 0))
  num(paste0("po_", z[2], "_av"), f(100 * x$average, 0))
  num(paste0("po_", z[2], "_be"), f(x$below, 0))
  num(paste0("po_", z[2], "_cd"), f(x$casual, 0))
}
x <- rd_("position_own")
for (z in list(c("sell", "s"), c("no sale", "n"))) {
  num(paste0("pw_", z[2]), f(100 * x[group == z[1], ratio], 0))
  num(paste0("pw_", z[2], "_b"), f(x[group == z[1], beta], 2))
}
OP <- rd_("own_pay")
for (z in list(c("10-13", "k1"), c("14-17", "k2"))) {
  x <- OP[group == z[1]]
  num(paste0("op_", z[2]), f(100 * x$ratio, 0))
  num(paste0("op_", z[2], "_lo"), f(100 * x$lo, 0))
  num(paste0("op_", z[2], "_hi"), f(100 * x$hi, 0))
  num(paste0("op_", z[2], "_n"), f(x$children, 0))
  num(paste0("op_", z[2], "_be"), f(x$below, 0))
}

# ------------------------------------------------------------------------------
# 9. Table A3: reported days taken as exact (tab_reported)
# ------------------------------------------------------------------------------
R <- rd_("theta_reported")
q <- function(l, s, u) {
  x <- R[spec == s & unit == u]
  c(l, f(x$theta, 2), se(x$se, 2), f(x$beta, 2), f(x$n, 0))
}
tab(
  "reported",
  "The same equation with reported days taken as exact",
  "lrrrr",
  "& Adult days & (s.e.) & Labour & Observations \\\\ & $\\theta$ & & $\\beta$ & \\\\",
  list(
    "Farms",
    q("Enumeration area by round effects", "farms, area by round effects", "dkid"),
    q("Household effects, panel", "farms, household effects", "dkid"),
    "MID",
    "Plots of one household and season",
    q("All plots", "plots of one household and season", "dkid"),
    q(
      "At least five adult days, child share at most three quarters",
      "plots, five adult days or more, child share at most 3",
      "dkid"
    ),
    q(
      "At least five adult days, child share at most one half",
      "plots, five adult days or more, child share at most 1",
      "dkid"
    ),
    q("Without harvest work", "plots without harvest work", "kn"),
    "MID",
    "Plots, relative to a man's day",
    q("Women", "women and children against men", "df"),
    q("Children", "women and children against men", "dkid")
  ),
  "Nonlinear least squares with the baseline controls of \\tabref{tab:theta} (farms) or area, soil, measurement, fertiliser, manure, pesticide and crop shares (plots). Women and children are compared on plots without hired labour. Standard errors clustered by enumeration area.",
  "\\footnotesize"
)
x <- R[spec == "farms, area by round effects"]
num("rp_farm", f(x$theta, 2))
num("rp_farm_se", f(x$se, 2))
x <- R[spec == "plots of one household and season"]
num("rp_plot", f(x$theta, 2))
num("rp_plot_se", f(x$se, 2))
x <- R[spec == "farms, household effects"]
num("rp_hh", f(x$theta, 2))
num("rp_hh_se", f(x$se, 2))
num("n_plots", f(R[spec == "plots of one household and season", n], 0))
num("rp_wom", f(R[spec == "women and children against men" & unit == "df", theta], 2))
num("rp_kidw", f(R[spec == "women and children against men" & unit == "dkid", theta], 2))

# ------------------------------------------------------------------------------
# 10. Table 6: value of a child's day and loss of output (tab_value)
# ------------------------------------------------------------------------------
V <- rd_("value_controls")
vl <- c(
  main = "Baseline controls",
  "flexible controls" = "Flexible controls",
  "mean schooling of adults added" = "Schooling of adults added",
  "boosted trees" = "Boosted trees",
  "own children" = "Own children of the head",
  "fertiliser held constant" = "Fertiliser held constant",
  "boosted trees, inputs and crops" = "Boosted trees, also inputs and crops",
  "reported days at face value" = "Reported days taken as exact"
)
# Range in brackets for measure k; empty if there is none
cb <- function(x, k, d) {
  if (is.na(x[[paste0(k, "_lo")]])) "" else ci(x[[paste0(k, "_lo")]], x[[paste0(k, "_hi")]], d)
}
tab(
  "value",
  "Value of a child's day and output that rests on it",
  "lrrrrr",
  c(
    "& Child's & Adult's & \\multicolumn{3}{c}{Loss without children's farm work} \\\\",
    "\\cmidrule(lr){4-6}",
    "& day & day & Crop output & Consumption & Per farm \\\\",
    "& (MWK) & (MWK) & (percent) & (percent) & (MWK) \\\\"
  ),
  unlist(
    lapply(names(vl), function(s) {
      x <- V[spec == s]
      c(
        if (s == "reported days at face value") list("MID"),
        list(c(vl[[s]], f(x$day, 0), f(x$adult, 0), f(x$loss, 1), f(x$cons, 1), f(x$kwacha, 0))),
        if (s != "reported days at face value") {
          list(c(
            "",
            cb(x, "day", 0),
            cb(x, "adult", 0),
            cb(x, "loss", 1),
            cb(x, "cons", 1),
            cb(x, "kwacha", 0)
          ))
        }
      )
    }),
    recursive = FALSE
  ),
  "Farms on which children work, all rounds, MWK of 2024. Value of a day at the median farm. In brackets, 95\\% confidence intervals for each quantity, from all pairs of $\\theta$ and $\\beta$ whose objective lies within 3.84 of the minimum.",
  "\\footnotesize\\setlength{\\tabcolsep}{4.5pt}"
)
kv <- c(
  main = "main",
  sch = "mean schooling of adults added",
  ml = "boosted trees",
  rep = "reported days at face value",
  flex = "flexible controls",
  own = "own children",
  fert = "fertiliser held constant",
  ml2 = "boosted trees, inputs and crops",
  hh = "household effects"
)
for (k in names(kv)) {
  x <- V[spec == kv[[k]]]
  for (v in c("day", "adult", "kwacha")) {
    num(paste0("v_", k, "_", v), f(x[[v]], 0))
  }
  for (v in c("loss", "cons")) {
    num(paste0("v_", k, "_", v), f(x[[v]], 1))
  }
  if (k != "rep") {
    for (v in c("day", "adult", "loss", "cons", "kwacha")) {
      for (e in c("lo", "hi")) {
        num(
          paste0("v_", k, "_", v, "_", e),
          f(x[[paste0(v, "_", e)]], if (v %in% c("loss", "cons")) 1 else 0)
        )
      }
    }
  }
}
# versions that hold neither inputs nor the household constant
V4 <- V[spec %in% kv[c("main", "sch", "ml", "flex", "own")]]
num("v_ratio", f(100 * V[spec == "reported days at face value", day] / V[spec == "main", day], 0))
num("v_rep_x", f(V[spec == "main", day] / V[spec == "reported days at face value", day], 1))
# US dollars at the official rate of 2024, about 1,750 kwacha per dollar
num("v_usd", f(V[spec == "main", day] / 1750, 2))
num("v_usd_fert", f(V[spec == "fertiliser held constant", day] / 1750, 2))
num("v_day_min", f(V4[, min(day)], 0))
num("v_day_max", f(V4[, max(day)], 0))
num("v_loss_min", f(V4[, min(loss)], 1))
num("v_loss_max", f(V4[, max(loss)], 1))

# ------------------------------------------------------------------------------
# 11. Table A8: value on the farm, casual pay and poverty (tab_pay)
# ------------------------------------------------------------------------------
Y <- rd_("value_day")
W <- rd_("without")[year > 0]
y4 <- as.character(Y$year)
wy <- function(v, d = 1) {
  sapply(Y$year, function(z) {
    x <- W[year == z][[v]]
    if (length(x)) f(x, d) else ""
  })
}
tab(
  "pay",
  "Value of a day on the family farm and pay for a day of casual work (MWK of 2024)",
  "lrrrrr",
  paste("&", paste(y4, collapse = " & "), "\\\\"),
  list(
    "On the family farm",
    c("Child", f(Y$child, 0)),
    c("", mapply(ci, Y$lo, Y$hi, 0)),
    c("Adult", f(Y$adult, 0)),
    "MID",
    "Casual work",
    c("Ages 10--13", f(Y$pay1013, 0)),
    c("Ages 14--17", f(Y$pay1417, 0)),
    c("Ages 25--64", f(Y$pay2564, 0)),
    "MID",
    "Persons on farms on which children work",
    c("Poor (percent)", wy("pov0k")),
    c("\\quad without children's farm work", wy("pov1k"))
  ),
  "Weighted medians. Values use the baseline estimate and leave out the panel round of 2019; in brackets, 95\\% intervals from 500 bootstrap samples of enumeration areas. Casual pay is from the cross-sections and, for 2013, the panel. Poverty at the national line in the cross-sections.",
  "\\footnotesize"
)
for (i in seq_len(nrow(Y))) {
  y <- substr(Y$year[i], 3, 4)
  for (v in c("child", "adult", "pay1013", "pay1417", "pay2564")) {
    num(paste0("d_", v, y), f(Y[[v]][i], 0))
  }
}
num("d_gapk", f(100 * mean(Y$child / Y$pay1417), 0))
num("d_gapa", f(100 * mean(Y$adult / Y$pay2564), 0))
num("d_povmin", f(W[, min(dpovk)], 1))
num("d_povmax", f(W[, max(dpovk)], 1))
num("d_povamin", f(W[, min(dpov)], 1))
num("d_povamax", f(W[, max(dpov)], 1))
num("w_kid", f(rd_("without")[year == 0, kid], 0))
num("w_out", f(rd_("without")[year == 0, out], 1))

# ------------------------------------------------------------------------------
# 12. Table A7: pay ratios (tab_ratios)
# ------------------------------------------------------------------------------
P <- rd_("pay")
pl <- c(
  "casual work, area by round" = "Same area and round",
  "casual work 2010" = "\\quad 2010",
  "casual work 2013" = "\\quad 2013",
  "casual work 2016" = "\\quad 2016",
  "casual work 2019" = "\\quad 2019",
  "casual work 2024" = "\\quad 2024",
  "casual work, same household" = "Same household"
)
pg <- function(s, t) {
  x <- P[source == s & term == t]
  paste(f(x$ratio, 2))
}
pc <- function(s, t) {
  x <- P[source == s & term == t]
  ci(x$lo, x$hi)
}
tab(
  "ratios",
  "Daily pay relative to men aged 25--64",
  "lcccc",
  "& Ages 10--13 & Ages 14--17 & Ages 18--24 & Women \\\\",
  c(
    unlist(
      lapply(names(pl), function(s) {
        list(
          c(pl[[s]], sapply(c("ga1013", "ga1417", "ga1824", "female"), pg, s = s)),
          c("", sapply(c("ga1013", "ga1417", "ga1824", "female"), pc, s = s))
        )
      }),
      recursive = FALSE
    ),
    list(
      "MID",
      c(
        "Paid by farm households, under 15",
        f(P[term == "whochild", ratio], 2),
        "",
        "",
        f(P[term == "whowoman", ratio], 2)
      ),
      c("", P[term == "whochild", ci(lo, hi)], "", "", P[term == "whowoman", ci(lo, hi)])
    )
  ),
  "Ratios from regressions of log pay on age group and sex; 95\\% confidence intervals in brackets. The last line uses the pay that farm households report for hired workers.",
  "\\footnotesize"
)
x <- P[source == names(pl)[1]]
num("pr_10", f(x[term == "ga1013", ratio], 2))
num("pr_14", f(x[term == "ga1417", ratio], 2))
num("pr_w", f(x[term == "female", ratio], 2))
num("pr_hire", f(P[term == "whochild", ratio], 2))
num("pr_hirew", f(P[term == "whowoman", ratio], 2))
hs <- "casual work, same household"
num("pr_10h", f(P[source == hs & term == "ga1013", ratio], 2))
num("pr_14h", f(P[source == hs & term == "ga1417", ratio], 2))

# ------------------------------------------------------------------------------
# 13. Table A10: children's work by main crop (tab_crops)
# ------------------------------------------------------------------------------
K <- rd_("crops")
cn <- c(
  "mixed or other" = "Mixed and other",
  maize = "Maize",
  groundnut = "Groundnut",
  tobacco = "Tobacco",
  soya = "Soya",
  rice = "Rice",
  cotton = "Cotton",
  pigeonpea = "Pigeonpea",
  beans = "Beans"
)
K <- K[crop %in% names(cn)]
ex <- function(b, s) if (is.na(b)) "" else paste0(f(b, 2), st(pv(b, s)))
xs <- function(s) if (is.na(s)) "" else se(s, 2)
tab(
  "crops",
  "Children's work by main crop of the plot",
  "lrrrrrr",
  c(
    "& Share of & Share in & Days per & Value of a & \\multicolumn{2}{c}{Relative to maize plots} \\\\",
    "& children's & all & hectare & child's day & \\multicolumn{2}{c}{of the same farm} \\\\",
    "\\cmidrule(lr){6-7}",
    "& days (\\%) & labour (\\%) & & (MWK) & Children & Adults \\\\"
  ),
  unlist(
    lapply(names(cn), function(k) {
      x <- K[crop == k]
      if (k == "maize") {
        return(list(c(
          cn[[k]],
          f(100 * x$of_all, 0),
          f(100 * x$kid_share, 1),
          f(x$kid_ha, 0),
          f(x$vday, 0),
          "reference",
          "reference"
        )))
      }
      list(
        c(
          cn[[k]],
          f(100 * x$of_all, 0),
          f(100 * x$kid_share, 1),
          f(x$kid_ha, 0),
          f(x$vday, 0),
          ex(x$kid_b, x$kid_se),
          ex(x$ad_b, x$ad_se)
        ),
        c("", "", "", "", "", xs(x$kid_se), xs(x$ad_se))
      )
    }),
    recursive = FALSE
  ),
  paste(
    "The main crop covers more than half of the plot. The last two columns are coefficients of Poisson regressions of days with household-season effects and log area. Value of a day at the median plot, baseline estimate. Standard errors clustered by enumeration area in parentheses.",
    SIG
  ),
  "\\footnotesize"
)
for (k in c("maize", "tobacco", "groundnut", "soya", "cotton", "rice", "pigeonpea")) {
  x <- K[crop == k]
  num(paste0("c_", k, "_of"), f(100 * x$of_all, 0))
  num(paste0("c_", k, "_sh"), f(100 * x$kid_share, 1))
  num(paste0("c_", k, "_v"), f(x$vday, 0))
}
num("c_mixed_of", f(100 * K[crop == "mixed or other", of_all], 0))
num("c_tob_k", f(100 * (exp(K[crop == "tobacco", kid_b]) - 1), 0))
num("c_tob_a", f(100 * (exp(K[crop == "tobacco", ad_b]) - 1), 0))

# ------------------------------------------------------------------------------
# 14. Table A11: one more child by type of farm (tab_types)
# ------------------------------------------------------------------------------
G <- rd_("groups")
Fo <- rd_("forest")
# Each row: label, group in groups, group in forest
gl <- list(
  c("All farms", "", "all farms"),
  c("None of the crops below", "none", "none of these crops"),
  c("Tobacco grown", "tobacco", "tobacco grown"),
  c("Groundnut grown", "groundnut", "groundnut grown"),
  c("Soya grown", "soya", "soya grown"),
  c("Pigeonpea grown", "pigeonpea", "pigeonpea grown"),
  c("Rice grown", "rice", "rice grown"),
  c("Cotton grown", "cotton", "cotton grown"),
  c("Smaller farms", "small", "land, lowest third"),
  c("Larger farms", "large", "land, highest third"),
  c("Head is a woman", "female_head", "female head"),
  c("Head is a man", "male_head", "male head"),
  c("North and centre", "north_central", ""),
  c("South", "south", "south")
)
all1 <- list(kid = NA, kidse = NA)
tab(
  "types",
  "Crop output and one more child aged 10--17, by type of farm",
  "lrrrrrr",
  c(
    "& \\multicolumn{2}{c}{Regression} & \\multicolumn{2}{c}{Causal forest} & Days of & Farms \\\\",
    "\\cmidrule(lr){2-3}\\cmidrule(lr){4-5}",
    "& Effect & (s.e.) & Effect & (s.e.) & children & \\\\"
  ),
  lapply(gl, function(z) {
    x <- G[group == z[2]]
    y <- Fo[group == z[3]]
    c(
      z[1],
      if (nrow(x)) paste0(f(x$kid, 3), st(pv(x$kid, x$kidse))) else "",
      if (nrow(x)) se(x$kidse, 3) else "",
      if (nrow(y)) paste0(f(y$b, 3), st(pv(y$b, y$se))) else "",
      if (nrow(y)) se(y$se, 3) else "",
      if (nrow(x)) f(x$days, 0) else "",
      f(if (nrow(x)) x$n else y$n, 0)
    )
  }),
  paste(
    "Log crop output, separate regressions with the controls of \\tabref{tab:members}; forest estimates are averages of a causal forest with 1,000 trees. Some groups were estimated with one method only. The last column counts the farms of the regression, if there is one. Smaller farms have less than 0.6 hectares. In the forest, they are the lowest third by area and larger farms the highest. Standard errors clustered by enumeration area.",
    SIG
  ),
  "\\footnotesize"
)
x <- Fo[group == "all farms"]
num("fo_b", f(100 * x$b, 1))
num("fo_se", f(100 * x$se, 1))
x <- Fo[group == "calibration: differences"]
num("fo_cal", f(x$b, 2))
num("fo_cal_se", f(x$se, 2))
# groups of the table apart from cotton, which few farms grow
k <- setdiff(sapply(gl, `[`, 2), c("", "cotton"))
num("ty_min", f(100 * min(G[group %in% k, kid]), 1))
num("ty_max", f(100 * max(G[group %in% k, kid]), 1))
num("fo_h1", f(100 * Fo[group == "land, lowest third", b], 1))
num("fo_h3", f(100 * Fo[group == "land, highest third", b], 1))

# ------------------------------------------------------------------------------
# 15. Table 8: sensitivity of the ratio, the value of a day and the need (tab_sensitivity)
# ------------------------------------------------------------------------------
SE <- rd_("sensitivity")
sv <- function(l, k) {
  x <- SE[spec == k]
  r <- if (grepl("^elasticity", k)) "" else f(x$theta, 2)
  c(l, r, f(x$value, 0), f(x$need, 0), paste0("[", f(x$need_lo, 0), ", ", f(x$need_hi, 0), "]"), f(x$cover, 0))
}
tab(
  "sensitivity",
  "Child-to-adult ratio, value of a day and need under other assumptions",
  "lrrrcr",
  c("& & Value of a & Mean need & 95\\% confidence & Families covered \\\\", "& $\\theta$ & child's day & per family & interval & (percent) \\\\"),
  list(
    sv("Baseline", "baseline"),
    "MID",
    "A child aged 10--17 changes output without working by",
    sv("\\quad $-$1 percent", "child -1"),
    sv("\\quad $-$0.5 percent", "child -0.5"),
    sv("\\quad $+$0.5 percent", "child 0.5"),
    sv("\\quad $+$1 percent", "child 1"),
    "MID",
    "Any member aged 10--64 changes output without working by",
    sv("\\quad $-$1 percent", "member -1"),
    sv("\\quad $+$1 percent", "member 1"),
    "MID",
    "Children and adults are imperfect substitutes",
    sv("\\quad elasticity of substitution of 5", "elasticity 5"),
    sv("\\quad elasticity of substitution of 2", "elasticity 2"),
    "MID",
    "Adults of the family replace",
    sv("\\quad a quarter of the children's work", "adults replace 25"),
    sv("\\quad half of the children's work", "adults replace 50"),
    "MID",
    "Other choices",
    sv("\\quad Fertiliser held constant", "fertiliser held constant"),
    sv("\\quad Soil, illness, adults' schooling added", "soil, illness and schooling"),
    sv("\\quad Hired children counted as children", "hired children"),
    sv("\\quad Survey weights in the estimation", "survey weights"),
    sv("\\quad Output not capped at consumption", "no cap")
  ),
  "Farms on which children work, MWK of 2024 a season. Value of a day at the median farm. The last column gives families with a child aged 10--17 whose need is covered by MWK 25,000 for each such child. With imperfect substitutes, $\\theta$ is not a ratio of days and is left out.",
  "\\footnotesize\\setlength{\\tabcolsep}{4pt}"
)
for (z in list(c("child -1", "cm"), c("child 1", "cp"), c("member -1", "mm"), c("member 1", "mp"), c("elasticity 2", "e2"), c("elasticity 5", "e5"), c("adults replace 25", "r25"), c("adults replace 50", "r50"), c("soil, illness and schooling", "so"), c("survey weights", "wt"), c("no cap", "nc"), c("hired children", "hk"))) {
  x <- SE[spec == z[1]]
  num(paste0("se_", z[2], "_th"), f(x$theta, 2))
  num(paste0("se_", z[2], "_v"), f(x$value, 0))
  num(paste0("se_", z[2], "_n"), f(x$need, 0))
  num(paste0("se_", z[2], "_c"), f(x$cover, 0))
}
IS <- rd_("strength")
num("is_child", f(IS$f_child, 0))
num("is_adult", f(IS$f_adult, 0))
num("is_jlo", f(IS$joint_lo, 2))
num("is_jhi", f(IS$joint_hi, 2))

# ------------------------------------------------------------------------------
# 16. Table A2: errors in reported days, simulated (tab_reporting)
# ------------------------------------------------------------------------------
ER <- rd_("reporting")
el <- c(
  none = "None",
  proportional = "Proportional errors, children and adults",
  additive = "Errors of 15 days, also where no child worked",
  half = "Half of children's days reported",
  omitted = "Children left out on 40 percent of farms"
)
tab(
  "reporting",
  "Estimates with errors in the reported days, simulated farms",
  "lrrrrr",
  c(
    "& \\multicolumn{2}{c}{Household members} & Least & Total need & Interval holds \\\\",
    "\\cmidrule(lr){2-3}",
    "& Median & 10th--90th & squares, & (percent of & the true value \\\\",
    "Error in the reports & of $\\theta$ & percentile & median & the truth) & (percent) \\\\"
  ),
  lapply(names(el), function(k) {
    x <- ER[kind == k]
    c(el[[k]], f(x$theta, 2), paste0(f(x$q10, 1), "--", f(x$q90, 1)), f(x$nls, 2), f(x$need, 0), f(x$cover, 0))
  }),
  paste0(
    "The ", f(rd_("theta_iv")$n[1], 0), " farms of the main sample, ", ER$draws[1],
    " draws. Reported days are taken as true, output is built with $\\theta=0.75$ and $\\beta=0.28$ and the residuals of the estimate with a random sign for each enumeration area, and errors are added to the days. Proportional errors are log-normal with mean one and standard deviations of 0.7 (children) and 0.4 (adults) in logs; those of the third line are normal with a standard deviation of 15 days, and negative days are set to zero."
  ),
  "\\footnotesize\\setlength{\\tabcolsep}{5pt}"
)
for (k in names(el)) {
  x <- ER[kind == k]
  num(paste0("er_", substr(k, 1, 4), "_th"), f(x$theta, 2))
  num(paste0("er_", substr(k, 1, 4), "_nls"), f(x$nls, 2))
  num(paste0("er_", substr(k, 1, 4), "_need"), f(x$need, 0))
  num(paste0("er_", substr(k, 1, 4), "_cov"), f(x$cover, 0))
}
num("er_draws", f(ER$draws[1], 0))

# ------------------------------------------------------------------------------
# 17. Table A1: household members and characteristics of farm and family (tab_roster)
# ------------------------------------------------------------------------------
RO <- rd_("roster")
rv <- c(hgrade = 2, admean = 2, lha = 1, soilp = 1, adillp = 1, lf = 1)
rs <- c(hgrade = 1, admean = 1, lha = 100, soilp = 1, adillp = 1, lf = 100)
mb <- c(k59 = "Child aged 5--9", k1013 = "Child aged 10--13", k1417 = "Child aged 14--17", a1864 = "Adult aged 18--64")
tab(
  "roster",
  "Farm and family characteristics with one more household member",
  "lrrrrrr",
  c(
    "& Schooling & Mean schooling & Cropped & Good soil & Adults ill, & Fertiliser \\\\",
    "& of the head & of adults & area & (percent & last two weeks & \\\\",
    "& (grades) & (grades) & ($100\\times$ log) & of area) & (percent) & ($100\\times$ log) \\\\"
  ),
  c(
    unlist(
      lapply(names(mb), function(m) {
        list(
          c(mb[[m]], sapply(names(rv), function(v) RO[outcome == v & member == m, paste0(f(rs[[v]] * b, rv[[v]]), st(2 * pnorm(-abs(b / se))))])),
          c("", sapply(names(rv), function(v) se(rs[[v]] * RO[outcome == v & member == m, se], rv[[v]])))
        )
      }),
      recursive = FALSE
    ),
    list("MID", c("Farms", sapply(names(rv), function(v) f(RO[outcome == v, n[1]], 0))))
  ),
  paste(
    "Each column is a regression with effects of enumeration area by round, the sex and age of the head, children under five and members aged 65 and over; all but the first two columns hold the head's schooling constant, and all but the third the cropped area. Standard errors clustered by enumeration area in parentheses.",
    SIG
  ),
  "\\footnotesize\\setlength{\\tabcolsep}{4pt}"
)
rn <- function(v, m) RO[outcome == v & member == m, b]
num("ro_ad13", f(abs(rn("admean", "k1013")), 2))
num("ro_ad17", f(abs(rn("admean", "k1417")), 2))
num("ro_ad64", f(rn("admean", "a1864"), 2))
num("ro_h13", f(abs(rn("hgrade", "k1013")), 2))
num("ro_l13", f(100 * rn("lha", "k1013"), 0))
num("ro_l17", f(100 * rn("lha", "k1417"), 0))
num("ro_l64", f(100 * rn("lha", "a1864"), 0))

# ------------------------------------------------------------------------------
# 18. Table A5: children's days across plots (tab_placement)
# ------------------------------------------------------------------------------
Q <- rd_("plot_placement")
setnames(Q, 1, "plot")
ql <- c(
  "soilq == 1" = "Good soil, as reported",
  "soilq == 3" = "Poor soil, as reported",
  measured = "Area measured by satellite positioning",
  lha = "Log area",
  pest = "Pesticide",
  org = "Manure",
  c_maize = "Share under maize",
  c_tobacco = "Share under tobacco",
  c_groundnut = "Share under groundnut"
)
tab(
  "placement",
  "Children's days across plots of one farm",
  "lrr",
  "& Child days & (s.e.) \\\\",
  lapply(names(ql), function(k) {
    x <- Q[plot == k]
    c(ql[[k]], paste0(f(x$b, 2), st(pv(x$b, x$se))), se(x$se, 2))
  }),
  paste(
    "Separate regressions of children's days on each characteristic with days of adults and hired workers, log area and household-season effects. Standard errors clustered by enumeration area.",
    SIG
  )
)

# ------------------------------------------------------------------------------
# 19. Table A4: two-year age groups (tab_ages)
# ------------------------------------------------------------------------------
A <- rd_("age_profile")
an <- A[outcome == "ly"][, .(from, to)]
ag <- function(ou, i, w) {
  x <- A[outcome == ou][i]
  d <- if (ou == "ly") 3 else 1
  if (w == 1) paste0(f(x$b, d), st(pv(x$b, x$se))) else se(x$se, d)
}
tab(
  "ages",
  "One more member, narrower age groups",
  "lrrrrrr",
  c(
    "& \\multicolumn{2}{c}{Days of children} & \\multicolumn{2}{c}{Days of adults} & \\multicolumn{2}{c}{Log output} \\\\",
    "\\cmidrule(lr){2-3}\\cmidrule(lr){4-5}\\cmidrule(lr){6-7}",
    "Age & Effect & (s.e.) & Effect & (s.e.) & Effect & (s.e.) \\\\"
  ),
  lapply(seq_len(nrow(an)), function(i) {
    c(
      if (an$to[i] > 100) "65 and over" else paste0(an$from[i], "--", an$to[i]),
      ag("dkid", i, 1),
      ag("dkid", i, 2),
      ag("dad", i, 1),
      ag("dad", i, 2),
      ag("ly", i, 1),
      ag("ly", i, 2)
    )
  }),
  paste("Controls and sample of \\tabref{tab:members}, column (5).", SIG),
  "\\footnotesize"
)

# ------------------------------------------------------------------------------
# 20. Tables A9 and 9: what a family would need without children's farm work (tab_need, tab_payment)
# ------------------------------------------------------------------------------
G <- rd_("need")
nr <- function(l, g_) {
  x <- G[group == g_]
  c(
    l,
    f(x$days, 0),
    f(x$base_mean, 0),
    ci(x$base_lo, x$base_hi, 0),
    f(x$base_p50, 0),
    f(x$base_p75, 0),
    f(x$base_cons, 1),
    f(x$fert_mean, 0)
  )
}
tab(
  "need",
  "What a family would need to make up for children's farm work (MWK of 2024 a season)",
  "lrrcrrrr",
  c(
    "& & \\multicolumn{5}{c}{Baseline controls} & Fertiliser \\\\",
    "\\cmidrule(lr){3-7}",
    "& Child & & & & Third & Share of & constant, \\\\",
    "& days & Mean & Range & Median & quartile & consumption & mean \\\\"
  ),
  list(
    nr("All families", "all"),
    nr("Round of 2024", "round 2024"),
    "MID",
    "Children aged 10--17",
    nr("One", "one child"),
    nr("Two", "two children"),
    nr("Three or more", "three or more"),
    "MID",
    "Cropped area",
    nr("Lowest third", "land, lowest third"),
    nr("Middle third", "land, middle third"),
    nr("Highest third", "land, highest third"),
    "MID",
    "Consumption per person",
    nr("Lowest third", "consumption, lowest third"),
    nr("Middle third", "consumption, middle third"),
    nr("Highest third", "consumption, highest third")
  ),
  "Families whose children work on the farm, all rounds. The need is the output lost without children's days (\\eqnref{eq:need}). The range is the 95\\% confidence interval of the mean for given farms (\\tabref{tab:value}). Share of consumption in percent. Thirds are formed within each round.",
  "\\footnotesize\\setlength{\\tabcolsep}{4pt}"
)
nk_ <- c(
  all = "all",
  y24 = "round 2024",
  c1 = "one child",
  c2 = "two children",
  c3 = "three or more",
  l1 = "land, lowest third",
  l3 = "land, highest third",
  q1 = "consumption, lowest third",
  q3 = "consumption, highest third"
)
for (n_ in names(nk_)) {
  x <- G[group == nk_[[n_]]]
  num(paste0("nd_", n_), f(x$base_mean, 0))
  num(paste0("nd_", n_, "_p50"), f(x$base_p50, 0))
  num(paste0("nd_", n_, "_p75"), f(x$base_p75, 0))
  num(paste0("nd_", n_, "_cons"), f(x$base_cons, 1))
}
num("nd_below", f(G[group == "all", base_below_sct], 0))
num("nd_fert_p50", f(G[group == "all", fert_p50], 0))
A <- rd_("need_age")
num("nd_k1", f(A[g == "10-13", base], 0))
num("nd_k2", f(A[g == "14-17", base], 0))
num("nd_k1_days", f(A[g == "10-13", days], 0))
num("nd_k2_days", f(A[g == "14-17", days], 0))
TY <- rd_("payment")
tab(
  "payment",
  "Payments for each child aged 10--17: families covered and cost",
  "lrrrrrr",
  c(
    "& \\multicolumn{4}{c}{Families whose loss is covered (percent)} & \\multicolumn{2}{c}{Cost, poor farms} \\\\",
    "\\cmidrule(lr){2-5} \\cmidrule(lr){6-7}",
    "Payment per child & All & Fertiliser & Lowest third & Highest third & MWK & Percent of \\\\",
    "and season (MWK) & & constant & of land & of land & billion & transfer budget \\\\"
  ),
  lapply(seq_len(nrow(TY)), function(i) {
    x <- TY[i]
    c(f(x$pay, 0), f(x$base, 0), f(x$fert, 0), f(x$small, 0), f(x$large, 0), f(x$bn_poor, 0), f(x$budget_poor, 0))
  }),
  "Families whose children work on the farm and that have a child aged 10--17. The cost is for one year and all children aged 10--17 in poor rural households that grow crops in 2024. The budget is that of the regular Social Cash Transfer Programme in 2024/25, MWK 87 billion without urban and emergency transfers \\citep{unicef2025budget}.",
  "\\footnotesize\\setlength{\\tabcolsep}{5pt}"
)
x <- TY[pay == 25000]
num("py_all", f(x$base, 0))
num("py_all_lo", f(x$lo, 0))
num("py_all_hi", f(x$hi, 0))
num("py_fert", f(x$fert, 0))
num("py_small", f(x$small, 0))
num("py_large", f(x$large, 0))
num("py_bn", f(x$bn_poor, 0))
num("py_budget", f(x$budget_poor, 0))
num("py_usd", f(25000 / 1750, 0))
num("py_half", f(TY[pay == 10000, base], 0))
num("py_top", f(TY[pay == 50000, base], 0))
num("bo_24", f(1000 * round(rd_("bonus")$bonus24 / 1000), 0))
CO <- rd_("cost")
num("py_bn10", f(CO[group == "poor farms with a child aged 10-13", bn], 0))
num("py_bud10", f(CO[group == "poor farms with a child aged 10-13", budget], 0))
num("py_kids10", f(CO[group == "poor farms with a child aged 10-13", children] / 1000, 1))
num("py_bn_all", f(CO[group == "farms with a child aged 10-17", bn], 0))
AT <- rd_("attend")
num("at_all", f(AT$all, 0))
num("at_young", f(AT$young, 0))
US <- rd_("understated")
num("us_theta", f(US[factor == 2, theta], 2))
num("us_day", f(US[factor == 2, day], 0))
num("us_need", f(US[factor == 2, need], 0))
num("co_sum", f(CO[group == "sum of needs, baseline", bn], 0))
num("co_sum_b", f(CO[group == "sum of needs, baseline", budget], 0))
num("co_kids", f(CO[group == "poor farms with a child aged 10-17", children] / 1000, 1))
num("co_idle", f(CO[group == "poor farms with a child aged 10-17", worked], 0))
X <- rd_("replace")
num("rp_days", f(X$adult_days, 0))
num("rp_pay", f(X$pay, 0))
num("rp_hire", f(X$hire, 0))
num("rp_need", f(X$need, 0))
num("rp_x", f(X$hire / X$need, 1))
num("rp_sub", f(X$subsidy, 0))

# ------------------------------------------------------------------------------
# 21. Table 10: programmes, children's farm work and harvests (tab_programmes)
# ------------------------------------------------------------------------------
PP <- rd_("programmes_panel")
PC <- rd_("programmes_cross")
pl <- c(sct = "Cash transfer", works = "Public works", coupon = "Input coupon")
# one programme, one version -> estimate row and standard error row
pr <- function(d, v, prg, ys, dg, sc = rep(1, length(ys))) {
  x <- lapply(ys, function(y) d[outcome == y & version == v & sub("_next", "", programme) == prg])
  g <- function(h) mapply(function(q, k, m) if (nrow(q)) h(q, k, m) else "", x, dg, sc)
  list(
    c(paste0("\\quad ", pl[[prg]]), g(function(q, k, m) paste0(f(m * q$b, k), st(q$p)))),
    c("", g(function(q, k, m) se(m * q$se, k)))
  )
}
yj <- c("farm_days", "farm_any", "ly")
dj <- c(1, 1, 1)
sj <- c(1, 1, 100)
nn <- function(d, v, ys) {
  sapply(ys, function(y) {
    q <- d[outcome == y & version == v]
    if (nrow(q)) f(q$n[1], 0) else ""
  })
}
tab(
  "programmes",
  "Public programmes, children's farm work and harvests",
  "lrrr",
  c(
    "& Farm days & Any farm work & Crop output \\\\",
    "& per child & (points) & ($100\\times$ log) \\\\"
  ),
  c(
    list("Same households over time"),
    pr(PP, "same year", "sct", yj, dj, sj),
    pr(PP, "same year", "works", yj, dj, sj),
    pr(PP, "same year", "coupon", yj, dj, sj),
    list(c("\\quad Household-rounds", nn(PP, "same year", yj))),
    list("MID", "Programmes of the next round"),
    pr(PP, "next round", "sct", yj, dj, sj),
    pr(PP, "next round", "works", yj, dj, sj),
    pr(PP, "next round", "coupon", yj, dj, sj),
    list(c("\\quad Household-rounds", nn(PP, "next round", yj))),
    list("MID", "Neighbours, cross-sections of 2016, 2019 and 2024"),
    pr(PC, "neighbours", "sct", yj, dj, sj),
    pr(PC, "neighbours", "works", yj, dj, sj),
    list(c("\\quad Children", nn(PC, "neighbours", yj)))
  ),
  paste(
    "Children aged 10--17 in rural areas. The cash transfer of the government and public works refer to the last 12 months, coupons to the last rainy season. First two panels: means over the children of a household (output: farms with a recorded harvest), with effects of the household and of region by month of interview; the second adds receipt in the next survey round to the first. Third panel: children, with effects of enumeration area by round and of age by sex, survey weights. Controls are the size and composition of the household, its land, and the sex and age of the head, in the third panel also schooling of the head and orphanhood. Standard errors clustered by enumeration area.",
    SIG
  ),
  "\\footnotesize"
)
gp <- function(d, v, y, prg) d[outcome == y & version == v & programme == prg]
x <- gp(PP, "same year", "farm_days", "sct")
num("pg_sct", f(x$b, 1))
num("pg_sct_se", f(x$se, 1))
num("pg_sct_sw", f(x$switch, 0))
x <- gp(PC, "neighbours", "farm_days", "sct")
num("pg_nb", f(x$b, 1))
num("pg_nb_se", f(x$se, 1))
num("pg_nb_lo", f(abs(x$b - 1.96 * x$se), 1))
num("pg_nb_mean", f(x$mean, 0))
x <- gp(PP, "same year", "farm_days", "coupon")
num("pg_cp", f(x$b, 1))
num("pg_cp_se", f(x$se, 1))
num("pg_cp_mean", f(x$mean, 0))
x <- gp(PP, "same year", "ly", "coupon")
num("pg_out", f(100 * (exp(x$b) - 1), 0))
num("pg_out_lo", f(100 * (exp(x$b - 1.96 * x$se) - 1), 0))
num("pg_out_hi", f(100 * (exp(x$b + 1.96 * x$se) - 1), 0))
x <- gp(PP, "next round", "farm_days", "works_next")
num("pg_wn", f(abs(x$b), 0))

# ------------------------------------------------------------------------------
# 22. Remaining numbers for the text, and output of all numbers
# ------------------------------------------------------------------------------
HR <- rd_("hours")
V <- rd_("value_day")
num("kid_share", f(HR$share, 0))
x <- rd_("hour_limits")
num("hl_k1", f(x$ratio[1], 2))
num("hl_k2", f(x$ratio[2], 2))
num("hl_p1", f(x$p_equal[1], 2))
num("hours_k", f(HR$hours_child, 1))
num("hours_a", f(HR$hours_adult, 1))
num("d_ratio13", f(V[, 100 * mean(child / pay1013)], 0))
num("d_ratio13_lo", f(V[, 100 * min(child / pay1013)], 0))
num("d_ratio13_hi", f(V[, 100 * max(child / pay1013)], 0))
num("d_gapk_lo", f(V[, 100 * min(child / pay1417)], 0))
num("d_gapk_hi", f(V[, 100 * max(child / pay1417)], 0))
for (k in c("own as instruments", "own as instruments, schooling", "own only")) {
  x <- w_(k)
  q <- c(
    "own as instruments" = "own",
    "own as instruments, schooling" = "owns",
    "own only" = "ownf"
  )[[k]]
  num(paste0("th_", q), f(x$theta, 2))
  num(paste0("th_", q, "_lo"), f(x$lo, 2))
  num(paste0("th_", q, "_hi"), f(x$hi, 2))
}
num("oth_share", f(rd_("theta_family")$other, 0))
num("v_rf1", f(rd_("theta_family")$day1013, 0))
num("v_rf2", f(rd_("theta_family")$day1417, 0))
# Inflation: payment in prices of October 2026, and harvests in prices of the harvest months
x <- rd_("today")
num("pf_rise", f(x$rise, 0))
num("pf_inf", f(x$inflation, 1))
num("pf_loss", f(x$loss, 0))
num("pf_bud", f(abs(x$budget_real), 0))
num("pf_pay", f(1000 * round(x$pay / 1000), 0))
num("pf_all", f(x$share_all, 0))
num("pf_young", f(x$share_young, 0))
x <- rd_("prices")
num("pf_day", f(x$day[2], 0))
num("pf_need", f(x$need[2], 0))
num("pf_cov", f(x$covered[2], 0))
# Longer casual days: farm value relative to pay if a casual day lasts as long as on days of single jobs
num("ch_adj", f(100 * mean(V$adult / V$pay2564) * CWH / HR$hours_adult, 0))
# Share of children's days that adults would have to report for pay and productivity to be equal, ages 10-13
num("pp_close", f(100 * x1("day", "k1")$ratio / x1("day", "k1")$theta, 0))
save_num()
