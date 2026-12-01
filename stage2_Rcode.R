# EDUR7126 | Stage 2: Basic Analysis and Findings
# Rurality, SES, and Postsecondary Enrollment (HSLS:09)
# Run from a fresh R session. Install packages once: install.packages(c("survey", "ggplot2"))
# Revised figures: monochrome point-range / forest plots; 400 dpi PNG and vector PDF.
# All model fitting, tables and diagnostics are retained from the validated Stage 2 script.
# Select HSLS_analysis_data(1).csv OR the original HSLS student .RData file.
# Outputs: stage2_results/ next to the selected input. Input is never modified.
# NCES 2018-140, Chapter 6, section 6.5.1, equation 6-1: standard BRR,
# 200 replicates, full-estimate centering (mse=TRUE).
# https://nces.ed.gov/pubs2018/2018140.pdf
# W4W1STU does not fully adjust for transcript or complete-case nonresponse.
# Category labels and reserve codes must be checked against the official codebook.
# No Rurality x SES interaction: reserved for Stage 3.

if (!requireNamespace("survey", quietly = TRUE)) {
  stop('Install survey first: install.packages("survey")')
}
library(survey)
if (!requireNamespace("ggplot2", quietly = TRUE)) {
  stop('Install ggplot2 first: install.packages("ggplot2")')
}
library(ggplot2)

# 1. Import / optionally reproduce Stage 1 preparation ----------------------
input <- file.choose()
outdir <- file.path(dirname(input), "stage2_results")
dir.create(outdir, showWarnings = FALSE, recursive = TRUE)
save_csv <- function(x, name) {
  write.csv(x, file.path(outdir, name), row.names = FALSE, na = "")
}
rep_names <- sprintf("W4W1STU%03d", 1:200)
vars <- c("X4EVRATNDCLG", "X1LOCALE", "X1SES", "X1SEX", "X1RACE",
          "X3TGPATOT", "X1TXMTSCOR", "X4HSCOMPSTAT")
required <- c(vars, "W4W1STU", rep_names)
from_raw <- grepl("\\.(rdata|rda)$", input, ignore.case = TRUE)
if (from_raw) {
  env <- new.env()
  loaded <- load(input, envir = env)
  candidates <- loaded[vapply(loaded, function(nm) {
    x <- env[[nm]]
    is.data.frame(x) && all(required %in% toupper(names(x)))
  }, logical(1))]
  if (length(candidates) != 1L) stop("Expected one HSLS student data frame.")
  raw <- env[[candidates[1]]]
  names(raw) <- toupper(names(raw))
  a <- raw[, required, drop = FALSE]
  # Reproduce Stage 1 provisional reserve-code treatment exactly.
  # Confirm with codebook before final submission; do NOT discard valid negative SES.
  for (v in setdiff(vars, "X1SES")) a[[v]][a[[v]] %in% (-9:-1)] <- NA
  a$X1SES[a$X1SES %in% (-9:-5)] <- NA
  a$rural <- ifelse(a$X1LOCALE %in% 1:4, as.integer(a$X1LOCALE == 4), NA_integer_)
  grads <- a[which(a$X4HSCOMPSTAT == 1), , drop = FALSE]
  model_vars <- c("X4EVRATNDCLG", "rural", "X1SES", "X1SEX", "X1RACE", "X3TGPATOT", "X1TXMTSCOR")
  cc <- complete.cases(grads[, model_vars]) & grads$X4EVRATNDCLG %in% 0:1
  # Stage 1's valid-outcome and diploma counts are separate checks, not necessarily nested.
  flow <- data.frame(Check = c("Original student records", "Valid binary outcome (all records)",
                               "Regular diploma (all records)", "Complete cases among diploma recipients"),
                     N = c(nrow(a), sum(a$X4EVRATNDCLG %in% 0:1), nrow(grads), sum(cc)))
  save_csv(flow, "optional_sample_screening.csv")
  save_csv(data.frame(Variable = model_vars,
    Missing_N = colSums(is.na(grads[, model_vars])),
    Missing_percent = 100 * colMeans(is.na(grads[, model_vars]))), "optional_missingness.csv")
  # Available-case descriptive comparison; does not establish absence of selection bias.
  sel <- lapply(list(Included = grads[cc, ], Excluded = grads[!cc, ]), function(x) {
    vals <- cbind(rural = x$rural, enrollment = x$X4EVRATNDCLG,
                  ses = x$X1SES, gpa = x$X3TGPATOT, math = x$X1TXMTSCOR)
    data.frame(Variable = colnames(vals), Available_N = colSums(!is.na(vals)),
               Mean = colMeans(vals, na.rm = TRUE))
  })
  save_csv(do.call(rbind, Map(function(x, n) cbind(Group = n, x), sel, names(sel))),
           "optional_selection_comparison.csv")
  d <- grads[cc, , drop = FALSE]
} else {
  if (!grepl("\\.csv$", input, ignore.case = TRUE)) stop("Choose a CSV or RData file.")
  d <- read.csv(input)
}
stopifnot(all(required %in% names(d)))
if (!"rural" %in% names(d)) d$rural <- as.integer(d$X1LOCALE == 4)
stopifnot(!anyNA(d[, c(required, "rural")]),
          all(d$X4EVRATNDCLG %in% 0:1), all(d$X4HSCOMPSTAT == 1),
          all(d$X1LOCALE %in% 1:4), all(d$rural == as.integer(d$X1LOCALE == 4)),
          all(d$X1SEX %in% 1:2), all(d$X1RACE %in% 1:8),
          all(is.finite(as.matrix(d[, c("X1SES", "X3TGPATOT", "X1TXMTSCOR")]))),
          all(is.finite(d$W4W1STU)), all(d$W4W1STU > 0),
          all(is.finite(as.matrix(d[, rep_names]))),
          all(as.matrix(d[, rep_names]) >= 0),
          all(colSums(d[, rep_names]) > 0))
if (nrow(d) != 13954L) warning("Sample size differs from the Stage 1 cleaned sample; investigate.")
d$enrollment <- d$X4EVRATNDCLG
d$ses <- d$X1SES
d$sex <- factor(d$X1SEX, levels = 1:2)
d$race <- factor(d$X1RACE, levels = c(8, 1:7))
d$gpa <- d$X3TGPATOT
d$math10 <- d$X1TXMTSCOR / 10
# For report labels only. Replace codes after verifying the official codebook.
sex_labels <- setNames(paste("Sex code", 1:2), 1:2)
race_labels <- setNames(paste("Race code", 1:8), 1:8)

# 2. Complex survey design --------------------------------------------------
des <- svrepdesign(data = d, weights = ~W4W1STU,
                   repweights = as.matrix(d[, rep_names]),
                   type = "BRR", combined.weights = TRUE, mse = TRUE)
zcrit <- qnorm(.975)

# 3. Table 1: weighted descriptive statistics ------------------------------
rates <- svyby(~enrollment, ~rural, des, svymean,
               vartype = c("se", "ci"), covmat = TRUE)
save_csv(rates, "stage2_weighted_enrollment.csv")
# Direct design-based estimate of the observed difference, not separate CIs.
gap <- svycontrast(rates, c(-1, 1))
observed_gap <- data.frame(Estimate_pp = 100 * as.numeric(coef(gap)),
                           SE_pp = 100 * as.numeric(SE(gap)))
observed_gap$CI_low <- observed_gap$Estimate_pp - zcrit * observed_gap$SE_pp
observed_gap$CI_high <- observed_gap$Estimate_pp + zcrit * observed_gap$SE_pp
save_csv(observed_gap, "stage2_observed_gap.csv")
fmt <- function(x, digits = 3) formatC(x, format = "f", digits = digits)
ci <- function(est, lo, hi, digits = 3) paste0(fmt(est, digits), " [", fmt(lo, digits), ", ", fmt(hi, digits), "]")
fmt_p <- function(p) ifelse(p < .001, "< .001", fmt(p))
wmean <- function(x, w) weighted.mean(x, w)
# Weighted population SD (denominator sum of weights), not standard error.
w_sd <- function(x, w) sqrt(weighted.mean((x - weighted.mean(x, w))^2, w))
describe <- function(x) {
  w <- x$W4W1STU
  c(as.character(nrow(x)), fmt(100 * mean(x$enrollment), 2),
    fmt(100 * wmean(x$enrollment, w), 2),
    vapply(list(x$ses, x$gpa, x$math10 * 10), function(v) {
      paste0(fmt(wmean(v, w), 2), " (", fmt(w_sd(v, w), 2), ")")
    }, character(1)),
    vapply(1:2, function(k) fmt(100 * wmean(x$X1SEX == k, w), 2), character(1)),
    vapply(1:8, function(k) fmt(100 * wmean(x$X1RACE == k, w), 2), character(1)))
}
t1 <- data.frame(Variable = c("N (unweighted)", "Enrollment (% unweighted)",
  "Enrollment (% weighted)", "Family SES, mean (SD)", "High school GPA, mean (SD)",
  "Math score, mean (SD)", paste0(sex_labels, " (%)"), paste0(race_labels, " (%)")),
  Overall = describe(d), Non_rural = describe(d[d$rural == 0, ]),
  Rural = describe(d[d$rural == 1, ]), check.names = FALSE)
save_csv(t1, "Table1_descriptive_statistics.csv")

# 4. Table 2: primary logistic regression -----------------------------------
m1 <- svyglm(enrollment ~ rural, design = des, family = quasibinomial())
m2 <- svyglm(enrollment ~ rural + ses + sex + race + gpa + math10,
             design = des, family = quasibinomial())
stopifnot(m1$converged, m2$converged, all(is.finite(coef(m1))), all(is.finite(coef(m2))))
# Use normal-reference Wald intervals/tests, consistently with the earlier results.
or_table <- function(model) {
  b <- coef(model); se <- sqrt(diag(vcov(model)))
  data.frame(term = names(b), OR = exp(b), CI_low = exp(b - zcrit * se),
             CI_high = exp(b + zcrit * se), p_normal = 2 * pnorm(-abs(b / se)),
             row.names = NULL)
}
tab1 <- or_table(m1); tab2 <- or_table(m2)
save_csv(tab1, "stage2_model1_OR.csv"); save_csv(tab2, "stage2_model2_OR.csv")
term_labels <- c(rural = "Rural school (vs non-rural)", ses = "Family SES (per unit)",
                 sex2 = paste(sex_labels["2"], "vs", sex_labels["1"]),
                 setNames(paste(race_labels[as.character(1:7)], "vs", race_labels["8"]), paste0("race", 1:7)),
                 gpa = "GPA (per point)", math10 = "Math score (per 10 points)")
# Strip intercept from the publication table; full estimates remain in raw CSVs.
terms <- tab2$term[tab2$term != "(Intercept)"]
extract_cell <- function(x, term) {
  j <- match(term, x$term)
  if (is.na(j)) return(c("--", "--"))
  c(ci(x$OR[j], x$CI_low[j], x$CI_high[j]), fmt_p(x$p_normal[j]))
}
c1 <- t(vapply(terms, function(k) extract_cell(tab1, k), character(2)))
c2 <- t(vapply(terms, function(k) extract_cell(tab2, k), character(2)))
t2 <- data.frame(Predictor = unname(term_labels[terms]), Model1_OR_CI = c1[,1],
                 Model1_p = c1[,2], Model2_OR_CI = c2[,1], Model2_p = c2[,2])
t2 <- rbind(t2, data.frame(Predictor = "N (unweighted)", Model1_OR_CI = as.character(nobs(m1)),
                          Model1_p = "", Model2_OR_CI = as.character(nobs(m2)), Model2_p = ""))
save_csv(t2, "Table2_logistic_regression.csv")

# 5. Table 3: adjusted probabilities, CORRECTED replicate fitting ------------
# Refit the model AND reweight the standardization distribution in every replicate.
# Store weights as a data column: glm must not accidentally use the full-sample weights.
standardize <- function(w, data) {
  data$.brr_weight <- w / mean(w)
  fit <- glm(formula(m2), data = data, weights = .brr_weight, family = quasibinomial())
  stopifnot(fit$converged, all(is.finite(coef(fit))))
  n0 <- data; n0$rural <- 0L
  n1 <- data; n1$rural <- 1L
  p0 <- weighted.mean(predict(fit, newdata = n0, type = "response"), w)
  p1 <- weighted.mean(predict(fit, newdata = n1, type = "response"), w)
  c(Non_rural = p0, Rural = p1, Rural_minus_non_rural = p1 - p0)
}
prob <- withReplicates(des, standardize)
p <- coef(prob); se <- sqrt(diag(vcov(prob)))
prob_table <- data.frame(Quantity = names(p), Estimate = 100 * as.numeric(p),
                         SE = 100 * as.numeric(se), CI_low = 100 * (p - zcrit * se),
                         CI_high = 100 * (p + zcrit * se), row.names = NULL)
save_csv(prob_table, "stage2_adjusted_probabilities.csv")
t3 <- data.frame(Quantity = c("Non-rural (%)", "Rural (%)", "Rural minus non-rural (pp)"),
                 Estimate = fmt(prob_table$Estimate, 2), SE = fmt(prob_table$SE),
                 CI_95 = paste0("[", fmt(prob_table$CI_low, 2), ", ", fmt(prob_table$CI_high, 2), "]"))
save_csv(t3, "Table3_adjusted_probabilities.csv")

# 6. Diagnostics and Table 4: sensitivity -----------------------------------
m2_spline <- svyglm(enrollment ~ rural + splines::ns(ses, df = 3) + sex + race +
                      splines::ns(gpa, df = 3) + splines::ns(math10, df = 3),
                    design = des, family = quasibinomial())
stopifnot(m2_spline$converged, all(is.finite(coef(m2_spline))))
wald <- anova(m2, m2_spline, method = "Wald", test = "F")
# Unweighted standard errors are naive; not the primary inference.
m2_unweighted <- glm(formula(m2), data = d, family = binomial())
stopifnot(m2_unweighted$converged)
rural_row <- function(model, label) {
  out <- or_table(model)
  cbind(Model = label, out[out$term == "rural", , drop = FALSE])
}
sensitivity <- rbind(rural_row(m2, "Primary survey-weighted"),
                     rural_row(m2_spline, "Survey-weighted spline"),
                     rural_row(m2_unweighted, "Unweighted (naive SE)"))
save_csv(sensitivity, "stage2_sensitivity.csv")
t4 <- data.frame(Model = sensitivity$Model,
                 OR_CI = ci(sensitivity$OR, sensitivity$CI_low, sensitivity$CI_high),
                 p = fmt_p(sensitivity$p_normal))
save_csv(t4, "Table4_sensitivity_analysis.csv")

# 7. Publication-style figures -----------------------------------------------
# Use the fitted results directly, not manually entered estimates.
# Output folder and PNG filenames are unchanged so the HTML report stays linked.
# The observed and adjusted probability CIs both use BRR variance estimation.

# Shared monochrome theme: readable at manuscript size and in grayscale.
pub_theme <- theme_classic(base_size = 11, base_family = "sans") +
  theme(
    axis.title = element_text(size = 11, colour = "black"),
    axis.text = element_text(size = 10, colour = "black"),
    axis.line = element_line(linewidth = .4, colour = "black"),
    axis.ticks = element_line(linewidth = .35, colour = "black"),
    legend.position = "top",
    legend.title = element_blank(),
    legend.text = element_text(size = 10),
    plot.margin = margin(9, 12, 9, 10),
    plot.background = element_rect(fill = "white", colour = NA)
  )

# Figure 1: observed and adjusted enrollment probabilities.
# Explicit group locations keep all layers aligned and labels above their CIs.
ri <- match(c(0, 1), rates$rural)
pi <- match(c("Non_rural", "Rural"), prob_table$Quantity)
stopifnot(!anyNA(ri), !anyNA(pi))
fig1_data <- data.frame(
  Group = rep(c("Observed (weighted)", "Adjusted (standardized)"), each = 2),
  Locale = factor(rep(c("Non-rural", "Rural"), 2), levels = c("Non-rural", "Rural")),
  x = c(.82, 1.18, 1.82, 2.18),
  Estimate = c(100 * rates$enrollment[ri], prob_table$Estimate[pi]),
  CI_low = c(100 * rates$ci_l[ri], prob_table$CI_low[pi]),
  CI_high = c(100 * rates$ci_u[ri], prob_table$CI_high[pi])
)
# Focus the y-axis on the estimates (point-range plot, not bars).
# Expand automatically if a different valid sample gives different estimates.
y_low <- max(0, min(65, 5 * floor((min(fig1_data$CI_low) - 1) / 5)))
y_high <- max(85, 5 * ceiling((max(fig1_data$CI_high) + 2) / 5))
fig1_data$Label_y <- fig1_data$CI_high + .045 * (y_high - y_low)
p1 <- ggplot(fig1_data, aes(x = x, y = Estimate, shape = Locale)) +
  geom_hline(yintercept = seq(y_low, y_high, 5), colour = "grey90", linewidth = .3) +
  geom_errorbar(aes(ymin = CI_low, ymax = CI_high), width = .075,
                linewidth = .55, colour = "grey20") +
  geom_point(size = 2.8, colour = "black", fill = "white", stroke = .8) +
  geom_text(aes(y = Label_y, label = sprintf("%.1f%%", Estimate)),
            size = 3.2, vjust = 0, colour = "black", show.legend = FALSE) +
  scale_shape_manual(values = c("Non-rural" = 16, "Rural" = 17)) +
  scale_x_continuous(breaks = 1:2,
    labels = c("Observed\n(weighted)", "Adjusted\n(standardized)"),
    limits = c(.48, 2.52), expand = expansion(mult = 0)) +
  scale_y_continuous(breaks = seq(y_low, y_high, 5),
    expand = expansion(mult = 0)) +
  coord_cartesian(ylim = c(y_low, y_high)) +
  labs(x = NULL, y = "Postsecondary enrollment probability (%)") +
  pub_theme +
  theme(axis.ticks.x = element_blank(), legend.margin = margin(0, 0, 2, 0))

# Figure 2: forest plot with the benchmark from Koricich et al. (2018).
# The benchmark is a published point estimate; no CI is supplied to this plot.
main <- rbind(rural_row(m1, "Model 1: Unadjusted"),
              rural_row(m2, "Model 2: Adjusted"))
fig2_data <- data.frame(
  Model = c(as.character(main$Model), "Koricich et al. (2018)"),
  y = 3:1,
  OR = c(main$OR, .846),
  CI_low = c(main$CI_low, NA_real_),
  CI_high = c(main$CI_high, NA_real_),
  Type = c("Current study", "Current study", "Original study")
)
with_ci <- fig2_data[!is.na(fig2_data$CI_low), , drop = FALSE]
# Restore the original logarithmic OR axis and show both axis lines.
x_low <- min(.59, min(with_ci$CI_low) * .98, min(fig2_data$OR) * .98)
x_high <- max(1.10, max(with_ci$CI_high) * 1.02, max(fig2_data$OR) * 1.02)
p2 <- ggplot(fig2_data, aes(x = OR, y = y)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey50", linewidth = .45) +
  geom_segment(data = with_ci, aes(x = CI_low, xend = CI_high, yend = y),
               linewidth = .65, colour = "grey20") +
  geom_point(aes(shape = Type), size = 2.9, colour = "black", fill = "white", stroke = .8) +
  geom_text(aes(label = sprintf("%.3f", OR)), nudge_y = -.25,
            size = 3.2, colour = "black") +
  scale_shape_manual(values = c("Current study" = 16, "Original study" = 23)) +
  scale_y_continuous(breaks = 3:1, labels = fig2_data$Model,
                     limits = c(.55, 3.45), expand = expansion(mult = 0)) +
  scale_x_log10(breaks = function(limits) {
    if (limits[1] >= .55 && limits[2] <= 1.2) seq(.6, 1.1, .1)
    else scales::breaks_log(n = 6)(limits)
  }, labels = scales::label_number(), expand = expansion(mult = 0)) +
  coord_cartesian(xlim = c(x_low, x_high)) +
  labs(x = "Rural school odds ratio (log scale)", y = "Model") +
  pub_theme +
  theme(legend.position = "none", axis.line.y = element_line(linewidth = .4, colour = "black"),
        axis.ticks.y = element_line(linewidth = .35, colour = "black"), axis.text.y = element_text(hjust = 1))

# PNGs overwrite the original figures in stage2_results; PDFs are vector versions.
export_figure <- function(plot, stem, width, height) {
  ggsave(file.path(outdir, paste0(stem, ".png")), plot = plot,
         width = width, height = height, units = "in", dpi = 400, bg = "white")
  ggsave(file.path(outdir, paste0(stem, ".pdf")), plot = plot,
         width = width, height = height, units = "in", device = "pdf", bg = "white")
}
export_figure(p1, "Figure1_enrollment_probabilities", 6.2, 3.8)
export_figure(p2, "Figure2_rural_odds_ratios", 6.2, 3.3)
# Save numeric plotting inputs for reproducibility.
save_csv(fig1_data, "Figure1_plot_data.csv")
save_csv(fig2_data, "Figure2_plot_data.csv")

# 8. One HTML file with report-ready tables (open in browser, copy into Word) --
# Three-rule style: top, header separator and bottom; no vertical borders.
escape_html <- function(x) {
  x <- gsub("&", "&amp;", as.character(x), fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}
html_table <- function(x, title, note) {
  headers <- gsub("_", " ", names(x), fixed = TRUE)
  rows <- apply(x, 1, function(r) paste0("<tr>", paste0("<td>", escape_html(r), "</td>", collapse = ""), "</tr>"))
  c(paste0("<h2>", escape_html(title), "</h2>"), "<table><thead><tr>",
    paste0("<th>", escape_html(headers), "</th>", collapse = ""), "</tr></thead><tbody>",
    rows, "</tbody></table>", paste0("<p class='note'>Note. ", escape_html(note), "</p>"))
}
html <- c('<!doctype html><html lang="en"><head><meta charset="utf-8"><title>Stage 2 Results</title>',
  '<style>body{font:15px Georgia,serif;max-width:950px;margin:40px auto;padding:0 20px;color:#222} h1{font-size:25px}h2{font-size:17px;margin-top:32px}table{border-collapse:collapse;border-top:2px solid;border-bottom:2px solid;width:100%;font-size:14px}th,td{padding:6px 9px;text-align:right}th{border-bottom:1px solid}td:first-child,th:first-child{text-align:left}.note{font-size:13px;line-height:1.4}figure{margin:26px 0}img{max-width:100%}figcaption{font-size:14px}</style></head><body>',
  '<h1>EDUR7126 | Stage 2 Results</h1>',
  html_table(t1, "Table 1. Descriptive statistics by school locale", "N and unweighted enrollment rates are unweighted; other statistics use W4W1STU. SD is the weighted population standard deviation. Sex and race codes require official codebook labels."),
  html_table(t2, "Table 2. Survey-weighted logistic regression", "ORs with 95% normal-reference Wald confidence intervals. BRR with 200 replicates. Reference categories: non-rural, sex code 1, race code 8."),
  html_table(t3, "Table 3. Adjusted predicted enrollment probabilities", "Marginal standardization over the same weighted analytical sample. Each BRR replicate refits the model and reweights the target distribution. pp = percentage points."),
  html_table(t4, "Table 4. Sensitivity analysis", "All models use the same complete cases. The unweighted model uses naive standard errors; it is not the primary inference."),
  '<figure><img src="Figure1_enrollment_probabilities.png"><figcaption>Figure 1. Survey-weighted observed and adjusted predicted probabilities of postsecondary enrollment by school locale. Error bars represent 95% BRR confidence intervals. The vertical axis is restricted to the range around the estimates for readability.</figcaption></figure>',
  '<figure><img src="Figure2_rural_odds_ratios.png"><figcaption>Figure 2. Odds ratios for rural school background. Filled circles represent the current study estimates with 95% BRR Wald confidence intervals. The open diamond represents the published benchmark from Koricich et al. (2018); its confidence interval is not plotted. The horizontal axis uses a logarithmic scale. The dashed line indicates OR = 1.</figcaption></figure>',
  '</body></html>')
writeLines(html, file.path(outdir, "Stage2_tables_and_figures.html"), useBytes = TRUE)

# 9. Save diagnostics, outputs and reproducibility information ----------------
log <- capture.output({
  cat("Input:", basename(input), "\nN:", nrow(d), "\nReplicates:", length(rep_names), "\n")
  cat("Design df:", degf(des), "\n")
  print(summary(d$W4W1STU)); print(quantile(d$W4W1STU, c(.01, .95, .99)))
  print(table(d$rural, d$enrollment)); print(table(d$sex, d$enrollment)); print(table(d$race, d$enrollment))
  cat("Convergence (M1, M2, spline):", m1$converged, m2$converged, m2_spline$converged, "\n")
  cat("Fitted probability summary:\n"); print(summary(fitted(m2)))
  cat("Observed gap:\n"); print(observed_gap)
  print(tab1); print(tab2); print(prob_table); print(wald); print(sensitivity)
  if (!from_raw) cat("\nOriginal records not supplied: missingness and exclusion comparisons cannot be evaluated from this complete-case CSV.\n")
  cat("\nSingle-variable cross-tabs cannot rule out multivariable separation.\n")
  cat("W4W1STU cannot fully account for transcript and complete-case missingness.\n")
  cat("Estimates are associational, not causal.\n\n")
  print(sessionInfo())
})
writeLines(log, file.path(outdir, "stage2_diagnostics.txt"))
print(t1); print(t2); print(t3); print(t4); print(wald)
if (interactive()) { print(p1); print(p2) }
cat("\nDone. Results saved to:\n", normalizePath(outdir), "\n")
