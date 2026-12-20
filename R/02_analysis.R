# ---------------------------------------------------------------------------
# 02_analysis.R  --  every test and regression of the paper.
#   Input : output/panel.csv, output/subjects.csv
#   Output: output/tables/*.csv and *.tex (Tables 1 to 4 and A1), and the numbers quoted
#           in the text (registered with num() and pval(), written to output/numbers.csv
#           and output/numbers.tex)
# ---------------------------------------------------------------------------
source(file.path(Sys.getenv("REPLICATION_ROOT", unset = getwd()), "R", "00_setup.R"))
tab_dir <- P("output", "tables")
panel <- read.csv(P("output", "panel.csv"))
subj  <- read.csv(P("output", "subjects.csv"), fileEncoding = "UTF-8")
groups <- c("MI", "UP", "CD")
pairs  <- list(c("MI", "CD"), c("UP", "CD"), c("MI", "UP"))
panel$treatment <- factor(panel$treatment, levels = c("Base", groups))
panel$group     <- factor(panel$group, levels = c("CD", "MI", "UP"))
# Changes are differences of 10-period means; round away floating-point noise so that
# equal changes are treated as ties by the rank tests.
for (v in c("d_work_time", "d_output", "d_output_wt")) subj[[v]] <- round(subj[[v]], 8)

# ---- Table 1: sample and balance ----------------------------------------------
bal <- subj %>% group_by(group) %>%
  summarise(n = n(), age_sd = sd(age, na.rm = TRUE), female = mean(female),
            age = mean(age, na.rm = TRUE),
            work_time_1 = mean(work_time_1), output_1 = mean(output_1),
            output_wt_1 = mean(output_wt_1), .groups = "drop")
bal_p <- c(
  female      = chisq.test(table(subj$group, subj$female))$p.value,
  age         = kruskal.test(age ~ group, subj)$p.value,
  # Fisher's exact test: several cells of the 3 x 4 table have expected counts below 5
  charity     = fisher.test(table(subj$group, subj$charity_name), workspace = 2e7)$p.value,
  work_time_1 = kruskal.test(work_time_1 ~ group, subj)$p.value,
  output_1    = kruskal.test(output_1 ~ group, subj)$p.value,
  output_wt_1 = kruskal.test(output_wt_1 ~ group, subj)$p.value)
write.csv(bal, file.path(tab_dir, "table1_balance.csv"), row.names = FALSE)
write.csv(data.frame(test = names(bal_p), p = bal_p), file.path(tab_dir, "table1_balance_tests.csv"), row.names = FALSE)
# ---- Table 2: descriptives by treatment cell ----------------------------------
desc <- panel %>% group_by(treatment) %>%
  summarise(share_full_time = mean(work_time >= 90), share_no_work = mean(work_time <= 0),
            work_time = mean(work_time), output = mean(output), output_wt = mean(output_wt),
            obs = n(), .groups = "drop")
write.csv(desc, file.path(tab_dir, "table2_descriptives.csv"), row.names = FALSE)

# Wald test of CD against the average of the two monetary treatments (the pre-registered
# hypotheses compare CD with "the two monetary treatments")
lincom_pool <- function(m, mi, up, cd) {
  cf <- coef(m); V <- vcov(m); w <- setNames(c(.5, .5, -1), c(mi, up, cd))
  d <- sum(w * cf[names(w)]); se <- sqrt(drop(t(w) %*% V[names(w), names(w)] %*% w))
  c(diff = d, se = se, p = 2 * pt(-abs(d / se), fixest::degrees_freedom(m, "t")))
}

# ---- Table 3: pre-registered OLS (treatment dummies + period, all 20 periods) --
outcomes <- c(work_time = "Working time (s)", output = "Sliders completed", output_wt = "Sliders per working second")
prereg <- lapply(names(outcomes), function(y) est(as.formula(paste(y, "~ treatment + wperiod")), panel))
names(prereg) <- names(outcomes)
prereg_tab <- do.call(rbind, lapply(names(prereg), function(y) {
  m <- prereg[[y]]; ct <- coeftable(m)
  rows <- data.frame(outcome = y, term = rownames(ct), b = ct[, 1], se = ct[, 2], p = ct[, 4])
  ctr <- do.call(rbind, lapply(pairs, function(pq) {
    r <- lincom(m, paste0("treatment", pq[1]), paste0("treatment", pq[2]))
    data.frame(outcome = y, term = paste(pq, collapse = "-"), b = r["diff"], se = r["se"], p = r["p"])
  }))
  r <- lincom_pool(m, "treatmentMI", "treatmentUP", "treatmentCD")
  ctr <- rbind(ctr, data.frame(outcome = y, term = "Money-CD", b = r["diff"], se = r["se"], p = r["p"]))
  rbind(rows, ctr, data.frame(outcome = y, term = "N", b = nobs(m), se = NA, p = NA))
}))
write.csv(prereg_tab, file.path(tab_dir, "table3_preregistered.csv"), row.names = FALSE)

# ---- Table 4: subject-level changes (block 2 minus block 1) -------------------
set.seed(20230319)
perm_p <- function(a, b, R = 20000) {
  obs <- mean(a) - mean(b); pool <- c(a, b); na <- length(a)
  sims <- replicate(R, { s <- sample(pool); mean(s[1:na]) - mean(s[-(1:na)]) })
  (sum(abs(sims) >= abs(obs) - 1e-12) + 1) / (R + 1)
}
chg <- c(work_time = "d_work_time", output = "d_output", output_wt = "d_output_wt")
within <- do.call(rbind, lapply(names(chg), function(v) do.call(rbind, lapply(groups, function(g) {
  x <- subj[subj$group == g, chg[[v]]]
  data.frame(outcome = v, group = g, n = length(x),
             block1 = mean(subj[subj$group == g, paste0(v, "_1")]),
             block2 = mean(subj[subj$group == g, paste0(v, "_2")]),
             mean_change = mean(x), median_change = median(x), sd_change = sd(x),
             share_increase = mean(x > 0),
             wilcoxon_p = wilcox.test(x, exact = FALSE, correct = FALSE)$p.value)
}))))
between <- do.call(rbind, lapply(names(chg), function(v) {
  x <- split(subj[[chg[[v]]]], subj$group)
  out <- do.call(rbind, lapply(pairs, function(pq) {
    a <- x[[pq[1]]]; b <- x[[pq[2]]]
    tt <- t.test(a, b, var.equal = TRUE, conf.level = 0.90)
    inc <- rbind(c(sum(a > 0), sum(a <= 0)), c(sum(b > 0), sum(b <= 0)))
    data.frame(outcome = v, comparison = paste(pq, collapse = "-"),
               diff_mean = mean(a) - mean(b), ci90_low = tt$conf.int[1], ci90_high = tt$conf.int[2],
               t_p = t.test(a, b, var.equal = TRUE)$p.value,
               mannwhitney_p = wilcox.test(a, b, exact = FALSE, correct = TRUE)$p.value,
               permutation_p = perm_p(a, b),
               fisher_share_increase_p = fisher.test(inc)$p.value)
  }))
  out$mannwhitney_holm <- p.adjust(out$mannwhitney_p, "holm")
  a <- c(x[["MI"]], x[["UP"]]); b <- x[["CD"]]
  inc <- rbind(c(sum(a > 0), sum(a <= 0)), c(sum(b > 0), sum(b <= 0)))
  tt <- t.test(a, b, var.equal = TRUE, conf.level = 0.90)
  out <- rbind(out, data.frame(outcome = v, comparison = "Money-CD", diff_mean = mean(a) - mean(b),
               ci90_low = tt$conf.int[1], ci90_high = tt$conf.int[2], t_p = t.test(a, b, var.equal = TRUE)$p.value,
               mannwhitney_p = wilcox.test(a, b, exact = FALSE, correct = TRUE)$p.value,
               permutation_p = perm_p(a, b), fisher_share_increase_p = fisher.test(inc)$p.value,
               mannwhitney_holm = NA))
  out$kruskal_p <- kruskal.test(subj[[chg[[v]]]] ~ subj$group)$p.value
  out
}))
write.csv(within,  file.path(tab_dir, "table4a_within_group_changes.csv"), row.names = FALSE)
write.csv(between, file.path(tab_dir, "table4b_between_group_tests.csv"), row.names = FALSE)

# Minimum detectable difference in the change in working time (n = 39 per group, 5%, 80% power)
sd_change <- sd(subj$d_work_time)
mde <- power.t.test(n = 39, sd = sd_change, sig.level = 0.05, power = 0.8)$delta


# ---- Table 5: block-2 regressions with baseline control, and subject-FE diff-in-diff
b2 <- panel %>% filter(block == 2)
reg_b2 <- list(
  work_time = est(work_time ~ group + wperiod + work_time_1, b2),
  output    = est(output ~ group + wperiod + output_1, b2),
  output_wt = est(output_wt ~ group + wperiod + output_wt_1, b2))
panel$post_MI <- panel$post * (panel$group == "MI")
panel$post_UP <- panel$post * (panel$group == "UP")
reg_did <- list(
  work_time = est(work_time ~ post + post_MI + post_UP | sid + wperiod, panel),
  output    = est(output ~ post + post_MI + post_UP | sid + wperiod, panel),
  output_wt = est(output_wt ~ post + post_MI + post_UP | sid + wperiod, panel))
# The same two specifications with the two monetary treatments pooled
b2$money <- as.integer(b2$group %in% c("MI", "UP"))
panel$post_money <- panel$post * (panel$group %in% c("MI", "UP"))
reg_pool <- list(
  block2 = lapply(c(work_time = "work_time", output = "output", output_wt = "output_wt"), function(y)
    est(as.formula(paste0(y, " ~ money + wperiod + ", y, "_1")), b2)),
  did    = lapply(c(work_time = "work_time", output = "output", output_wt = "output_wt"), function(y)
    est(as.formula(paste0(y, " ~ post + post_money | sid + wperiod")), panel)))
pool5 <- do.call(rbind, lapply(names(reg_pool), function(sp) do.call(rbind, lapply(names(reg_pool[[sp]]), function(y) {
  ct <- coeftable(reg_pool[[sp]][[y]]); t <- if (sp == "block2") "money" else "post_money"
  data.frame(spec = sp, outcome = y, term = "Money-pooled", b = ct[t, 1], se = ct[t, 2], p = ct[t, 4])
}))))
tidy <- function(lst, spec) do.call(rbind, lapply(names(lst), function(y) {
  m <- lst[[y]]; ct <- coeftable(m)
  a <- if (spec == "block2") c("groupMI", "groupUP") else c("post_MI", "post_UP")
  rbind(data.frame(spec = spec, outcome = y, term = rownames(ct), b = ct[, 1], se = ct[, 2], p = ct[, 4]),
        data.frame(spec = spec, outcome = y, term = "MI-UP", b = lincom(m, a[1], a[2])["diff"],
                   se = lincom(m, a[1], a[2])["se"], p = lincom(m, a[1], a[2])["p"]),
        data.frame(spec = spec, outcome = y, term = "N", b = nobs(m), se = NA, p = NA))
}))
reg5 <- rbind(tidy(reg_b2, "block2"), tidy(reg_did, "did"), pool5)
write.csv(reg5, file.path(tab_dir, "table5_robustness_regressions.csv"), row.names = FALSE)

# ---- Additional analyses (Section 5.4 and Appendix Table A2) ---------------------
# (a) Room to increase working time: subjects who never used leisure in the baseline block
#     cannot increase their working time. Their number differs by chance across groups.
rest1 <- panel %>% filter(block == 1) %>% group_by(sid) %>% summarise(rested1 = any(work_time < 90), .groups = "drop")
subj <- left_join(subj, rest1, by = "sid")
norest <- table(factor(subj$group, levels = groups), subj$rested1)
p_norest <- fisher.test(norest)$p.value
R1 <- subj[subj$rested1, ]; R0 <- subj[!subj$rested1, ]
sub_tests <- function(d, v) {
  x <- split(d[[v]], d$group); a <- c(x$MI, x$UP); b <- x$CD
  inc <- function(a, b) fisher.test(rbind(c(sum(a > 0), sum(a <= 0)), c(sum(b > 0), sum(b <= 0))))$p.value
  c(mw_MICD = wilcox.test(x$MI, b, exact = FALSE)$p.value, mw_UPCD = wilcox.test(x$UP, b, exact = FALSE)$p.value,
    mw_MoneyCD = wilcox.test(a, b, exact = FALSE)$p.value,
    fi_MICD = inc(x$MI, b), fi_UPCD = inc(x$UP, b), fi_MoneyCD = inc(a, b))
}
rested_tab <- do.call(rbind, lapply(c(work_time = "d_work_time", output = "d_output"), function(v) {
  g <- R1 %>% group_by(group) %>% summarise(n = n(), mean = mean(.data[[v]]), median = median(.data[[v]]),
                                           share_up = mean(.data[[v]] > 0), .groups = "drop")
  cbind(variable = v, g, t(sub_tests(R1, v)))
}))
write.csv(rested_tab, file.path(tab_dir, "tableA2_rested_subjects.csv"), row.names = FALSE)

# (b) Intensity among periods actually worked: the pre-registered output per working second
#     is set to zero in periods without work, which mixes the extensive margin into it.
worked <- panel %>% filter(work_time > 0)
int_s <- worked %>% group_by(sid, group, block) %>% summarise(r = mean(output / work_time), .groups = "drop") %>%
  tidyr::pivot_wider(names_from = block, values_from = r, names_prefix = "b") %>% filter(!is.na(b1), !is.na(b2)) %>%
  mutate(d = round(b2 - b1, 8))
int_x <- split(int_s$d, int_s$group)
worked$output_wt_w <- worked$output / worked$work_time
int_did <- est(output_wt_w ~ post + post_MI + post_UP | sid + wperiod, worked)
int_did_pool <- est(output_wt_w ~ post + post_money | sid + wperiod, worked)

# (c) How much a point donated motivates relative to a point paid: ratio of the mean change in
#     output under CD to the mean change under the two monetary bonuses, with a 90% percentile
#     bootstrap interval (subjects resampled within groups). If the change from block 1 to block 2
#     contains a common block effect d >= 0 (the order confound), the ratio of the bonus effects
#     net of d, (CD - d) / (Money - d), is smaller than this ratio whenever CD < Money.
ratio_fun <- function(d) mean(d$d_output[d$group == "CD"]) / mean(d$d_output[d$group != "CD"])
set.seed(20230319)
idx <- split(seq_len(nrow(subj)), subj$group)
ratio_bs <- replicate(5000, ratio_fun(subj[unlist(lapply(idx, function(z) z[sample.int(length(z), replace = TRUE)])), ]))
ratio_ci <- quantile(ratio_bs, c(.05, .95))
ratio_wt_fun <- function(d) mean(d$d_work_time[d$group == "CD"]) / mean(d$d_work_time[d$group != "CD"])

# ---- Appendix: the original draft's specification (treatment x period interactions)
app <- lapply(names(outcomes), function(y) est(as.formula(paste(y, "~ treatment * wperiod")), panel))
names(app) <- names(outcomes)
appA <- do.call(rbind, lapply(names(app), function(y) {
  ct <- coeftable(app[[y]])
  data.frame(outcome = y, term = rownames(ct), b = ct[, 1], se = ct[, 2], p = ct[, 4])
}))
write.csv(appA, file.path(tab_dir, "tableA1_draft_interaction_spec.csv"), row.names = FALSE)

# ---- LaTeX tables ------------------------------------------------------------
stars <- function(p) ifelse(is.na(p), "", ifelse(p < .01, "^{***}", ifelse(p < .05, "^{**}", ifelse(p < .1, "^{*}", ""))))
cell  <- function(b, p, d = 3) sprintf("$%s%s$", formatC(b, format = "f", digits = d), stars(p))
secell <- function(se, d = 3) sprintf("(%s)", formatC(se, format = "f", digits = d))
fmtp <- function(p) ifelse(p < .001, "<0.001", formatC(p, format = "f", digits = 3))

# Table 3 (pre-registered)
get <- function(df, y, t, col) df[df$outcome == y & df$term == t, col]
dig <- c(work_time = 2, output = 2, output_wt = 4)
rowsT3 <- list(c("treatmentMI", "Money: piece rate (MI)"), c("treatmentUP", "Money: separate account (UP)"),
               c("treatmentCD", "Charity donation (CD)"), c("wperiod", "Period within block"),
               c("(Intercept)", "Constant"))
L <- c("\\begin{tabular}{lccc}", "\\toprule",
       " & Working time & Sliders & Sliders per \\\\",
       " & (s) & completed & working second \\\\",
       " & (1) & (2) & (3) \\\\", "\\midrule")
for (r in rowsT3) {
  L <- c(L, paste0(paste(r[2], paste(sapply(names(outcomes), function(y) cell(get(prereg_tab, y, r[1], "b"), get(prereg_tab, y, r[1], "p"), dig[[y]])), collapse = " & "), sep = " & "), " \\\\"))
  L <- c(L, paste0(paste("", paste(sapply(names(outcomes), function(y) secell(get(prereg_tab, y, r[1], "se"), dig[[y]])), collapse = " & "), sep = " & "), " \\\\"))
}
L <- c(L, "\\midrule", "\\multicolumn{4}{l}{\\textit{Pairwise tests of treatment coefficients ($p$-values)}} \\\\")
for (pq in c("MI-CD", "UP-CD", "MI-UP", "Money-CD"))
  L <- c(L, paste0(c("MI-CD" = "MI $=$ CD", "UP-CD" = "UP $=$ CD", "MI-UP" = "MI $=$ UP", "Money-CD" = "CD $=$ average of MI and UP")[[pq]], " & ", paste(sapply(names(outcomes), function(y) fmtp(get(prereg_tab, y, pq, "p"))), collapse = " & "), " \\\\"))
L <- c(L, "\\midrule", paste0("Observations & ", paste(rep(nobs(prereg[[1]]), 3), collapse = " & "), " \\\\"),
       paste0("Subjects (clusters) & ", paste(rep(nrow(subj), 3), collapse = " & "), " \\\\"), "\\bottomrule", "\\end{tabular}")
writeLines(L, file.path(tab_dir, "table3_preregistered.tex"))

# Table 4 (subject-level)
lab <- c(MI = "MI (piece rate)", UP = "UP (separate account)", CD = "CD (charity)")
L <- c("\\begin{tabular}{lcccccc}", "\\toprule",
       " & \\multicolumn{3}{c}{Working time (s)} & \\multicolumn{3}{c}{Sliders completed} \\\\",
       "\\cmidrule(lr){2-4}\\cmidrule(lr){5-7}",
       " & Mean & Median & Share up & Mean & Median & Share up \\\\", "\\midrule")
for (g in groups) {
  w <- within[within$group == g & within$outcome == "work_time", ]; o <- within[within$group == g & within$outcome == "output", ]
  L <- c(L, sprintf("%s & %s & %.1f & %.2f & %s & %.1f & %.2f \\\\", lab[g],
                    cell(w$mean_change, w$wilcoxon_p, 2), w$median_change, w$share_increase,
                    cell(o$mean_change, o$wilcoxon_p, 2), o$median_change, o$share_increase))
}
L <- c(L, "\\midrule", "\\multicolumn{7}{l}{\\textit{Between-group tests ($p$-values)}} \\\\",
       " & Rank & Perm. & Share up & Rank & Perm. & Share up \\\\")
for (pq in c("MI-CD", "UP-CD", "MI-UP", "Money-CD")) {
  w <- between[between$outcome == "work_time" & between$comparison == pq, ]
  o <- between[between$outcome == "output" & between$comparison == pq, ]
  L <- c(L, sprintf("%s & %s & %s & %s & %s & %s & %s \\\\", c("MI-CD" = "MI vs CD", "UP-CD" = "UP vs CD", "MI-UP" = "MI vs UP", "Money-CD" = "MI and UP vs CD")[[pq]], fmtp(w$mannwhitney_p), fmtp(w$permutation_p), fmtp(w$fisher_share_increase_p),
                    fmtp(o$mannwhitney_p), fmtp(o$permutation_p), fmtp(o$fisher_share_increase_p)))
}
L <- c(L, sprintf("Kruskal--Wallis & %s & & & %s & & \\\\", fmtp(between$kruskal_p[between$outcome == "work_time"][1]),
                  fmtp(between$kruskal_p[between$outcome == "output"][1])), "\\bottomrule", "\\end{tabular}")
writeLines(L, file.path(tab_dir, "table4_subject_level.tex"))

# Table 5 (robustness regressions)
L <- c("\\begin{tabular}{lcccccc}", "\\toprule",
       " & \\multicolumn{3}{c}{Block 2 only, baseline control} & \\multicolumn{3}{c}{Difference-in-differences} \\\\",
       "\\cmidrule(lr){2-4}\\cmidrule(lr){5-7}",
       " & Time & Sliders & Sliders/s & Time & Sliders & Sliders/s \\\\", " & (1) & (2) & (3) & (4) & (5) & (6) \\\\", "\\midrule")
rowmap <- list(list("MI vs CD", "groupMI", "post_MI"), list("UP vs CD", "groupUP", "post_UP"),
               list("MI and UP pooled vs CD$^{\\dagger}$", "pool", "pool"),
               list("Bonus block (CD)", NA, "post"), list("Baseline-block mean", "base", NA))
g5 <- function(spec, y, t, col) { if (is.na(t)) return(NA); if (t == "base") t <- paste0(y, "_1"); if (t == "pool") t <- "Money-pooled"; v <- reg5[reg5$spec == spec & reg5$outcome == y & reg5$term == t, col]; if (length(v)) v else NA }
for (r in rowmap) {
  bs <- c(sapply(names(outcomes), function(y) g5("block2", y, r[[2]], "b")), sapply(names(outcomes), function(y) g5("did", y, r[[3]], "b")))
  ps <- c(sapply(names(outcomes), function(y) g5("block2", y, r[[2]], "p")), sapply(names(outcomes), function(y) g5("did", y, r[[3]], "p")))
  ss <- c(sapply(names(outcomes), function(y) g5("block2", y, r[[2]], "se")), sapply(names(outcomes), function(y) g5("did", y, r[[3]], "se")))
  dd <- rep(c(2, 2, 4), 2)
  L <- c(L, paste0(r[[1]], " & ", paste(ifelse(is.na(bs), "", mapply(cell, bs, ps, dd)), collapse = " & "), " \\\\"),
         paste0(" & ", paste(ifelse(is.na(ss), "", mapply(secell, ss, dd)), collapse = " & "), " \\\\"))
}
L <- c(L, "\\midrule", paste0("$p$-value MI $=$ UP & ", paste(c(sapply(names(outcomes), function(y) fmtp(g5("block2", y, "MI-UP", "p"))),
                                                             sapply(names(outcomes), function(y) fmtp(g5("did", y, "MI-UP", "p")))), collapse = " & "), " \\\\"),
       "Period controls & Linear & Linear & Linear & FE & FE & FE \\\\", "Subject fixed effects & No & No & No & Yes & Yes & Yes \\\\",
       paste0("Observations & ", paste(c(rep(nobs(reg_b2[[1]]), 3), rep(nobs(reg_did[[1]]), 3)), collapse = " & "), " \\\\"),
       "\\bottomrule", "\\end{tabular}")
writeLines(L, file.path(tab_dir, "table5_robustness.tex"))

# Appendix Table A1
termsA <- list(c("treatmentMI", "MI"), c("treatmentUP", "UP"), c("treatmentCD", "CD"), c("wperiod", "Period within block"),
               c("treatmentMI:wperiod", "MI $\\times$ period"), c("treatmentUP:wperiod", "UP $\\times$ period"),
               c("treatmentCD:wperiod", "CD $\\times$ period"), c("(Intercept)", "Constant"))
L <- c("\\begin{tabular}{lcc}", "\\toprule", " & Working time (s) & Sliders per working second \\\\", "\\midrule")
for (r in termsA) {
  L <- c(L, sprintf("%s & %s & %s \\\\", r[2], cell(get(appA, "work_time", r[1], "b"), get(appA, "work_time", r[1], "p"), 3),
                    cell(get(appA, "output_wt", r[1], "b"), get(appA, "output_wt", r[1], "p"), 3)),
         sprintf(" & %s & %s \\\\", secell(get(appA, "work_time", r[1], "se"), 3), secell(get(appA, "output_wt", r[1], "se"), 3)))
}
L <- c(L, "\\midrule", sprintf("Observations & %d & %d \\\\", nobs(app$work_time), nobs(app$output_wt)), "\\bottomrule", "\\end{tabular}")
writeLines(L, file.path(tab_dir, "tableA1_draft_interaction_spec.tex"))



# ---- Table 1 in LaTeX ----------------------------------------------------------
bl <- function(g, v) bal[[v]][bal$group == g]
chn <- c("1" = "ALAM", "2" = "Educating for Excellence", "3" = "Animals", "4" = "Ofanim")
ch <- table(factor(subj$group, levels = groups), factor(subj$charity_name, levels = names(chn)))
row <- function(label, v, d, p) sprintf("%s & %s & %s \\\\", label,
  paste(sapply(groups, function(g) formatC(bl(g, v), format = "f", digits = d)), collapse = " & "),
  if (is.na(p)) "" else formatC(p, format = "f", digits = 3))
L <- c("\\begin{tabular}{lcccc}", "\\toprule", " & MI & UP & CD & $p$-value \\\\", "\\midrule",
       sprintf("Subjects & %s & \\\\", paste(sapply(groups, function(g) bl(g, "n")), collapse = " & ")),
       row("Female (share)", "female", 2, bal_p[["female"]]),
       row("Age (years)", "age", 1, bal_p[["age"]]),
       row("Baseline working time (s per period)", "work_time_1", 1, bal_p[["work_time_1"]]),
       row("Baseline sliders per period", "output_1", 2, bal_p[["output_1"]]),
       row("Baseline sliders per working second", "output_wt_1", 3, bal_p[["output_wt_1"]]),
       sprintf("Charity chosen (number of subjects): & & & & %s \\\\", formatC(bal_p[["charity"]], format = "f", digits = 3)),
       sapply(names(chn), function(k) sprintf("\\quad %s & %s & \\\\", chn[[k]], paste(ch[, k], collapse = " & "))),
       "\\bottomrule", "\\end{tabular}")
writeLines(L, file.path(tab_dir, "table1_balance.tex"))

# ---- Numbers quoted in the text ------------------------------------------------
wt <- function(v, g) within[within$outcome == v & within$group == g, ]
bt <- function(v, pq) between[between$outcome == v & between$comparison == pq, ]
pct <- function(key, x) num(key, 100 * x, 0)

# Sample, procedures (Section 3)
num("n_subjects", nrow(subj), 0); num("n_per_group", nrow(subj) / 3, 0)
ss <- table(subj$sessionid)
num("n_sessions", length(ss), 0); num("session_min", min(ss), 0); num("session_max", max(ss), 0)
num("earn_min", min(subj$earnings_ils), 0); num("earn_max", max(subj$earnings_ils), 0); num("earn_mean", mean(subj$earnings_ils), 0)
num("donations_ils", sum(subj$donation_ils), 0)
pct("pct_female", mean(subj$female)); num("age_mean", mean(subj$age), 1); num("age_sd", sd(subj$age), 1)
pct("pct_periods_leisure", mean(panel$rest_time > 0))
num("out_base_mean", mean(panel$output[panel$block == 1]), 1)

# Overview (Section 5.1)
pm <- panel %>% group_by(group, period20) %>% summarise(w = mean(work_time), .groups = "drop")
base_by_p <- panel %>% filter(block == 1) %>% group_by(wperiod) %>% summarise(w = mean(work_time))
num("wt_base_p1", base_by_p$w[1], 0); num("wt_base_p8", base_by_p$w[8], 0)
late <- pm %>% filter(period20 >= 13) %>% group_by(period20) %>% summarise(low = group[which.min(w)], .groups = "drop")
num("cd_lowest_periods", sum(late$low == "CD"), 0); num("n_late_periods", nrow(late), 0)
for (g in groups) {
  num(paste0("wt_b2_", g), mean(panel$work_time[panel$block == 2 & panel$group == g]), 1)
  num(paste0("out_b2_", g), mean(panel$output[panel$block == 2 & panel$group == g]), 1)
}
num("wt_b1", mean(panel$work_time[panel$block == 1]), 1); num("out_b1", mean(panel$output[panel$block == 1]), 1)

# Pre-registered regressions (Section 5.2)
for (g in groups) {
  num(paste0("prereg_wt_", g), get(prereg_tab, "work_time", paste0("treatment", g), "b"), 1)
  pval(paste0("prereg_wt_", g), get(prereg_tab, "work_time", paste0("treatment", g), "p"))
}
pair_p <- prereg_tab$p[prereg_tab$term %in% c("MI-CD", "UP-CD", "MI-UP")]
num("prereg_pair_pmin", min(pair_p), 2)
pval("prereg_MIUP_min", min(prereg_tab$p[prereg_tab$term == "MI-UP"]))
num("prereg_MIUP_pmin", min(prereg_tab$p[prereg_tab$term == "MI-UP"]), 2)
pct("pct_full_time_b2", mean(panel$work_time[panel$block == 2] >= 90))
num("mde_seconds", mde, 0); num("mde_d", mde / sd_change, 2)

# Subject-level changes (Section 5.3)
for (g in groups) {
  pct(paste0("pct_up_wt_", g), wt("work_time", g)$share_increase)
  pct(paste0("pct_up_out_", g), wt("output", g)$share_increase)
  num(paste0("med_out_", g), wt("output", g)$median_change, 1)
  pval(paste0("wilcox_wt_", g), wt("work_time", g)$wilcoxon_p)
}
num("mean_wt_CD", wt("work_time", "CD")$mean_change, 1); num("med_wt_CD", wt("work_time", "CD")$median_change, 0)
pval("wilcox_wt_MIUP_max", max(wt("work_time", "MI")$wilcoxon_p, wt("work_time", "UP")$wilcoxon_p))
for (v in c("work_time", "output", "output_wt")) for (pq in c("MI-CD", "UP-CD", "MI-UP")) {
  k <- paste0(c(work_time = "wt", output = "out", output_wt = "owt")[[v]], "_", sub("-", "", pq))
  b <- bt(v, pq)
  pval(paste0("mw_", k), b$mannwhitney_p); pval(paste0("holm_", k), b$mannwhitney_holm)
  pval(paste0("perm_", k), b$permutation_p); pval(paste0("fisher_", k), b$fisher_share_increase_p)
  num(paste0("holm_", k), b$mannwhitney_holm, 3)
}
pval("kw_out", bt("output", "MI-CD")$kruskal_p)

# Robustness (Section 5.5)
pval("b2_out_UPCD", g5("block2", "output", "groupUP", "p"))
pval("did_out_UPCD", g5("did", "output", "post_UP", "p"))
num("robust_MIUP_pmin", min(reg5$p[reg5$term == "MI-UP"]), 2)

# Additional analyses (Section 5.4, Appendix Table A2)
for (g in groups) num(paste0("n_norest_", g), norest[g, "FALSE"], 0)
pval("norest", p_norest)
for (g in groups) num(paste0("n_rest_", g), norest[g, "TRUE"], 0)
rt <- function(v, g, col) rested_tab[rested_tab$variable == v & rested_tab$group == g, col]
for (g in groups) {
  pct(paste0("rest_pct_up_wt_", g), rt("d_work_time", g, "share_up"))
  num(paste0("rest_med_out_", g), rt("d_output", g, "median"), 1)
}
pval("rest_fi_wt_MICD", rt("d_work_time", "CD", "fi_MICD")); pval("rest_fi_wt_MoneyCD", rt("d_work_time", "CD", "fi_MoneyCD"))
pval("rest_mw_out_MICD", rt("d_output", "CD", "mw_MICD")); pval("rest_mw_out_UPCD", rt("d_output", "CD", "mw_UPCD"))
pval("rest_mw_out_MoneyCD", rt("d_output", "CD", "mw_MoneyCD")); pval("rest_mw_wt_MoneyCD", rt("d_work_time", "CD", "mw_MoneyCD"))
for (g in groups) num(paste0("norest_out_", g), mean(R0$d_output[R0$group == g]), 1)
# pooled money vs CD
for (v in c("work_time", "output", "output_wt")) {
  k <- c(work_time = "wt", output = "out", output_wt = "owt")[[v]]
  b <- bt(v, "Money-CD")
  pval(paste0("mw_", k, "_MoneyCD"), b$mannwhitney_p); pval(paste0("perm_", k, "_MoneyCD"), b$permutation_p)
  pval(paste0("fisher_", k, "_MoneyCD"), b$fisher_share_increase_p)
  pval(paste0("prereg_", k, "_MoneyCD"), get(prereg_tab, v, "Money-CD", "p"))
  num(paste0("prereg_", k, "_MoneyCD_b"), get(prereg_tab, v, "Money-CD", "b"), if (v == "output_wt") 3 else 1)
  pval(paste0("b2_", k, "_pool"), g5("block2", v, "pool", "p")); pval(paste0("did_", k, "_pool"), g5("did", v, "pool", "p"))
  num(paste0("did_", k, "_pool_b"), g5("did", v, "pool", "b"), if (v == "output_wt") 3 else 2)
}
pct("pct_up_wt_Money", mean(subj$d_work_time[subj$group != "CD"] > 0))
num("prereg_pool_pmin", min(prereg_tab$p[prereg_tab$term == "Money-CD"]), 2)
# intensity among worked periods
num("n_zero_work", sum(panel$work_time <= 0), 0); pct("pct_zero_work", mean(panel$work_time <= 0))
num("n_int_subj", nrow(int_s), 0)
pval("int_mw_MICD", wilcox.test(int_x$MI, int_x$CD, exact = FALSE)$p.value)
pval("int_mw_UPCD", wilcox.test(int_x$UP, int_x$CD, exact = FALSE)$p.value)
pval("int_mw_MoneyCD", wilcox.test(c(int_x$MI, int_x$UP), int_x$CD, exact = FALSE)$p.value)
pval("int_did_MI", coeftable(int_did)["post_MI", 4]); pval("int_did_UP", coeftable(int_did)["post_UP", 4])
pval("int_did_pool", coeftable(int_did_pool)["post_money", 4])
pval("int_did_CD", coeftable(int_did)["post", 4])
# relative effectiveness of a donated point
num("ratio_out", ratio_fun(subj), 2); num("ratio_out_lo", ratio_ci[1], 2); num("ratio_out_hi", ratio_ci[2], 2)
num("ratio_wt", ratio_wt_fun(subj), 2)
num("money_d_out", mean(subj$d_output[subj$group != "CD"]), 2); num("cd_d_out", mean(subj$d_output[subj$group == "CD"]), 2)

# ---- Appendix Table A2 in LaTeX --------------------------------------------------
L <- c("\\begin{tabular}{lcccccc}", "\\toprule",
       " & \\multicolumn{3}{c}{Working time (s)} & \\multicolumn{3}{c}{Sliders completed} \\\\",
       "\\cmidrule(lr){2-4}\\cmidrule(lr){5-7}",
       " & Mean & Median & Share up & Mean & Median & Share up \\\\", "\\midrule")
for (g in groups) L <- c(L, sprintf("%s ($n=%d$) & %.2f & %.1f & %.2f & %.2f & %.1f & %.2f \\\\", lab[g], rt("d_work_time", g, "n"),
  rt("d_work_time", g, "mean"), rt("d_work_time", g, "median"), rt("d_work_time", g, "share_up"),
  rt("d_output", g, "mean"), rt("d_output", g, "median"), rt("d_output", g, "share_up")))
L <- c(L, "\\midrule", "\\multicolumn{7}{l}{\\textit{Between-group tests ($p$-values)}} \\\\",
       " & Rank & & Share up & Rank & & Share up \\\\")
for (pq in c("MICD", "UPCD", "MoneyCD")) L <- c(L, sprintf("%s & %s & & %s & %s & & %s \\\\",
  c(MICD = "MI vs CD", UPCD = "UP vs CD", MoneyCD = "MI and UP vs CD")[[pq]],
  fmtp(rt("d_work_time", "CD", paste0("mw_", pq))), fmtp(rt("d_work_time", "CD", paste0("fi_", pq))),
  fmtp(rt("d_output", "CD", paste0("mw_", pq))), fmtp(rt("d_output", "CD", paste0("fi_", pq)))))
L <- c(L, "\\bottomrule", "\\end{tabular}")
writeLines(L, file.path(tab_dir, "tableA2_rested_subjects.tex"))

write_numbers("02_analysis.R")
cat("02_analysis.R done\n")
