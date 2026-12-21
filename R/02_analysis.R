# ---------------------------------------------------------------------------
# 02_analysis.R  --  every test and regression of the paper.
#   Input : output/panel.csv, output/subjects.csv
#   Output: output/tables/*.csv and *.tex (Tables 1 to 4 and A1 to A3), and the numbers quoted
#           in the text (registered with num() and pval(), written to output/numbers.csv
#           and output/numbers.tex)
#   Status of the analyses:
#     pre-registered  : Table 2, columns (1) and (2) (OLS on treatment indicators and period)
#     not pre-registered: everything else (total output, subject-level changes, randomization
#                       tests, baseline-adjusted and fixed-effects regressions, the ratio and the
#                       decomposition of output changes, subgroup and sensitivity analyses)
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
# Subjects who never used leisure in the baseline block cannot increase their working time
rest1 <- panel %>% filter(block == 1) %>% group_by(sid) %>% summarise(rested1 = any(work_time < 90), .groups = "drop")
subj <- left_join(subj, rest1, by = "sid")
key <- c(work_time = "wt", output = "out", output_wt = "owt")
ci95 <- function(b, se, df) b + c(-1, 1) * qt(0.975, df) * se

# ---- Table 1: sample and balance ----------------------------------------------
bal <- subj %>% group_by(group) %>%
  summarise(n = n(), age_sd = sd(age, na.rm = TRUE), female = mean(female),
            age = mean(age, na.rm = TRUE),
            work_time_1 = mean(work_time_1), output_1 = mean(output_1),
            output_wt_1 = mean(output_wt_1), never_rested = sum(!rested1), .groups = "drop")
norest <- table(factor(subj$group, levels = groups), subj$rested1)
p_norest <- fisher.test(norest)$p.value
bal_p <- c(
  female      = chisq.test(table(subj$group, subj$female))$p.value,
  age         = kruskal.test(age ~ group, subj)$p.value,
  # Fisher's exact test: several cells of the 3 x 4 table have expected counts below 5
  charity     = fisher.test(table(subj$group, subj$charity_name), workspace = 2e7)$p.value,
  work_time_1 = kruskal.test(work_time_1 ~ group, subj)$p.value,
  output_1    = kruskal.test(output_1 ~ group, subj)$p.value,
  output_wt_1 = kruskal.test(output_wt_1 ~ group, subj)$p.value,
  never_rested = p_norest)
write.csv(bal, file.path(tab_dir, "table1_balance.csv"), row.names = FALSE)
write.csv(data.frame(test = names(bal_p), p = bal_p), file.path(tab_dir, "table1_balance_tests.csv"), row.names = FALSE)
# ---- Descriptives by treatment cell (quoted in the text) ----------------------
desc <- panel %>% group_by(treatment) %>%
  summarise(share_full_time = mean(work_time >= 90), share_no_work = mean(work_time <= 0),
            work_time = mean(work_time), output = mean(output), output_wt = mean(output_wt),
            obs = n(), .groups = "drop")
write.csv(desc, file.path(tab_dir, "descriptives_by_cell.csv"), row.names = FALSE)

# Linear combination of coefficients, w = named vector of weights
lincomw <- function(m, w) {
  cf <- coef(m); V <- vcov(m); df <- fixest::degrees_freedom(m, "t")
  d <- sum(w * cf[names(w)]); se <- sqrt(drop(t(w) %*% V[names(w), names(w)] %*% w))
  ci <- ci95(d, se, df)
  c(diff = d, se = se, p = 2 * pt(-abs(d / se), df), lo = ci[1], hi = ci[2])
}
# CD against the average of the two monetary treatments (the hypotheses compare CD with
# "the MI and UP treatments"; the equal-weight average is our reading of that comparison)
lincom_pool <- function(m, mi, up, cd) lincomw(m, setNames(c(.5, .5, -1), c(mi, up, cd)))
# Joint Wald test that MI = CD and UP = CD
wald_joint <- function(m, mi, up, cd) {
  cf <- coef(m); V <- vcov(m); nm <- c(mi, up, cd)
  Rm <- rbind(c(1, 0, -1), c(0, 1, -1)); d <- Rm %*% cf[nm]
  Fst <- drop(t(d) %*% solve(Rm %*% V[nm, nm] %*% t(Rm)) %*% d) / 2
  pf(Fst, 2, fixest::degrees_freedom(m, "t"), lower.tail = FALSE)
}

# ---- Table 2: OLS on treatment indicators and period (all 20 periods) ----------
# Columns (1) and (2) are the pre-registered regressions. Column (3), total output, uses the
# same specification but was not part of the pre-registered analysis.
outcomes <- c(work_time = "Working time (s)", output = "Sliders completed", output_wt = "Sliders per working second")
prereg <- lapply(names(outcomes), function(y) est(as.formula(paste(y, "~ treatment + wperiod")), panel))
names(prereg) <- names(outcomes)
prereg_tab <- do.call(rbind, lapply(names(prereg), function(y) {
  m <- prereg[[y]]; ct <- coeftable(m)
  rows <- data.frame(outcome = y, term = rownames(ct), b = ct[, 1], se = ct[, 2], p = ct[, 4], lo = NA, hi = NA)
  ctr <- do.call(rbind, lapply(pairs, function(pq) {
    r <- lincomw(m, setNames(c(1, -1), paste0("treatment", pq)))
    data.frame(outcome = y, term = paste(pq, collapse = "-"), b = r["diff"], se = r["se"], p = r["p"], lo = r["lo"], hi = r["hi"])
  }))
  r <- lincom_pool(m, "treatmentMI", "treatmentUP", "treatmentCD")
  ctr <- rbind(ctr, data.frame(outcome = y, term = "Money-CD", b = r["diff"], se = r["se"], p = r["p"], lo = r["lo"], hi = r["hi"]),
               data.frame(outcome = y, term = "Joint MI=CD, UP=CD", b = NA, se = NA,
                          p = wald_joint(m, "treatmentMI", "treatmentUP", "treatmentCD"), lo = NA, hi = NA))
  rbind(rows, ctr, data.frame(outcome = y, term = "N", b = nobs(m), se = NA, p = NA, lo = NA, hi = NA))
}))
rownames(prereg_tab) <- NULL
write.csv(prereg_tab, file.path(tab_dir, "table2_preregistered.csv"), row.names = FALSE)

# ---- Table 3: subject-level changes (block 2 minus block 1) -------------------
# Randomization tests. Treatments were assigned within sessions in equal numbers, so the
# reference distribution re-assigns the treatment labels within each session. In a pairwise
# comparison the subjects of the third treatment keep their labels. Two-sided p-values.
rand_p <- function(v, g, sess, A, B, R = 20000) {
  keep <- g %in% c(A, B); v <- v[keep]; isA <- g[keep] %in% A
  idx <- split(seq_along(v), sess[keep])
  stat <- function(a) mean(v[a]) - mean(v[!a])
  obs <- stat(isA)
  sims <- vapply(seq_len(R), function(r) { z <- isA; for (i in idx) z[i] <- isA[i][sample.int(length(i))]; stat(z) }, 0)
  (sum(abs(sims) >= abs(obs) - 1e-12) + 1) / (R + 1)
}
# the same with ranks in place of values (a randomization version of the rank-sum test)
rand_rank_p <- function(v, g, sess, A, B, R = 20000) {
  keep <- g %in% c(A, B); v2 <- v; v2[keep] <- rank(v[keep]); rand_p(v2, g, sess, A, B, R)
}
# Probability that a subject drawn from group a has a larger change than one drawn from b (ties count half)
prob_sup <- function(a, b) mean(outer(a, b, ">")) + 0.5 * mean(outer(a, b, "=="))
sign_p <- function(x) binom.test(sum(x > 0), sum(x != 0))$p.value
set.seed(20230319)
chg <- c(work_time = "d_work_time", output = "d_output", output_wt = "d_output_wt")
grp_sets <- c(as.list(setNames(groups, groups)), list(Money = c("MI", "UP")))
within <- do.call(rbind, lapply(names(chg), function(v) do.call(rbind, lapply(names(grp_sets), function(g) {
  sel <- subj$group %in% grp_sets[[g]]; x <- subj[sel, chg[[v]]]
  tt <- t.test(x)
  data.frame(outcome = v, group = g, n = length(x),
             block1 = mean(subj[sel, paste0(v, "_1")]), block2 = mean(subj[sel, paste0(v, "_2")]),
             mean_change = mean(x), ci95_low = tt$conf.int[1], ci95_high = tt$conf.int[2],
             median_change = median(x), q25 = unname(quantile(x, .25)), q75 = unname(quantile(x, .75)),
             sd_change = sd(x), share_increase = mean(x > 0),
             signed_rank_p = wilcox.test(x, exact = FALSE, correct = FALSE)$p.value,
             sign_test_p = sign_p(x))
}))))
comps <- c(lapply(pairs, function(pq) list(A = pq[1], B = pq[2], name = paste(pq, collapse = "-"))),
           list(list(A = c("MI", "UP"), B = "CD", name = "Money-CD")))
between <- do.call(rbind, lapply(names(chg), function(v) {
  out <- do.call(rbind, lapply(comps, function(cc) {
    a <- subj[subj$group %in% cc$A, chg[[v]]]; b <- subj[subj$group %in% cc$B, chg[[v]]]
    tt <- t.test(a, b, var.equal = TRUE)
    inc <- rbind(c(sum(a > 0), sum(a <= 0)), c(sum(b > 0), sum(b <= 0)))
    data.frame(outcome = v, comparison = cc$name,
               diff_mean = mean(a) - mean(b), ci95_low = tt$conf.int[1], ci95_high = tt$conf.int[2],
               t_p = tt$p.value,
               randomization_mean_p = rand_p(subj[[chg[[v]]]], subj$group, subj$sessionid, cc$A, cc$B),
               mannwhitney_p = wilcox.test(a, b, exact = FALSE, correct = TRUE)$p.value,
               randomization_rank_p = rand_rank_p(subj[[chg[[v]]]], subj$group, subj$sessionid, cc$A, cc$B),
               prob_superiority = prob_sup(a, b),
               fisher_share_increase_p = fisher.test(inc)$p.value)
  }))
  out$mannwhitney_holm <- c(p.adjust(out$mannwhitney_p[1:3], "holm"), NA)
  out$kruskal_p <- kruskal.test(subj[[chg[[v]]]] ~ subj$group)$p.value
  out
}))
write.csv(within,  file.path(tab_dir, "table3a_within_group_changes.csv"), row.names = FALSE)
write.csv(between, file.path(tab_dir, "table3b_between_group_tests.csv"), row.names = FALSE)

# Minimum detectable difference in the change in working time (n = 39 per group, 5%, 80% power);
# a retrospective sensitivity calculation that uses the observed standard deviation
sd_change <- sd(subj$d_work_time)
mde <- power.t.test(n = 39, sd = sd_change, sig.level = 0.05, power = 0.8)$delta

# ---- Table 4: regressions that use the baseline block --------------------------
# (a) bonus block only, controlling for the subject's baseline-block mean;
# (b) difference-in-differences on both blocks with subject fixed effects.
# Specifications "block2" and "did" have no session controls (they reproduce the original
# Stata estimates and, for "did", the raw differences in mean changes). Specifications
# "block2_s" and "did_s" add session fixed effects and session-by-block fixed effects,
# because treatments were randomized within sessions. Table 4 reports the latter.
b2 <- panel %>% filter(block == 2)
panel$post_MI <- panel$post * (panel$group == "MI")
panel$post_UP <- panel$post * (panel$group == "UP")
b2$money <- as.integer(b2$group %in% c("MI", "UP"))
panel$post_money <- panel$post * (panel$group %in% c("MI", "UP"))
ys <- c(work_time = "work_time", output = "output", output_wt = "output_wt")
FM <- function(...) as.formula(paste0(...))
regs <- list(
  block2   = lapply(ys, function(y) est(FM(y, " ~ group + wperiod + ", y, "_1"), b2)),
  did      = lapply(ys, function(y) est(FM(y, " ~ post + post_MI + post_UP | sid + wperiod"), panel)),
  block2_s = lapply(ys, function(y) est(FM(y, " ~ group + wperiod + ", y, "_1 | sessionid"), b2)),
  did_s    = lapply(ys, function(y) est(FM(y, " ~ post_MI + post_UP | sid + wperiod + sessionid^post"), panel)))
regs_pool <- list(
  block2   = lapply(ys, function(y) est(FM(y, " ~ money + wperiod + ", y, "_1"), b2)),
  did      = lapply(ys, function(y) est(FM(y, " ~ post + post_money | sid + wperiod"), panel)),
  block2_s = lapply(ys, function(y) est(FM(y, " ~ money + wperiod + ", y, "_1 | sessionid"), b2)),
  did_s    = lapply(ys, function(y) est(FM(y, " ~ post_money | sid + wperiod + sessionid^post"), panel)))
is_b2 <- function(sp) startsWith(sp, "block2")
reg5 <- do.call(rbind, lapply(names(regs), function(sp) do.call(rbind, lapply(names(ys), function(y) {
  m <- regs[[sp]][[y]]; ct <- coeftable(m); df <- fixest::degrees_freedom(m, "t")
  a <- if (is_b2(sp)) c("groupMI", "groupUP") else c("post_MI", "post_UP")
  mu <- lincomw(m, setNames(c(1, -1), a))                       # MI minus UP
  mp <- regs_pool[[sp]][[y]]; tp <- if (is_b2(sp)) "money" else "post_money"; cp <- coeftable(mp)
  cip <- ci95(cp[tp, 1], cp[tp, 2], fixest::degrees_freedom(mp, "t"))
  rbind(data.frame(spec = sp, outcome = y, term = rownames(ct), b = ct[, 1], se = ct[, 2], p = ct[, 4],
                   lo = ct[, 1] - qt(.975, df) * ct[, 2], hi = ct[, 1] + qt(.975, df) * ct[, 2]),
        data.frame(spec = sp, outcome = y, term = "MI-UP", b = mu["diff"], se = mu["se"], p = mu["p"], lo = mu["lo"], hi = mu["hi"]),
        data.frame(spec = sp, outcome = y, term = "Money-pooled", b = cp[tp, 1], se = cp[tp, 2], p = cp[tp, 4], lo = cip[1], hi = cip[2]),
        data.frame(spec = sp, outcome = y, term = "N", b = nobs(m), se = NA, p = NA, lo = NA, hi = NA))
}))))
rownames(reg5) <- NULL
write.csv(reg5, file.path(tab_dir, "table4_robustness_regressions.csv"), row.names = FALSE)
g5 <- function(spec, y, t, col) { if (is.na(t)) return(NA); if (t == "base") t <- paste0(y, "_1"); if (t == "pool") t <- "Money-pooled"
  v <- reg5[reg5$spec == spec & reg5$outcome == y & reg5$term == t, col]; if (length(v)) v else NA }

# ---- Additional analyses --------------------------------------------------------
# (a) Room to increase working time (Appendix Table A2): subjects who used leisure in the baseline block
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
# Subjects who never rested in the baseline block: output changes, and whether the gap between the
# monetary treatments and CD differs between the two kinds of subjects (interaction, robust s.e.)
norest_mw_out <- wilcox.test(R0$d_output[R0$group != "CD"], R0$d_output[R0$group == "CD"], exact = FALSE)$p.value
subj$money <- as.integer(subj$group != "CD"); subj$norest <- as.integer(!subj$rested1)
ceil_int <- feols(d_output ~ money * norest, subj, vcov = "hetero")

# (b) Intensity among periods actually worked. Output per working second is undefined in periods
#     without work; the main definition sets it to zero. Here it is computed over worked periods
#     only. The set of worked periods is itself affected by the treatments, so this comparison is
#     descriptive.
worked <- panel %>% filter(work_time > 0)
int_s <- worked %>% group_by(sid, group, block) %>% summarise(r = mean(output / work_time), .groups = "drop") %>%
  tidyr::pivot_wider(names_from = block, values_from = r, names_prefix = "b") %>% filter(!is.na(b1), !is.na(b2)) %>%
  mutate(d = round(b2 - b1, 8))
int_x <- split(int_s$d, int_s$group)
worked$output_wt_w <- worked$output / worked$work_time
int_did <- est(output_wt_w ~ post + post_MI + post_UP | sid + wperiod, worked)
int_did_pool <- est(output_wt_w ~ post + post_money | sid + wperiod, worked)

# (c) Accounting decomposition of the mean change in output into a working-time part and a
#     production-rate part. Mean output Y = T * Q, with T mean working time per period and
#     Q = total output / total working time. Then  dY = Qbar * dT + Tbar * dQ  exactly, where
#     Qbar and Tbar are the averages of the two blocks. Descriptive; not a causal mediation.
decomp <- function(d) {
  a <- d %>% group_by(block) %>% summarise(T = mean(work_time), Y = mean(output), .groups = "drop") %>% mutate(Q = Y / T)
  dT <- a$T[2] - a$T[1]; dQ <- a$Q[2] - a$Q[1]
  c(time = mean(a$Q) * dT, rate = mean(a$T) * dQ, total = a$Y[2] - a$Y[1])
}
dec <- rbind(Money = decomp(panel[panel$group != "CD", ]), CD = decomp(panel[panel$group == "CD", ]))
dec <- rbind(dec, Gap = dec["Money", ] - dec["CD", ])
write.csv(data.frame(group = rownames(dec), dec), file.path(tab_dir, "decomposition_output_change.csv"), row.names = FALSE)

# (d) Ratio of the mean change in output under CD to the mean change under the two monetary
#     contracts, with percentile bootstrap intervals (subjects resampled within groups). A
#     descriptive statistic: the changes also contain whatever else differs between the blocks.
#     ratio_delta(d) shows the ratio net of an assumed common block effect d.
ratio_fun <- function(d) mean(d$d_output[d$group == "CD"]) / mean(d$d_output[d$group != "CD"])
set.seed(20230319)
idx <- split(seq_len(nrow(subj)), subj$group)
ratio_bs <- replicate(10000, ratio_fun(subj[unlist(lapply(idx, function(z) z[sample.int(length(z), replace = TRUE)])), ]))
ratio_ci90 <- quantile(ratio_bs, c(.05, .95)); ratio_ci95 <- quantile(ratio_bs, c(.025, .975))
ratio_wt_fun <- function(d) mean(d$d_work_time[d$group == "CD"]) / mean(d$d_work_time[d$group != "CD"])
ratio_delta <- function(d) (mean(subj$d_output[subj$group == "CD"]) - d) / (mean(subj$d_output[subj$group != "CD"]) - d)

# (e) Sensitivity: without the second pilot session (six subjects), which the pre-registration includes
np <- subj[subj$sessionid != "230314_0931", ]
np_mw <- function(v) wilcox.test(np[[v]][np$group != "CD"], np[[v]][np$group == "CD"], exact = FALSE)$p.value
set.seed(20230319)
np_rand_rank_out <- rand_rank_p(np$d_output, np$group, np$sessionid, c("MI", "UP"), "CD")
np_rand_mean_out <- rand_p(np$d_output, np$group, np$sessionid, c("MI", "UP"), "CD")

# (f) Baseline production rate relative to the pay of leisure. A full period of leisure pays 135
#     points, as much as 13.5 sliders at 10 points and 9 sliders at 15 points.
rate1 <- panel %>% filter(block == 1) %>% group_by(sid, group) %>%
  summarise(rate90 = 90 * sum(output) / sum(work_time), .groups = "drop")     # NaN if never worked
rate_all <- 90 * sum(panel$output[panel$block == 1]) / sum(panel$work_time[panel$block == 1])

# ---- Appendix Table A1: treatment x period interactions -------------------------
app <- lapply(names(outcomes), function(y) est(as.formula(paste(y, "~ treatment * wperiod")), panel))
names(app) <- names(outcomes)
appA <- do.call(rbind, lapply(names(app), function(y) {
  ct <- coeftable(app[[y]])
  sl <- do.call(rbind, lapply(groups, function(g) {
    r <- lincomw(app[[y]], setNames(c(1, 1), c("wperiod", paste0("treatment", g, ":wperiod"))))
    data.frame(outcome = y, term = paste0("slope_", g), b = r["diff"], se = r["se"], p = r["p"])
  }))
  rbind(data.frame(outcome = y, term = rownames(ct), b = ct[, 1], se = ct[, 2], p = ct[, 4]), sl)
}))
rownames(appA) <- NULL
write.csv(appA, file.path(tab_dir, "tableA1_period_interactions.csv"), row.names = FALSE)

# ---- LaTeX tables ------------------------------------------------------------
stars <- function(p) ifelse(is.na(p), "", ifelse(p < .01, "^{***}", ifelse(p < .05, "^{**}", ifelse(p < .1, "^{*}", ""))))
fnum  <- function(x, d) sub("^-", "$-$", formatC(x, format = "f", digits = d))
cell  <- function(b, p, d = 3) sprintf("$%s%s$", formatC(b, format = "f", digits = d), stars(p))
secell <- function(se, d = 3) sprintf("(%s)", formatC(se, format = "f", digits = d))
cicell <- function(lo, hi, d) sprintf("[%s, %s]", fnum(lo, d), fnum(hi, d))
fmtp <- function(p) ifelse(p < .001, "<0.001", formatC(p, format = "f", digits = 3))
get <- function(df, y, t, col) df[df$outcome == y & df$term == t, col]

# Table 2
dig <- c(work_time = 2, output = 2, output_wt = 4)
t2y <- c("work_time", "output_wt", "output")
rowsT2 <- list(c("treatmentMI", "Money: piece rate (MI)"), c("treatmentUP", "Money: separate account (UP)"),
               c("treatmentCD", "Charity donation (CD)"), c("wperiod", "Period within block"),
               c("(Intercept)", "Constant"))
L <- c("\\begin{tabular}{lccc}", "\\toprule",
       " & \\multicolumn{2}{c}{Pre-registered} & Not pre-registered \\\\", "\\cmidrule(lr){2-3}\\cmidrule(lr){4-4}",
       " & Working time & Sliders per & Sliders \\\\",
       " & (s) & working second & completed \\\\",
       " & (1) & (2) & (3) \\\\", "\\midrule")
for (r in rowsT2) {
  L <- c(L, paste0(r[2], " & ", paste(sapply(t2y, function(y) cell(get(prereg_tab, y, r[1], "b"), get(prereg_tab, y, r[1], "p"), dig[[y]])), collapse = " & "), " \\\\"),
         paste0(" & ", paste(sapply(t2y, function(y) secell(get(prereg_tab, y, r[1], "se"), dig[[y]])), collapse = " & "), " \\\\"))
}
L <- c(L, "\\midrule", "\\multicolumn{4}{l}{\\textit{Monetary contracts minus CD (average of MI and UP, minus CD)}} \\\\",
       paste0("Estimate & ", paste(sapply(t2y, function(y) fnum(get(prereg_tab, y, "Money-CD", "b"), dig[[y]])), collapse = " & "), " \\\\"),
       paste0(" & ", paste(sapply(t2y, function(y) secell(get(prereg_tab, y, "Money-CD", "se"), dig[[y]])), collapse = " & "), " \\\\"),
       paste0("95\\% confidence interval & ", paste(sapply(t2y, function(y) cicell(get(prereg_tab, y, "Money-CD", "lo"), get(prereg_tab, y, "Money-CD", "hi"), dig[[y]])), collapse = " & "), " \\\\"),
       "\\midrule", "\\multicolumn{4}{l}{\\textit{Tests of equality between treatment coefficients ($p$-values)}} \\\\")
t2lab <- c("MI-CD" = "MI $=$ CD", "UP-CD" = "UP $=$ CD", "MI-UP" = "MI $=$ UP", "Money-CD" = "CD $=$ average of MI and UP",
           "Joint MI=CD, UP=CD" = "MI $=$ CD and UP $=$ CD (joint)")
for (pq in names(t2lab))
  L <- c(L, paste0(t2lab[[pq]], " & ", paste(sapply(t2y, function(y) fmtp(get(prereg_tab, y, pq, "p"))), collapse = " & "), " \\\\"))
L <- c(L, "\\midrule", paste0("Observations & ", paste(rep(nobs(prereg[[1]]), 3), collapse = " & "), " \\\\"),
       paste0("Subjects (clusters) & ", paste(rep(nrow(subj), 3), collapse = " & "), " \\\\"), "\\bottomrule", "\\end{tabular}")
writeLines(L, file.path(tab_dir, "table2_preregistered.tex"))

# Table 3
lab <- c(MI = "MI (piece rate)", UP = "UP (separate account)", CD = "CD (charity)", Money = "MI and UP together")
wi <- function(v, g) within[within$outcome == v & within$group == g, ]
bt <- function(v, pq) between[between$outcome == v & between$comparison == pq, ]
L <- c("\\begin{tabular}{lccccccc}", "\\toprule",
       " & Mean & 95\\% CI & Median & Interquartile & Share & Signed-rank & Sign test \\\\",
       " & change & of the mean & change & range & up & $p$ & $p$ \\\\", "\\midrule")
for (v in c("work_time", "output")) {
  d <- if (v == "work_time") 1 else 2
  L <- c(L, sprintf("\\multicolumn{8}{l}{\\textit{%s}} \\\\", c(work_time = "A. Working time (seconds per period)", output = "B. Sliders completed per period")[[v]]))
  for (g in c("MI", "UP", "Money", "CD")) { w <- wi(v, g)
    L <- c(L, sprintf("%s & %s & %s & %s & %s & %.2f & %s & %s \\\\", lab[g], fnum(w$mean_change, d), cicell(w$ci95_low, w$ci95_high, d),
                      fnum(w$median_change, 1), cicell(w$q25, w$q75, 1), w$share_increase, fmtp(w$signed_rank_p), fmtp(w$sign_test_p))) }
  if (v == "work_time") L <- c(L, "\\addlinespace")
}
L <- c(L, "\\midrule", "\\multicolumn{8}{l}{\\textit{C. MI and UP together compared with CD}} \\\\",
       " & \\multicolumn{3}{c}{Working time} & \\multicolumn{4}{c}{Sliders completed} \\\\")
crow <- function(label, f) sprintf("%s & \\multicolumn{3}{c}{%s} & \\multicolumn{4}{c}{%s} \\\\", label, f(bt("work_time", "Money-CD"), 1), f(bt("output", "Money-CD"), 2))
L <- c(L, crow("Difference in mean changes", function(b, d) fnum(b$diff_mean, d)),
       crow("\\quad 95\\% confidence interval", function(b, d) cicell(b$ci95_low, b$ci95_high, d)),
       crow("\\quad Randomization test, $p$", function(b, d) fmtp(b$randomization_mean_p)),
       crow("Rank-sum (Mann--Whitney) test, $p$", function(b, d) fmtp(b$mannwhitney_p)),
       crow("\\quad Randomization test on ranks, $p$", function(b, d) fmtp(b$randomization_rank_p)),
       crow("\\quad Probability of superiority", function(b, d) formatC(b$prob_superiority, format = "f", digits = 2)),
       crow("Share up, Fisher's exact test, $p$", function(b, d) fmtp(b$fisher_share_increase_p)),
       "\\bottomrule", "\\end{tabular}")
writeLines(L, file.path(tab_dir, "table3_subject_level.tex"))

# Appendix Table A3: all pairwise comparisons of the subject-level changes
L <- c("\\begin{tabular}{lcccccc}", "\\toprule",
       " & Difference & Randomization & Rank-sum & Rank-sum $p$, & Probability of & Share up, \\\\",
       " & in means & $p$ & $p$ & Holm & superiority & Fisher $p$ \\\\", "\\midrule")
for (v in c("work_time", "output")) {
  d <- if (v == "work_time") 1 else 2
  L <- c(L, sprintf("\\multicolumn{7}{l}{\\textit{%s}} \\\\", c(work_time = "A. Working time (seconds per period)", output = "B. Sliders completed per period")[[v]]))
  for (pq in c("MI-CD", "UP-CD", "MI-UP", "Money-CD")) { b <- bt(v, pq)
    L <- c(L, sprintf("%s & %s & %s & %s & %s & %.2f & %s \\\\", c("MI-CD" = "MI vs CD", "UP-CD" = "UP vs CD", "MI-UP" = "MI vs UP", "Money-CD" = "MI and UP vs CD")[[pq]],
                      fnum(b$diff_mean, d), fmtp(b$randomization_mean_p), fmtp(b$mannwhitney_p),
                      if (is.na(b$mannwhitney_holm)) "" else fmtp(b$mannwhitney_holm), b$prob_superiority, fmtp(b$fisher_share_increase_p))) }
  L <- c(L, sprintf("Kruskal--Wallis, three groups & & & %s & & & \\\\", fmtp(bt(v, "MI-CD")$kruskal_p)))
  if (v == "work_time") L <- c(L, "\\addlinespace")
}
L <- c(L, "\\bottomrule", "\\end{tabular}")
writeLines(L, file.path(tab_dir, "tableA3_pairwise_tests.tex"))

# Table 4
L <- c("\\begin{tabular}{lcccccc}", "\\toprule",
       " & \\multicolumn{3}{c}{Bonus block, baseline control} & \\multicolumn{3}{c}{Difference-in-differences} \\\\",
       "\\cmidrule(lr){2-4}\\cmidrule(lr){5-7}",
       " & Time & Sliders & Sliders/s & Time & Sliders & Sliders/s \\\\", " & (1) & (2) & (3) & (4) & (5) & (6) \\\\", "\\midrule")
rowmap <- list(list("MI minus CD", "groupMI", "post_MI"), list("UP minus CD", "groupUP", "post_UP"),
               list("MI and UP together minus CD$^{\\dagger}$", "pool", "pool"))
dd <- rep(c(2, 2, 4), 2)
for (r in rowmap) {
  bs <- c(sapply(names(ys), function(y) g5("block2_s", y, r[[2]], "b")), sapply(names(ys), function(y) g5("did_s", y, r[[3]], "b")))
  ps <- c(sapply(names(ys), function(y) g5("block2_s", y, r[[2]], "p")), sapply(names(ys), function(y) g5("did_s", y, r[[3]], "p")))
  ss <- c(sapply(names(ys), function(y) g5("block2_s", y, r[[2]], "se")), sapply(names(ys), function(y) g5("did_s", y, r[[3]], "se")))
  L <- c(L, paste0(r[[1]], " & ", paste(mapply(cell, bs, ps, dd), collapse = " & "), " \\\\"),
         paste0(" & ", paste(mapply(secell, ss, dd), collapse = " & "), " \\\\"))
  if (r[[2]] == "pool") {
    lo <- c(sapply(names(ys), function(y) g5("block2_s", y, "pool", "lo")), sapply(names(ys), function(y) g5("did_s", y, "pool", "lo")))
    hi <- c(sapply(names(ys), function(y) g5("block2_s", y, "pool", "hi")), sapply(names(ys), function(y) g5("did_s", y, "pool", "hi")))
    L <- c(L, paste0("\\quad 95\\% confidence interval & ", paste(mapply(cicell, lo, hi, c(1, 2, 3, 1, 2, 3)), collapse = " & "), " \\\\"))
  }
}
bb <- sapply(names(ys), function(y) g5("block2_s", y, "base", "b")); bp <- sapply(names(ys), function(y) g5("block2_s", y, "base", "p"))
bs <- sapply(names(ys), function(y) g5("block2_s", y, "base", "se"))
L <- c(L, paste0("Baseline-block mean & ", paste(mapply(cell, bb, bp, dd[1:3]), collapse = " & "), " & & & \\\\"),
       paste0(" & ", paste(mapply(secell, bs, dd[1:3]), collapse = " & "), " & & & \\\\"),
       "\\midrule", paste0("$p$-value MI $=$ UP & ", paste(c(sapply(names(ys), function(y) fmtp(g5("block2_s", y, "MI-UP", "p"))),
                                                             sapply(names(ys), function(y) fmtp(g5("did_s", y, "MI-UP", "p")))), collapse = " & "), " \\\\"),
       "Period within block & Linear & Linear & Linear & FE & FE & FE \\\\", "Subject fixed effects & No & No & No & Yes & Yes & Yes \\\\",
       "Session fixed effects & Yes & Yes & Yes & $\\times$ block & $\\times$ block & $\\times$ block \\\\",
       paste0("Observations & ", paste(c(rep(nobs(regs$block2_s[[1]]), 3), rep(nobs(regs$did_s[[1]]), 3)), collapse = " & "), " \\\\"),
       "\\bottomrule", "\\end{tabular}")
writeLines(L, file.path(tab_dir, "table4_robustness.tex"))

# Appendix Table A1
termsA <- list(c("treatmentMI", "MI"), c("treatmentUP", "UP"), c("treatmentCD", "CD"), c("wperiod", "Period within block"),
               c("treatmentMI:wperiod", "MI $\\times$ period"), c("treatmentUP:wperiod", "UP $\\times$ period"),
               c("treatmentCD:wperiod", "CD $\\times$ period"), c("(Intercept)", "Constant"))
slopesA <- list(c("slope_MI", "MI"), c("slope_UP", "UP"), c("slope_CD", "CD"))
L <- c("\\begin{tabular}{lcc}", "\\toprule", " & Working time (s) & Sliders per working second \\\\", "\\midrule")
arow <- function(r) c(sprintf("%s & %s & %s \\\\", r[2], cell(get(appA, "work_time", r[1], "b"), get(appA, "work_time", r[1], "p"), 3),
                              cell(get(appA, "output_wt", r[1], "b"), get(appA, "output_wt", r[1], "p"), 3)),
                      sprintf(" & %s & %s \\\\", secell(get(appA, "work_time", r[1], "se"), 3), secell(get(appA, "output_wt", r[1], "se"), 3)))
for (r in termsA) L <- c(L, arow(r))
L <- c(L, "\\midrule", "\\multicolumn{3}{l}{\\textit{Trend within the bonus block (period coefficient plus interaction)}} \\\\")
for (r in slopesA) L <- c(L, arow(r))
L <- c(L, "\\midrule", sprintf("Observations & %d & %d \\\\", nobs(app$work_time), nobs(app$output_wt)), "\\bottomrule", "\\end{tabular}")
writeLines(L, file.path(tab_dir, "tableA1_period_interactions.tex"))

# Table 1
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
       row("Never used leisure in the baseline block (subjects)", "never_rested", 0, bal_p[["never_rested"]]),
       sprintf("Charity chosen (number of subjects): & & & & %s \\\\", formatC(bal_p[["charity"]], format = "f", digits = 3)),
       sapply(names(chn), function(k) sprintf("\\quad %s & %s & \\\\", chn[[k]], paste(ch[, k], collapse = " & "))),
       "\\bottomrule", "\\end{tabular}")
writeLines(L, file.path(tab_dir, "table1_balance.tex"))

# Appendix Table A2
rt <- function(v, g, col) rested_tab[rested_tab$variable == v & rested_tab$group == g, col]
L <- c("\\begin{tabular}{lcccccc}", "\\toprule",
       " & \\multicolumn{3}{c}{Working time (s)} & \\multicolumn{3}{c}{Sliders completed} \\\\",
       "\\cmidrule(lr){2-4}\\cmidrule(lr){5-7}",
       " & Mean & Median & Share up & Mean & Median & Share up \\\\", "\\midrule")
for (g in groups) L <- c(L, sprintf("%s ($n=%d$) & %.2f & %.1f & %.2f & %.2f & %.1f & %.2f \\\\", lab[g], rt("d_work_time", g, "n"),
  rt("d_work_time", g, "mean"), rt("d_work_time", g, "median"), rt("d_work_time", g, "share_up"),
  rt("d_output", g, "mean"), rt("d_output", g, "median"), rt("d_output", g, "share_up")))
L <- c(L, "\\midrule", "\\multicolumn{7}{l}{\\textit{Between-group tests ($p$-values)}} \\\\",
       " & Rank-sum & & Share up & Rank-sum & & Share up \\\\")
for (pq in c("MICD", "UPCD", "MoneyCD")) L <- c(L, sprintf("%s & %s & & %s & %s & & %s \\\\",
  c(MICD = "MI vs CD", UPCD = "UP vs CD", MoneyCD = "MI and UP vs CD")[[pq]],
  fmtp(rt("d_work_time", "CD", paste0("mw_", pq))), fmtp(rt("d_work_time", "CD", paste0("fi_", pq))),
  fmtp(rt("d_output", "CD", paste0("mw_", pq))), fmtp(rt("d_output", "CD", paste0("fi_", pq)))))
L <- c(L, "\\bottomrule", "\\end{tabular}")
writeLines(L, file.path(tab_dir, "tableA2_rested_subjects.tex"))

# ---- Numbers quoted in the text ------------------------------------------------
pct <- function(k, x) num(k, 100 * x, 0)

# Sample and procedures
num("n_subjects", nrow(subj), 0); num("n_per_group", nrow(subj) / 3, 0)
ss <- table(subj$sessionid)
num("n_sessions", length(ss), 0); num("session_min", min(ss), 0); num("session_max", max(ss), 0)
num("earn_min", min(subj$earnings_ils), 0); num("earn_max", max(subj$earnings_ils), 0); num("earn_mean", mean(subj$earnings_ils), 0)
num("donations_ils", sum(subj$donation_ils), 0); num("donations_exact", sum(subj$donation_exact_ils), 1)
num("cd_sliders_b2", sum(panel$output[panel$block == 2 & panel$group == "CD"]), 0)
pct("pct_female", mean(subj$female)); num("age_mean", mean(subj$age, na.rm = TRUE), 1); num("age_sd", sd(subj$age, na.rm = TRUE), 1)
num("n_age", sum(!is.na(subj$age)), 0)
pct("pct_periods_leisure", mean(panel$rest_time > 0))
num("out_base_mean", mean(panel$output[panel$block == 1]), 1)
num("rate90_base", rate_all, 1)
pct("pct_rate_below9", mean(rate1$rate90 < 9, na.rm = TRUE)); pct("pct_rate_9_135", mean(rate1$rate90 >= 9 & rate1$rate90 < 13.5, na.rm = TRUE))
pct("pct_rate_above135", mean(rate1$rate90 >= 13.5, na.rm = TRUE)); num("n_rate", sum(!is.na(rate1$rate90)), 0)
for (g in groups) { num(paste0("base_out_", g), bl(g, "output_1"), 1); num(paste0("base_wt_", g), bl(g, "work_time_1"), 1) }

# Overview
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

# Table 2
for (g in groups) {
  num(paste0("prereg_wt_", g), get(prereg_tab, "work_time", paste0("treatment", g), "b"), 1)
  pval(paste0("prereg_wt_", g), get(prereg_tab, "work_time", paste0("treatment", g), "p"))
}
pre2 <- prereg_tab[prereg_tab$outcome %in% c("work_time", "output_wt"), ]      # the two pre-registered outcomes
num("prereg_pair_pmin", min(pre2$p[pre2$term %in% c("MI-CD", "UP-CD", "MI-UP")]), 2)
num("prereg_pool_pmin", min(pre2$p[pre2$term == "Money-CD"]), 2)
num("prereg_joint_pmin", min(pre2$p[pre2$term == "Joint MI=CD, UP=CD"]), 2)
num("prereg_MIUP_pmin", min(prereg_tab$p[prereg_tab$term == "MI-UP"]), 2)
for (v in names(key)) { k <- key[[v]]; d <- c(work_time = 1, output = 2, output_wt = 3)[[v]]
  pval(paste0("prereg_", k, "_MoneyCD"), get(prereg_tab, v, "Money-CD", "p"))
  num(paste0("prereg_", k, "_MoneyCD_b"), get(prereg_tab, v, "Money-CD", "b"), d)
  num(paste0("prereg_", k, "_MoneyCD_lo"), get(prereg_tab, v, "Money-CD", "lo"), d)
  num(paste0("prereg_", k, "_MoneyCD_hi"), get(prereg_tab, v, "Money-CD", "hi"), d)
  pval(paste0("prereg_", k, "_joint"), get(prereg_tab, v, "Joint MI=CD, UP=CD", "p"))
  # UP minus MI in the bonus block
  num(paste0("upmi_", k, "_b2"), -get(prereg_tab, v, "MI-UP", "b"), d)
  num(paste0("upmi_", k, "_b2_lo"), -get(prereg_tab, v, "MI-UP", "hi"), d); num(paste0("upmi_", k, "_b2_hi"), -get(prereg_tab, v, "MI-UP", "lo"), d)
  # UP minus MI in the change between blocks (difference-in-differences without session controls)
  num(paste0("upmi_", k, "_d"), -g5("did", v, "MI-UP", "b"), d)
  num(paste0("upmi_", k, "_d_lo"), -g5("did", v, "MI-UP", "hi"), d); num(paste0("upmi_", k, "_d_hi"), -g5("did", v, "MI-UP", "lo"), d)
}
pct("pct_full_time_b2", mean(panel$work_time[panel$block == 2] >= 90))
num("mde_seconds", mde, 0); num("mde_d", mde / sd_change, 2)

# Subject-level changes
for (g in names(grp_sets)) for (v in c("work_time", "output")) { k <- key[[v]]; w <- wi(v, g)
  pct(paste0("pct_up_", k, "_", g), w$share_increase)
  num(paste0("med_", k, "_", g), w$median_change, 1); num(paste0("mean_", k, "_", g), w$mean_change, if (v == "output") 2 else 1)
  pval(paste0("signrank_", k, "_", g), w$signed_rank_p); pval(paste0("sign_", k, "_", g), w$sign_test_p)
}
pval("signrank_wt_MIUP_max", max(wi("work_time", "MI")$signed_rank_p, wi("work_time", "UP")$signed_rank_p))
pval("signrank_out_max", max(within$signed_rank_p[within$outcome == "output"]))
for (v in names(key)) for (cc in comps) { k <- paste0(key[[v]], "_", sub("-", "", cc$name)); b <- bt(v, cc$name)
  pval(paste0("mw_", k), b$mannwhitney_p); pval(paste0("rand_", k), b$randomization_mean_p)
  pval(paste0("randrank_", k), b$randomization_rank_p); pval(paste0("fisher_", k), b$fisher_share_increase_p)
  pct(paste0("ps_", k), b$prob_superiority)
  if (!is.na(b$mannwhitney_holm)) num(paste0("holm_", k), b$mannwhitney_holm, 3)
  d <- c(work_time = 1, output = 2, output_wt = 3)[[v]]
  num(paste0("dm_", k), b$diff_mean, d); num(paste0("dm_", k, "_lo"), b$ci95_low, d); num(paste0("dm_", k, "_hi"), b$ci95_high, d)
}
pval("kw_out", bt("output", "MI-CD")$kruskal_p); pval("kw_wt", bt("work_time", "MI-CD")$kruskal_p)

# Table 4 (with session controls) and the same without
for (v in names(key)) { k <- key[[v]]; d <- c(work_time = 1, output = 2, output_wt = 3)[[v]]
  for (sp in c("block2_s", "did_s", "block2", "did")) { s <- c(block2_s = "b2s", did_s = "dids", block2 = "b2", did = "did")[[sp]]
    pval(paste0(s, "_", k, "_pool"), g5(sp, v, "pool", "p")); num(paste0(s, "_", k, "_pool_b"), g5(sp, v, "pool", "b"), d)
    num(paste0(s, "_", k, "_pool_lo"), g5(sp, v, "pool", "lo"), d); num(paste0(s, "_", k, "_pool_hi"), g5(sp, v, "pool", "hi"), d)
    pval(paste0(s, "_", k, "_UPCD"), g5(sp, v, if (is_b2(sp)) "groupUP" else "post_UP", "p"))
    pval(paste0(s, "_", k, "_MICD"), g5(sp, v, if (is_b2(sp)) "groupMI" else "post_MI", "p"))
  }
}
num("robust_MIUP_pmin", min(reg5$p[reg5$term == "MI-UP"]), 2)

# Ceiling, subgroups, pilot
for (g in groups) { num(paste0("n_norest_", g), norest[g, "FALSE"], 0); num(paste0("n_rest_", g), norest[g, "TRUE"], 0) }
num("n_norest", sum(!subj$rested1), 0); pval("norest", p_norest)
for (g in groups) {
  pct(paste0("rest_pct_up_wt_", g), rt("d_work_time", g, "share_up"))
  num(paste0("rest_med_out_", g), rt("d_output", g, "median"), 1)
  num(paste0("norest_out_", g), mean(R0$d_output[R0$group == g]), 1)
}
pval("rest_fi_wt_MICD", rt("d_work_time", "CD", "fi_MICD")); pval("rest_fi_wt_MoneyCD", rt("d_work_time", "CD", "fi_MoneyCD"))
pval("rest_mw_out_MICD", rt("d_output", "CD", "mw_MICD")); pval("rest_mw_out_UPCD", rt("d_output", "CD", "mw_UPCD"))
pval("rest_mw_out_MoneyCD", rt("d_output", "CD", "mw_MoneyCD")); pval("rest_mw_wt_MoneyCD", rt("d_work_time", "CD", "mw_MoneyCD"))
pval("norest_mw_out_MoneyCD", norest_mw_out)
pval("ceiling_inter", coeftable(ceil_int)["money:norest", 4]); num("ceiling_inter_b", coeftable(ceil_int)["money:norest", 1], 2)
num("n_nopilot", nrow(np), 0)
pval("nopilot_mw_out_MoneyCD", np_mw("d_output")); pval("nopilot_mw_wt_MoneyCD", np_mw("d_work_time"))
pval("nopilot_randrank_out_MoneyCD", np_rand_rank_out); pval("nopilot_rand_out_MoneyCD", np_rand_mean_out)

# Margins
num("n_zero_work", sum(panel$work_time <= 0), 0); pct("pct_zero_work", mean(panel$work_time <= 0))
num("n_int_subj", nrow(int_s), 0)
pval("int_mw_MICD", wilcox.test(int_x$MI, int_x$CD, exact = FALSE)$p.value)
pval("int_mw_UPCD", wilcox.test(int_x$UP, int_x$CD, exact = FALSE)$p.value)
pval("int_mw_MoneyCD", wilcox.test(c(int_x$MI, int_x$UP), int_x$CD, exact = FALSE)$p.value)
pval("int_did_MI", coeftable(int_did)["post_MI", 4]); pval("int_did_UP", coeftable(int_did)["post_UP", 4])
pval("int_did_pool", coeftable(int_did_pool)["post_money", 4]); pval("int_did_CD", coeftable(int_did)["post", 4])
for (g in rownames(dec)) { num(paste0("dec_time_", g), dec[g, "time"], 2); num(paste0("dec_rate_", g), dec[g, "rate"], 2); num(paste0("dec_total_", g), dec[g, "total"], 2) }
pct("dec_time_share", dec["Gap", "time"] / dec["Gap", "total"]); pct("dec_rate_share", dec["Gap", "rate"] / dec["Gap", "total"])

# Ratio of the observed changes
num("ratio_out", ratio_fun(subj), 2); num("ratio_out_lo", ratio_ci95[1], 2); num("ratio_out_hi", ratio_ci95[2], 2)
num("ratio_out_lo90", ratio_ci90[1], 2); num("ratio_out_hi90", ratio_ci90[2], 2)
num("ratio_wt", ratio_wt_fun(subj), 2)
num("ratio_delta_minus1", ratio_delta(-1), 2); num("ratio_delta_plus1", ratio_delta(1), 2)
num("money_d_out", mean(subj$d_output[subj$group != "CD"]), 2); num("cd_d_out", mean(subj$d_output[subj$group == "CD"]), 2)

# Trends within the bonus block (Appendix Table A1)
for (g in groups) { num(paste0("slope_wt_", g), get(appA, "work_time", paste0("slope_", g), "b"), 2); pval(paste0("slope_wt_", g), get(appA, "work_time", paste0("slope_", g), "p")) }
num("slope_wt_pmin", min(sapply(groups, function(g) get(appA, "work_time", paste0("slope_", g), "p"))), 2)
num("slope_wt_base", get(appA, "work_time", "wperiod", "b"), 2)

write_numbers("02_analysis.R")
cat("02_analysis.R done\n")
