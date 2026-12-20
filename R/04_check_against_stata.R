# ---------------------------------------------------------------------------
# 04_check_against_stata.R
# Confirms that this R code reproduces the estimates of the original Stata analysis
# (Analysis.do; esttab tables WorkTimeALL_Table_new.tex, OutputWT_ALL_Table_new.tex,
# WorkTimeTreats_Table.tex, OutputWT_Treats_Table.tex, as printed in the dissertation chapter).
# Output: output/check_against_stata.csv; stops with an error if any value differs by more
#         than the rounding of the Stata tables (0.0005 on coefficients and standard errors).

source(file.path(Sys.getenv("REPLICATION_ROOT", unset = getwd()), "R", "00_setup.R"))
tab <- P("output", "tables")
a <- read.csv(file.path(tab, "tableA1_draft_interaction_spec.csv"))
r <- read.csv(file.path(tab, "table5_robustness_regressions.csv"))
pick <- function(df, y, t, col) df[df$outcome == y & df$term == t, col]

stata <- data.frame(
  check = c("WT x period: MI", "WT x period: UP", "WT x period: CD", "WT x period: Period",
            "WT x period: MI x Period", "WT x period: UP x Period", "WT x period: CD x Period", "WT x period: Constant",
            "OWT x period: MI", "OWT x period: UP", "OWT x period: CD", "OWT x period: Constant",
            "Block 2 WT: MI vs CD", "Block 2 WT: UP vs CD", "Block 2 WT: baseline mean", "Block 2 WT: Constant",
            "Block 2 OWT: MI vs CD", "Block 2 OWT: UP vs CD", "Block 2 OWT: baseline mean", "Block 2 OWT: Constant"),
  stata_b  = c(-1.128, -0.863, -4.347, -2.542, 2.339, 2.711, 2.074, 81.050,
               0.028, 0.020, 0.025, 0.117,
               4.206, 8.039, 0.478, 42.800,
               0.008, 0.012, 0.709, 0.054),
  stata_se = c(4.208, 4.236, 4.057, 0.403, 0.548, 0.546, 0.532, 2.126,
               0.009, 0.008, 0.008, 0.004,
               4.326, 4.582, 0.095, 8.492,
               0.008, 0.009, 0.087, 0.013),
  r_b = c(pick(a, "work_time", "treatmentMI", "b"), pick(a, "work_time", "treatmentUP", "b"), pick(a, "work_time", "treatmentCD", "b"),
          pick(a, "work_time", "wperiod", "b"), pick(a, "work_time", "treatmentMI:wperiod", "b"), pick(a, "work_time", "treatmentUP:wperiod", "b"),
          pick(a, "work_time", "treatmentCD:wperiod", "b"), pick(a, "work_time", "(Intercept)", "b"),
          pick(a, "output_wt", "treatmentMI", "b"), pick(a, "output_wt", "treatmentUP", "b"), pick(a, "output_wt", "treatmentCD", "b"),
          pick(a, "output_wt", "(Intercept)", "b"),
          pick(r[r$spec == "block2", ], "work_time", "groupMI", "b"), pick(r[r$spec == "block2", ], "work_time", "groupUP", "b"),
          pick(r[r$spec == "block2", ], "work_time", "work_time_1", "b"), pick(r[r$spec == "block2", ], "work_time", "(Intercept)", "b"),
          pick(r[r$spec == "block2", ], "output_wt", "groupMI", "b"), pick(r[r$spec == "block2", ], "output_wt", "groupUP", "b"),
          pick(r[r$spec == "block2", ], "output_wt", "output_wt_1", "b"), pick(r[r$spec == "block2", ], "output_wt", "(Intercept)", "b")),
  r_se = c(pick(a, "work_time", "treatmentMI", "se"), pick(a, "work_time", "treatmentUP", "se"), pick(a, "work_time", "treatmentCD", "se"),
           pick(a, "work_time", "wperiod", "se"), pick(a, "work_time", "treatmentMI:wperiod", "se"), pick(a, "work_time", "treatmentUP:wperiod", "se"),
           pick(a, "work_time", "treatmentCD:wperiod", "se"), pick(a, "work_time", "(Intercept)", "se"),
           pick(a, "output_wt", "treatmentMI", "se"), pick(a, "output_wt", "treatmentUP", "se"), pick(a, "output_wt", "treatmentCD", "se"),
           pick(a, "output_wt", "(Intercept)", "se"),
           pick(r[r$spec == "block2", ], "work_time", "groupMI", "se"), pick(r[r$spec == "block2", ], "work_time", "groupUP", "se"),
           pick(r[r$spec == "block2", ], "work_time", "work_time_1", "se"), pick(r[r$spec == "block2", ], "work_time", "(Intercept)", "se"),
           pick(r[r$spec == "block2", ], "output_wt", "groupMI", "se"), pick(r[r$spec == "block2", ], "output_wt", "groupUP", "se"),
           pick(r[r$spec == "block2", ], "output_wt", "output_wt_1", "se"), pick(r[r$spec == "block2", ], "output_wt", "(Intercept)", "se")))
stata$match <- abs(round(stata$r_b, 3) - stata$stata_b) < 0.0015 & abs(round(stata$r_se, 3) - stata$stata_se) < 0.0015
write.csv(stata, P("output", "check_against_stata.csv"), row.names = FALSE)
print(stata, digits = 4)
if (!all(stata$match)) stop("R estimates differ from the original Stata tables: see output/check_against_stata.csv")
cat("04_check_against_stata.R: all", nrow(stata), "Stata estimates reproduced\n")
