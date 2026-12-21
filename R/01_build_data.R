# ---------------------------------------------------------------------------
# 01_build_data.R  --  builds the analysis files from the raw z-Tree output.
#   Input : data/sessions/session_1.csv ... session_9.csv (z-Tree subjects tables)
#           data/questionnaires/*.sbj (z-Tree questionnaire answers)
#   Output: output/panel.csv     (117 subjects x 20 paid periods)
#           output/subjects.csv  (one row per subject: block means, changes, earnings, gender, age)
# ---------------------------------------------------------------------------
source(file.path(Sys.getenv("REPLICATION_ROOT", unset = getwd()), "R", "00_setup.R"))

# ---- 1. Read the z-Tree subject tables ---------------------------------------
# session_0 (pilot of 9 March 2023) is not part of the sample, as pre-registered.
files <- P("data", "sessions", sprintf("session_%d.csv", 1:9))
read_session <- function(f) {
  x <- read.csv(f, check.names = FALSE, fileEncoding = "latin1",
                stringsAsFactors = FALSE)
  x <- x[, !duplicated(tolower(names(x)))]          # TotalProfit appears twice
  names(x) <- tolower(names(x))
  x[, c("sessionid", "subject", "period", "treat", "restprofit",
        "balanced_sliders", "charity_name", "moneytopay", "totaltodonate")]
}
raw <- bind_rows(lapply(files, read_session))
raw$sessionid <- as.character(raw$sessionid)

# ---- 2. Variables (as in the original Stata code, Analysis.do) ---------------
# Periods 1-2 are practice; 3-12 = block 1 (baseline); 13-22 = block 2 (bonus).
# Leisure pays 1.5 points per second, so leisure seconds = leisure earnings / 1.5.
# z-Tree records leisure time with sub-second precision and can overshoot the 90-second period by
# up to about a second; leisure seconds are rounded and capped at 90 (the checks below count how
# often the cap binds).
panel <- raw %>%
  mutate(sid = as.integer(factor(paste(sessionid, sprintf("%02d", subject))))) %>%
  filter(period %in% 3:22) %>%                       # the 20 paid periods only
  mutate(
    rest_raw   = restprofit / 1.5,
    block      = ifelse(period <= 12, 1L, 2L),
    wperiod    = ifelse(block == 1, period - 2L, period - 12L),  # 1..10 within block
    period20   = ifelse(block == 1, wperiod, wperiod + 10L),      # 1..20
    rest_time  = pmin(round(restprofit / 1.5), 90),
    work_time  = 90 - rest_time,
    output     = balanced_sliders,
    output_wt  = ifelse(work_time > 0, output / work_time, 0)
  )

# ---- Integrity checks on the raw panel -----------------------------------------
chk <- panel %>% group_by(sid) %>%
  summarise(n1 = sum(block == 1), n2 = sum(block == 2), ntreat = n_distinct(treat[block == 2]), .groups = "drop")
stopifnot(all(chk$n1 == 10), all(chk$n2 == 10),      # exactly ten periods per block and subject
          all(chk$ntreat == 1),                      # one treatment code per subject in block 2
          all(panel$rest_raw < 92),                  # the cap never removes more than a timing overshoot
          !any(panel$output > 0 & panel$work_time <= 0))   # no output without recorded work
num("n_rest_capped", sum(round(panel$rest_raw) > 90), 0)
num("max_rest_raw", max(panel$rest_raw), 1)

grp <- panel %>% filter(block == 2) %>% group_by(sid) %>%
  summarise(group = c("MI", "UP", "CD")[first(treat)], .groups = "drop")
panel <- panel %>% left_join(grp, by = "sid") %>%
  mutate(treatment = ifelse(block == 1, "Base", group),
         post = as.integer(block == 2))

# ---- 3. Demographics from the questionnaire (.sbj) files ---------------------
# Hebrew answers are in Windows-1255. "זכר" = male, "נקבה" = female.
read_sbj <- function(f) {
  con <- file(f, encoding = "CP1255")
  lines <- readLines(con, warn = FALSE)
  close(con)
  rows <- strsplit(sub("\r$", "", lines), "\t")
  get <- function(key) {
    r <- rows[[which(vapply(rows, `[`, "", 1) == key)]]
    r[-1]
  }
  s <- get("Subject"); g <- get("gender"); a <- get("age")
  keep <- nzchar(trimws(s))
  data.frame(sessionid = sub("\\.sbj$", "", basename(f)),
             subject = as.integer(s[keep]),
             female = ifelse(trimws(g[keep]) == "\u05e0\u05e7\u05d1\u05d4", 1L,
                       ifelse(trimws(g[keep]) == "\u05d6\u05db\u05e8", 0L, NA_integer_)),
             age = suppressWarnings(as.numeric(a[keep])),
             stringsAsFactors = FALSE)
}
demo <- bind_rows(lapply(list.files(P("data", "questionnaires"),
                                    pattern = "\\.sbj$", full.names = TRUE), read_sbj))
# One subject typed an age of 2, which is a typing error (subjects are university students).
# We treat this age as missing; age is used only in the description of the sample.
num("n_age_missing", sum(!is.na(demo$age) & demo$age < 16), 0)
demo$age[!is.na(demo$age) & demo$age < 16] <- NA

# ---- 4. Subject-level file ----------------------------------------------------
subjects <- panel %>%
  group_by(sid, sessionid, subject, group, charity_name) %>%
  summarise(
    work_time_1 = mean(work_time[block == 1]), work_time_2 = mean(work_time[block == 2]),
    output_1    = mean(output[block == 1]),    output_2    = mean(output[block == 2]),
    output_wt_1 = mean(output_wt[block == 1]), output_wt_2 = mean(output_wt[block == 2]),
    earnings_ils = max(moneytopay[period == 22]),
    donation_ils = max(totaltodonate[period == 22]),
    # donation implied by the contract before rounding: 5 points per slider, 100 points = 1.5 ILS
    donation_exact_ils = ifelse(first(group) == "CD", sum(output[block == 2]) * 5 * 1.5 / 100, 0),
    # payment implied by the contract before rounding: all points earned, plus the 20 ILS show-up fee
    earnings_exact_ils = 20 + 1.5 / 100 * sum(restprofit + output * ifelse(block == 2 & first(group) == "MI", 15, 10) +
                                               ifelse(block == 2 & first(group) == "UP", 5 * output, 0)),
    .groups = "drop") %>%
  mutate(d_work_time = work_time_2 - work_time_1,
         d_output    = output_2 - output_1,
         d_output_wt = output_wt_2 - output_wt_1) %>%
  left_join(demo, by = c("sessionid", "subject"))

# Baseline (block-1) means, used as controls in the block-2 regressions
panel <- panel %>% left_join(subjects %>% select(sid, work_time_1, output_1, output_wt_1),
                             by = "sid")

stopifnot(n_distinct(panel$sid) == 117, nrow(panel) == 117 * 20,
          all(table(grp$group) == 39), !anyNA(subjects$female),
          # z-Tree rounds each subject's payment and donation up to a whole shekel
          all(ceiling(subjects$earnings_exact_ils - 1e-9) == subjects$earnings_ils),
          all(ceiling(subjects$donation_exact_ils - 1e-9) == subjects$donation_ils),
          # treatments were assigned in equal numbers within every session
          all(apply(table(subjects$sessionid, subjects$group), 1, function(z) length(unique(z)) == 1)))

write.csv(panel %>% select(sid, sessionid, subject, group, treatment, block, post,
                           wperiod, period20, rest_time, work_time, output, output_wt,
                           work_time_1, output_1, output_wt_1),
          P("output", "panel.csv"), row.names = FALSE)
write.csv(subjects, P("output", "subjects.csv"), row.names = FALSE,
          fileEncoding = "UTF-8")
write_numbers("01_build_data.R")
cat("01_build_data.R: panel", nrow(panel), "rows;", nrow(subjects), "subjects\n")
