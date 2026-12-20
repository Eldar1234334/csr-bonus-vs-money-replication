# ---------------------------------------------------------------------------
# 03_figures.R  --  Figures 1 and 2
# Figure 1: mean working time and sliders per period, by group (both blocks).
# Figure 2: subject-level change (bonus block minus baseline block), by group.
# Input : output/panel.csv, output/subjects.csv
# Output: output/figures/fig1_effort_by_period.png/.pdf, output/figures/fig2_subject_changes.png/.pdf
#         (PNG for the notebook, vector PDF for the paper)

source(file.path(Sys.getenv("REPLICATION_ROOT", unset = getwd()), "R", "00_setup.R"))
fig_dir <- P("output", "figures")
panel <- read.csv(P("output", "panel.csv"))
subj  <- read.csv(P("output", "subjects.csv"), fileEncoding = "UTF-8")

labs_g <- c(MI = "Money (higher piece rate)", UP = "Money (separate account)", CD = "Charity donation")
cols   <- c(MI = "#1f5fa8", UP = "#7a7a7a", CD = "#c46a00")
shapes <- c(MI = 16, UP = 15, CD = 17)
ltys   <- c(MI = "solid", UP = "dashed", CD = "solid")
theme_paper <- theme_classic(base_size = 9) +
  theme(legend.position = "top", legend.title = element_blank(),
        axis.text = element_text(size = 7, colour = "black"),
        legend.text = element_text(size = 8), strip.background = element_blank(),
        strip.text = element_text(size = 9, hjust = 0, face = "bold"))

# ---- Figure 1 -----------------------------------------------------------------
# Shows: Effort by period: line plots, period 1-20 across, mean working time (s) and mean sliders up,
#        three groups (money piece rate, money separate account, charity). All rise after period 10.
# Methods:
# 1. 117 subjects in 9 sessions; practice periods dropped; periods 1-10 pay 10 points per slider for all,
#    periods 11-20 add the assigned 5-point bonus.
# 2. Working time = 90 s minus seconds in leisure mode (leisure earnings / 1.5); output = sliders placed at 50.
# 3. Each point is the mean over the 39 subjects of a group in that period; groups are defined by their
#    period 11-20 assignment. Dotted line marks the start of the bonus block.
pm <- panel %>% group_by(group, period20) %>%
  summarise(`a  Working time per period (s)` = mean(work_time),
            `b  Sliders completed per period` = mean(output), .groups = "drop") %>%
  tidyr::pivot_longer(-c(group, period20), names_to = "measure", values_to = "value") %>%
  mutate(group = factor(group, levels = c("MI", "UP", "CD")))
f1 <- ggplot(pm, aes(period20, value, colour = group, shape = group, linetype = group)) +
  geom_vline(xintercept = 10.5, linetype = "dotted", colour = "grey45") +
  geom_line(linewidth = 0.5) + geom_point(size = 1.5) +
  facet_wrap(~measure, scales = "free_y") +
  scale_colour_manual(values = cols, labels = labs_g) + scale_shape_manual(values = shapes, labels = labs_g) +
  scale_linetype_manual(values = ltys, labels = labs_g) +
  scale_x_continuous(breaks = c(1, 5, 10, 15, 20)) +
  labs(x = "Period (1-10 baseline: 10 pts/slider; 11-20 bonus: +5 pts/slider)", y = NULL) + theme_paper
# PNG for the notebook; vector PDF for the paper
ggsave(file.path(fig_dir, "fig1_effort_by_period.png"), f1, width = 7.2, height = 3.0, dpi = 400)
ggsave(file.path(fig_dir, "fig1_effort_by_period.pdf"), f1, width = 7.2, height = 3.0)

# ---- Figure 2 -----------------------------------------------------------------
# Shows: Change in effort per subject: strip plots, group across, change from baseline block up
#        (working time s; sliders), black bar = group median.
# Methods:
# 1. For each subject, mean per period in periods 11-20 minus mean in periods 1-10.
# 2. Each dot is one subject (39 per group), jittered horizontally; black bar = group median.
sl <- subj %>% select(group, d_work_time, d_output) %>%
  tidyr::pivot_longer(-group, names_to = "measure", values_to = "change") %>%
  mutate(measure = factor(measure, levels = c("d_work_time", "d_output"),
                          labels = c("a  Change in working time (s)", "b  Change in sliders per period")),
         group = factor(group, levels = c("MI", "UP", "CD"),
                        labels = c("Money:\npiece rate", "Money:\nseparate account", "Charity\ndonation")))
med <- sl %>% group_by(measure, group) %>% summarise(m = median(change), .groups = "drop")
set.seed(1)
f2 <- ggplot(sl, aes(group, change, colour = group)) +
  geom_hline(yintercept = 0, linetype = "dotted", colour = "grey45") +
  geom_jitter(width = 0.12, height = 0, size = 1.1, alpha = 0.7) +
  geom_errorbar(data = med, aes(x = group, ymin = m, ymax = m), inherit.aes = FALSE, width = 0.45, linewidth = 0.8) +
  facet_wrap(~measure, scales = "free_y") +
  scale_colour_manual(values = unname(cols[c("MI", "UP", "CD")]), guide = "none") +
  labs(x = NULL, y = NULL) + theme_paper
ggsave(file.path(fig_dir, "fig2_subject_changes.png"), f2, width = 7.2, height = 3.0, dpi = 400)
ggsave(file.path(fig_dir, "fig2_subject_changes.pdf"), f2, width = 7.2, height = 3.0)
cat("03_figures.R done\n")
