setwd("~/STATS_5101_Project")

library(dplyr)
library(ggplot2)
library(gridExtra)
library(emmeans)

dir.create("figures", showWarnings = FALSE)

# Data
h1b_2021 <- read.csv("data/h-1b-data-export-2021.csv")
h1b_2022 <- read.csv("data/h-1b-data-export-2022.csv")
h1b_2023 <- read.csv("data/h-1b-data-export-2023.csv")

h1b_all <- rbind(h1b_2021, h1b_2022, h1b_2023)
h1b_all$Fiscal.Year <- as.factor(h1b_all$Fiscal.Year)

# Blank and non-geographic State entries in the raw data
sum(h1b_all$State == "")
table(h1b_all$Fiscal.Year[h1b_all$State == ""])
sum(h1b_all$State == "XX")
sum(h1b_all$State == "AE")

# Employer records for the locations missing from some years
h1b_all %>%
  filter(State %in% c("AK", "VI", "AE", "XX")) %>%
  count(State, Fiscal.Year)

# Aggregate by location (State) and fiscal year; add log(x + 1) versions
h1b_agg <- h1b_all %>%
  group_by(Fiscal.Year, State) %>%
  summarise(
    initial_approvals    = sum(Initial.Approval,    na.rm = TRUE),
    continuing_approvals = sum(Continuing.Approval, na.rm = TRUE),
    initial_denials      = sum(Initial.Denial,      na.rm = TRUE),
    continuing_denials   = sum(Continuing.Denial,   na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    log_initial_approvals    = log1p(initial_approvals),
    log_continuing_approvals = log1p(continuing_approvals),
    log_initial_denials      = log1p(initial_denials),
    log_continuing_denials   = log1p(continuing_denials)
  )

# Design check
n_distinct(h1b_agg$State)          # distinct State codes
table(h1b_agg$Fiscal.Year)         # observations per fiscal year
table(table(h1b_agg$State))        # locations present in 1, 2, or 3 years

# Locations missing from a year
h1b_agg %>% group_by(State) %>% filter(n() < 3) %>%
  arrange(State, Fiscal.Year) %>% print(n = Inf)

# Contribution of the non-geographic codes ("", XX, AE)
h1b_agg %>%
  mutate(not_a_place = State %in% c("", "XX", "AE")) %>%
  group_by(not_a_place) %>%
  summarise(across(c(initial_approvals, continuing_approvals,
                     initial_denials, continuing_denials), sum))

# Zero counts (to justify log(x + 1))
sum(h1b_agg$initial_approvals == 0)
sum(h1b_agg$continuing_approvals == 0)
sum(h1b_agg$initial_denials == 0)
sum(h1b_agg$continuing_denials == 0)

# Mean approvals and denials by fiscal year
plot_data <- h1b_agg %>%
  group_by(Fiscal.Year) %>%
  summarise(
    mean_initial    = mean(initial_approvals),
    se_initial      = sd(initial_approvals) / sqrt(n()),
    mean_continuing = mean(continuing_approvals),
    se_continuing   = sd(continuing_approvals) / sqrt(n())
  )
print(plot_data)

p1 <- ggplot(plot_data, aes(x = Fiscal.Year, y = mean_initial, fill = Fiscal.Year)) +
  geom_bar(stat = "identity", width = 0.5) +
  geom_errorbar(aes(ymin = mean_initial - se_initial,
                    ymax = mean_initial + se_initial), width = 0.2) +
  labs(x = "Fiscal Year", y = "Mean Initial Approvals") +
  theme_minimal() +
  theme(legend.position = "none", panel.grid = element_blank(),
        axis.line = element_line(color = "black")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05)))

p2 <- ggplot(plot_data, aes(x = Fiscal.Year, y = mean_continuing, fill = Fiscal.Year)) +
  geom_bar(stat = "identity", width = 0.5) +
  geom_errorbar(aes(ymin = mean_continuing - se_continuing,
                    ymax = mean_continuing + se_continuing), width = 0.2) +
  labs(x = "Fiscal Year", y = "Mean Continuing Approvals") +
  theme_minimal() +
  theme(legend.position = "none", panel.grid = element_blank(),
        axis.line = element_line(color = "black")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05)))

pdf("figures/mean_approvals_initial_continuing_barplots.pdf", width = 10, height = 5)
grid.arrange(p1, p2, ncol = 2)
dev.off()

plot_data_denials <- h1b_agg %>%
  group_by(Fiscal.Year) %>%
  summarise(
    mean_initial_denials    = mean(initial_denials),
    se_initial_denials      = sd(initial_denials) / sqrt(n()),
    mean_continuing_denials = mean(continuing_denials),
    se_continuing_denials   = sd(continuing_denials) / sqrt(n())
  )
print(plot_data_denials, width = Inf)

p3 <- ggplot(plot_data_denials, aes(x = Fiscal.Year, y = mean_initial_denials, fill = Fiscal.Year)) +
  geom_bar(stat = "identity", width = 0.5) +
  geom_errorbar(aes(ymin = mean_initial_denials - se_initial_denials,
                    ymax = mean_initial_denials + se_initial_denials), width = 0.2) +
  labs(x = "Fiscal Year", y = "Mean Initial Denials") +
  theme_minimal() +
  theme(legend.position = "none", panel.grid = element_blank(),
        axis.line = element_line(color = "black")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05)))

p4 <- ggplot(plot_data_denials, aes(x = Fiscal.Year, y = mean_continuing_denials, fill = Fiscal.Year)) +
  geom_bar(stat = "identity", width = 0.5) +
  geom_errorbar(aes(ymin = mean_continuing_denials - se_continuing_denials,
                    ymax = mean_continuing_denials + se_continuing_denials), width = 0.2) +
  labs(x = "Fiscal Year", y = "Mean Continuing Denials") +
  theme_minimal() +
  theme(legend.position = "none", panel.grid = element_blank(),
        axis.line = element_line(color = "black")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05)))

pdf("figures/mean_denials_initial_continuing_barplots.pdf", width = 10, height = 5)
grid.arrange(p3, p4, ncol = 2)
dev.off()

# One-way ANOVAs (approvals) 
# Initial approvals: untransformed and log-transformed models
anova_initial     <- aov(initial_approvals ~ Fiscal.Year, data = h1b_agg)
log_anova_initial <- aov(log_initial_approvals ~ Fiscal.Year, data = h1b_agg)

pdf("figures/anova_initial_approvals_diagnostic_plots.pdf", width = 8, height = 8)
par(mfrow = c(2, 2))
plot(anova_initial, which = c(1, 2), sub.caption = "",
     caption = list("Untransformed: Residuals vs Fitted", "Untransformed: Normal Q-Q"))
plot(log_anova_initial, which = c(1, 2), sub.caption = "",
     caption = list("Log-transformed: Residuals vs Fitted", "Log-transformed: Normal Q-Q"))
dev.off()

summary(log_anova_initial)

# Continuing approvals
anova_continuing     <- aov(continuing_approvals ~ Fiscal.Year, data = h1b_agg)
log_anova_continuing <- aov(log_continuing_approvals ~ Fiscal.Year, data = h1b_agg)

pdf("figures/anova_continuing_approvals_diagnostic_plots.pdf", width = 8, height = 8)
par(mfrow = c(2, 2))
plot(anova_continuing, which = c(1, 2), sub.caption = "",
     caption = list("Untransformed: Residuals vs Fitted", "Untransformed: Normal Q-Q"))
plot(log_anova_continuing, which = c(1, 2), sub.caption = "",
     caption = list("Log-transformed: Residuals vs Fitted", "Log-transformed: Normal Q-Q"))
dev.off()

summary(log_anova_continuing)

# One-way log models for denials (used only for the model comparison)
log_anova_initial_denials    <- aov(log_initial_denials ~ Fiscal.Year, data = h1b_agg)
log_anova_continuing_denials <- aov(log_continuing_denials ~ Fiscal.Year, data = h1b_agg)
summary(log_anova_initial_denials)
summary(log_anova_continuing_denials)

# Why blocking: trajectories by location
traj <- h1b_agg %>%
  mutate(group_label = ifelse(State == "", "Blank state code", "Other locations"))

p_traj <- ggplot(traj, aes(x = Fiscal.Year, y = log_initial_approvals, group = State)) +
  geom_line(aes(color = group_label, alpha = group_label, linewidth = group_label)) +
  stat_summary(aes(group = 1), fun = mean, geom = "line", color = "black", linewidth = 1.3) +
  scale_color_manual(values = c("Blank state code" = "red", "Other locations" = "grey40")) +
  scale_alpha_manual(values = c("Blank state code" = 1, "Other locations" = 0.5)) +
  scale_linewidth_manual(values = c("Blank state code" = 1, "Other locations" = 0.4)) +
  labs(x = "Fiscal Year", y = "log(initial approvals + 1)", color = NULL) +
  guides(alpha = "none", linewidth = "none") +
  theme_minimal() +
  theme(legend.position = "bottom")

pdf("figures/state_trajectories_initial_approvals.pdf", width = 6, height = 4.5)
print(p_traj)
dev.off()

# Blank-state record (rows 1, 57, 114), largest counts, and spread between locations
as.data.frame(h1b_agg[c(1, 57, 114), ])
h1b_agg %>% arrange(desc(initial_approvals)) %>% head(3)
h1b_agg %>%
  group_by(State) %>%
  summarise(avg = mean(log_initial_approvals)) %>%
  summarise(sd_between_locations = sd(avg))

# Blocked ANOVAs (State as blocking factor) 
# State first so the Fiscal.Year row is adjusted for State (design slightly unbalanced)
log_block_initial            <- aov(log_initial_approvals    ~ State + Fiscal.Year, data = h1b_agg)
log_block_continuing         <- aov(log_continuing_approvals ~ State + Fiscal.Year, data = h1b_agg)
log_block_initial_denials    <- aov(log_initial_denials      ~ State + Fiscal.Year, data = h1b_agg)
log_block_continuing_denials <- aov(log_continuing_denials   ~ State + Fiscal.Year, data = h1b_agg)

summary(log_block_initial)
summary(log_block_continuing)
summary(log_block_initial_denials)
summary(log_block_continuing_denials)

# Tukey-adjusted pairwise comparisons of fiscal years
emmeans(log_block_initial,            pairwise ~ Fiscal.Year, adjust = "tukey")
emmeans(log_block_continuing,         pairwise ~ Fiscal.Year, adjust = "tukey")
emmeans(log_block_initial_denials,    pairwise ~ Fiscal.Year, adjust = "tukey")
emmeans(log_block_continuing_denials, pairwise ~ Fiscal.Year, adjust = "tukey")

# Model comparison: fiscal year only vs. State + fiscal year
anova(log_anova_initial,            log_block_initial)
anova(log_anova_continuing,         log_block_continuing)
anova(log_anova_initial_denials,    log_block_initial_denials)
anova(log_anova_continuing_denials, log_block_continuing_denials)

# Diagnostics for the blocked models
pdf("figures/anova_blocked_approvals_diagnostic_plots.pdf", width = 8, height = 8)
par(mfrow = c(2, 2))
plot(log_block_initial, which = c(1, 2), sub.caption = "",
     caption = list("Initial approvals: Residuals vs Fitted", "Initial approvals: Normal Q-Q"))
plot(log_block_continuing, which = c(1, 2), sub.caption = "",
     caption = list("Continuing approvals: Residuals vs Fitted", "Continuing approvals: Normal Q-Q"))
dev.off()

pdf("figures/anova_blocked_denials_diagnostic_plots.pdf", width = 8, height = 8)
par(mfrow = c(2, 2))
plot(log_block_initial_denials, which = c(1, 2), sub.caption = "",
     caption = list("Initial denials: Residuals vs Fitted", "Initial denials: Normal Q-Q"))
plot(log_block_continuing_denials, which = c(1, 2), sub.caption = "",
     caption = list("Continuing denials: Residuals vs Fitted", "Continuing denials: Normal Q-Q"))
dev.off()

# Normality of the blocked-model residuals (Shapiro-Wilk)
shapiro.test(residuals(log_block_initial))
shapiro.test(residuals(log_block_continuing))
shapiro.test(residuals(log_block_initial_denials))
shapiro.test(residuals(log_block_continuing_denials))

# Sensitivity: exclude non-geographic codes (blank, XX, AE) 
h1b_places <- h1b_agg %>% filter(!State %in% c("", "XX", "AE"))
nrow(h1b_places)               # 162 observations
n_distinct(h1b_places$State)   # 55 locations

bp_initial <- aov(log_initial_approvals    ~ State + Fiscal.Year, data = h1b_places)
bp_contin  <- aov(log_continuing_approvals ~ State + Fiscal.Year, data = h1b_places)
bp_i_den   <- aov(log_initial_denials      ~ State + Fiscal.Year, data = h1b_places)
bp_c_den   <- aov(log_continuing_denials   ~ State + Fiscal.Year, data = h1b_places)

summary(bp_initial)
summary(bp_contin)
summary(bp_i_den)
summary(bp_c_den)

shapiro.test(residuals(bp_initial))
shapiro.test(residuals(bp_contin))
shapiro.test(residuals(bp_i_den))
shapiro.test(residuals(bp_c_den))

emmeans(bp_initial, pairwise ~ Fiscal.Year, adjust = "tukey")
emmeans(bp_contin,  pairwise ~ Fiscal.Year, adjust = "tukey")
emmeans(bp_i_den,   pairwise ~ Fiscal.Year, adjust = "tukey")
emmeans(bp_c_den,   pairwise ~ Fiscal.Year, adjust = "tukey")
