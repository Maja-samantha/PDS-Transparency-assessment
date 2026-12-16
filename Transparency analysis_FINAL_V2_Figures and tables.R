#SCRIPT for presenting data from Transparency assessment.
# This script only makes figures. All classification, manual decisions
# and levels are done in the main script (Transparency_analysis_FINAL_V2).
#
# Before running:
# 1. Run the main script to the end. It saves transparency_final_data.rds.
# 2. Set working directory to source file location (same folder as the .rds file).
# 3. Run this script.
#
# If you change anything in the main script or in overrides.xlsx,
# run the main script again first, so the figures are up to date.

# Output:
#   results_table.docx                 detailed results table (Part 1)
#   figure1_compliance_over_time.png   Part 2
#   figure2_levels_over_time.png       Part 2


#install.packages("ggplot2")
library(dplyr)
library(flextable)   # Word table
library(officer)     # borders in the Word table
library(ggplot2)     # figures


df <- readRDS("Transparency analysis_FINAL_12_2026.rds")

nrow(df)       # should match data from transp.analysis.

# Percentages: one decimal, but two decimals for values between 0 and 0.1,
# so a small count (e.g. 1 of 2253 = 0.04%) is not shown as 0.0.
# Zero is shown as "0".
fmt_pct <- function(p) {
  ifelse(p == 0,              "0",
         ifelse(round(p, 1) >= 10,   sprintf("%.0f", p),
                ifelse(round(p, 2) >= 1,    sprintf("%.1f", p),
                       sprintf("%.2f", p))))
}

pct_label <- function(n, total = nrow(df)) {
  fmt_pct(n / total * 100)
}

#==================================================================================================
# PART 1. DETAILED RESULTS TABLE
#--------------------------------------------------------------------------------------------------
# One table with all five domains, following the reference table:
#   Domain row  = all compliant articles (Level 1 + Level 2)
#   Level rows  = Level 1 and Level 2 apart
#   Indented    = the categories inside each level
# All percentages are of all articles (nrow(df)).
#--------------------------------------------------------------------------------------------------
add_row <- function(label, n, type) {
  tibble(Domain = label, n = n, `%` = pct_label(n), type = type)
}

table_results <- bind_rows(
  add_row("Protocol",                                          sum(df$protocol_level >= 1), "domain"),
  add_row("Level 0: No protocol available",                    sum(df$protocol_level == 0), "level"),
  add_row("Level 1: Available upon request to authors",        sum(df$protocol_level == 1), "level"),
  add_row("Level 2",                                           sum(df$protocol_level == 2), "level"),
  add_row("Available through pre-registration or appendix",    sum(df$protocol_cat == 3),   "category"),
  add_row("Available via structured template",                 sum(df$protocol_cat == 4),   "category"),
  
  add_row("Pre-registration",                                  sum(df$prereg_level >= 1),   "domain"),
  add_row("Level 0: Not pre-registered",                       sum(df$prereg_level == 0),   "level"),
  add_row("Level 1: Registered, no registry ID or link",       sum(df$prereg_level == 1),   "level"),
  add_row("Level 2: Registered with registry ID or link",      sum(df$prereg_level == 2),   "level"),
  
  add_row("Data sharing",                                      sum(df$data_level >= 1),     "domain"),
  add_row("Level 0",                                           sum(df$data_level == 0),     "level"),
  add_row("No mention of data availability",                   sum(df$data_cat == 1),       "category"),
  add_row("Not available, with reason given",                  sum(df$data_cat == 2),       "category"),
  add_row("Level 1",                                           sum(df$data_level == 1),     "level"),
  add_row("Upon request to authors",                           sum(df$data_cat == 3),       "category"),
  add_row("Upon request to third party",                       sum(df$data_cat == 4),       "category"),
  add_row("Level 2",                                           sum(df$data_level == 2),     "level"),
  add_row("Publicly available",                                sum(df$data_cat == 5),       "category"),
  add_row("Conditional access with instructions",              sum(df$data_cat == 6),       "category"),
  add_row("Available in supplementary/in-article data",        sum(df$data_cat == 7),       "category"),
  
  add_row("Code sharing",                                      sum(df$code_level >= 1),     "domain"),
  add_row("Level 0: No code available",                        sum(df$code_level == 0),     "level"),
  add_row("Level 1: Available upon request to authors",        sum(df$code_level == 1),     "level"),
  add_row("Level 2: Available in repository or supplement",    sum(df$code_level == 2),     "level"),
  
  add_row("Reporting checklist",                               sum(df$reporting_level >= 1), "domain"),
  add_row("Level 0: No checklist stated",                      sum(df$reporting_level == 0),"level"),
  add_row("Level 1: Checklist stated",                         sum(df$reporting_level == 1), "level"),
  add_row("Level 2: Checklist stated and provided",            sum(df$reporting_level == 2), "level")
)

# Check: the categories add up to their Level row, and Level 0 + 1 + 2 = all articles
stopifnot(
  with(df, sum(data_cat %in% 1:2) == sum(data_level == 0)),
  with(df, sum(data_cat %in% 3:4) == sum(data_level == 1)),
  with(df, sum(data_cat %in% 5:7) == sum(data_level == 2)),
  with(df, sum(protocol_cat %in% 3:4) == sum(protocol_level == 2)),
  # Level 0 + Level 1 + Level 2 = all articles, in every domain
  all(sapply(df[c("protocol_level", "prereg_level", "data_level", "code_level", "reporting_level")],
             function(x) sum(x %in% 0:2) == nrow(df)))
)
print(table_results %>% select(-type), n = Inf)

# Word layout: domain rows bold, level rows indented once, categories indented twice
results_ft <- flextable(table_results, col_keys = c("Domain", "n", "%")) %>%
  align(j = c("n", "%"), align = "right", part = "all") %>%
  bold(i = ~ type == "domain") %>%
  padding(i = ~ type == "level",    j = "Domain", padding.left = 15) %>%
  padding(i = ~ type == "category", j = "Domain", padding.left = 30) %>%
  width(j = c("Domain", "n", "%"), width = c(4, 1, 1)) %>%
  hline_top(border = fp_border(width = 1), part = "all") %>%
  hline_bottom(border = fp_border(width = 1)) %>%
  hline(i = ~ type == "domain", border = fp_border(width = 0.5)) %>%
  add_footer_lines(paste0("Percentages are of all articles (N = ", format(nrow(df), big.mark = ","),
                          "). Bold rows show transparent articles (Level 1 + Level 2). ",
                          "Level 0 = not transparent; Level 1 and Level 2 = transparent (reference table)."))

#==================================================================================================
# PART 2. CHANGE OVER TIME
#--------------------------------------------------------------------------------------------------
# All periods are 5 years, regardless of the number of articles in them.
# Note: 1996-2000 has few articles, so its percentages are less stable.
# Note: 2026 is shown on its own and labelled as preliminary findings, because it is a
#       partial year (articles published so far) and the start of the next period (2026-2030).
# Percentages are of all articles IN THAT PERIOD (not of all articles).
#--------------------------------------------------------------------------------------------------

#--- 2.1 Make the periods ------------------------------------------
df <- df %>%
  mutate(
    year_num = as.integer(year),
    period   = cut(year_num,
                   breaks = c(-Inf, 2000, 2005, 2010, 2015, 2020, 2025, Inf),
                   labels = c("1996-2000", "2001-2005", "2006-2010", "2011-2015",
                              "2016-2020", "2021-2025", "2026 (preliminary)"))
  )
stopifnot(!anyNA(df$period))   # every article must have a period
table(df$period)               # number of articles per period

#========================================================================
#Table: n (%) transparent per domain and period
# A domain counts if the article reaches Level 1 or Level 2.
#------------------------------------------------------------------------------------
n_pct <- function(x) paste0(sum(x), " (", fmt_pct(mean(x) * 100), ")")

table_time <- df %>%
  group_by(Period = period) %>%
  summarise(
    `Articles (n)`        = n(),
    Protocol              = n_pct(protocol_level  >= 1),
    `Pre-registration`    = n_pct(prereg_level    >= 1),
    `Data sharing`        = n_pct(data_level      >= 1),
    `Code sharing`        = n_pct(code_level      >= 1),
    `Reporting checklist` = n_pct(reporting_level >= 1),
    `At least one domain` = n_pct(domains_fulfilled >= 1)
  )
print(table_time, width = Inf)

time_ft <- flextable(table_time) %>%
  autofit() %>%
  hline_top(border = fp_border(width = 1), part = "all") %>%
  hline_bottom(border = fp_border(width = 1)) %>%
  add_footer_lines("Values are n (%) of articles in each period that reach Level 1 or Level 2. 2026 shows preliminary findings (partial year).")

#Table: Level 1 and Level 2 apart, per domain and period ----
table_time_levels <- df %>%
  group_by(Period = period) %>%
  summarise(
    `Articles (n)`              = n(),
    `At least one domain`       = n_pct(domains_fulfilled >= 1),
    `Protocol L1`               = n_pct(protocol_level  == 1),
    `Protocol L2`               = n_pct(protocol_level  == 2),
    `Pre-registration L1`       = n_pct(prereg_level    == 1),
    `Pre-registration L2`       = n_pct(prereg_level    == 2),
    `Data sharing L1`           = n_pct(data_level      == 1),
    `Data sharing L2`           = n_pct(data_level      == 2),
    `Code sharing L1`           = n_pct(code_level      == 1),
    `Code sharing L2`           = n_pct(code_level      == 2),
    `Reporting checklist L1`    = n_pct(reporting_level == 1),
    `Reporting checklist L2`    = n_pct(reporting_level == 2)
  )

# Turned on its side (domains as rows, periods as columns), so it fits on a page
time_levels_long <- data.frame(Domain = names(table_time_levels)[-1],
                               t(as.matrix(table_time_levels[, -1])),
                               check.names = FALSE, row.names = NULL)
names(time_levels_long)[-1] <- as.character(table_time_levels$Period)

time_levels_ft <- flextable(time_levels_long) %>%
  autofit() %>%
  hline_top(border = fp_border(width = 1), part = "all") %>%
  hline_bottom(border = fp_border(width = 1)) %>%
  add_footer_lines("Values are n (%) of articles in each period. At least one domain = Level 1 or Level 2 in one or more domains. L1 = Level 1, L2 = Level 2 (Table 1). 2026 shows preliminary findings (partial year).")

#Save all tables to Word -----------------------------------
save_as_docx(
  "Results"                     = results_ft,
  "Change over time"            = time_ft,
  "Change over time, by level"  = time_levels_ft,
  path = "results_table.docx"
)

#===============================================================
#FIGURES
#===============================================================
#=================================================================
#% of articles transparent (Level 1 or 2) per domain over time
#-----------------------------------------------------------------
# Percentages are of all articles in each period. 2026 shows preliminary findings (partial year).
#=================================================================
plot_data <- bind_rows(
  df %>% group_by(period) %>% summarise(pct = mean(protocol_level  >= 1) * 100) %>% mutate(Domain = "Protocol"),
  df %>% group_by(period) %>% summarise(pct = mean(prereg_level    >= 1) * 100) %>% mutate(Domain = "Pre-registration"),
  df %>% group_by(period) %>% summarise(pct = mean(data_level      >= 1) * 100) %>% mutate(Domain = "Data sharing"),
  df %>% group_by(period) %>% summarise(pct = mean(code_level      >= 1) * 100) %>% mutate(Domain = "Code sharing"),
  df %>% group_by(period) %>% summarise(pct = mean(reporting_level >= 1) * 100) %>% mutate(Domain = "Reporting checklist")
) %>%
  
  # order of the legend: the same order as in the tables (otherwise ggplot sorts alphabetically)
  mutate(Domain = factor(Domain, levels = c("Protocol", "Pre-registration", "Data sharing",
                                            "Code sharing", "Reporting checklist")))

fig_time <- ggplot(plot_data, aes(x = period, y = pct, colour = Domain, group = Domain)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2) +
  
  # put "(preliminary)" on its own line under 2026, so the axis labels do not overlap
  
  scale_x_discrete(labels = function(x) sub(" (preliminary)", "\n(preliminary)", x, fixed = TRUE)) +
  labs(x = "Publication period", y = "Transparent papers (%)", colour = NULL,
       caption = "2026 shows preliminary findings (partial year).") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")
print(fig_time)

ggsave("figure1_transparency_over_time.png", fig_time, width = 7, height = 4.5, dpi = 300)
