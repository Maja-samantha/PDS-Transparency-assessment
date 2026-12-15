#Load packages and data:
#==============================================
library(readxl)
library(tidyverse)
library(writexl)
library(openxlsx)

file <- "PDS_eligibility_screening_samples_data.xlsx"


# Proportion with Wilson 95% confidence interval, as text: "92.0% (85.0 to 95.9)"
ci <- function(x, n) {
  if (n == 0) return(NA_character_)
  
  int <- suppressWarnings(prop.test(x, n, correct = FALSE)$conf.int)
  
  sprintf("%.1f%% (%.1f to %.1f)", 100 * x / n, 100 * int[1], 100 * int[2])
}


#The below function summarizes one sheet, allowing us to write the analysis first, and chose 
# which sheets in excel-doc. we want analyzed.This was recommended by Claude as a new coder, and actually
# a good idea, that saves times. you live and you learn.

#sheet = name of the sheet
# Prompt  = the name in the results table
# n_screened = how many papers were screened in the sample
# only_errors = If the sheet holds only disagreements, like E1.


summarise_sheet <- function(sheet, prompt, n_screened = NA, only_errors = FALSE, stratified = FALSE) {
  
  d <- read_excel(file, sheet = sheet)
  if (is.na(n_screened)) {
    n_screened <- nrow(d)
  }
  
  m <- d$`silvis choice (I=1/E=0)`     # model's decision
  r <- d$`reviewers choice (I=1/E=0)`  # reviewer's decision
  
  false_include <- sum(m == 1 & r == 0)
  false_exclude <- sum(m == 0 & r == 1)
  
  result <- tibble(
    prompt          = prompt,
    n_screened      = n_screened,
    false_include   = false_include,
    false_exclude   = false_exclude,
    agreement       = ci(n_screened - false_include - false_exclude, n_screened),
    false_inclusion = ci(false_include, n_screened),
    false_exclusion = ci(false_exclude, n_screened),
    ppv             = ci(sum(m == 1 & r == 1), sum(m == 1)),
    npv             = ci(sum(m == 0 & r == 0), sum(m == 0))
  )    

  # If only the errors were recorded, PPV and NPV cannot be calculated
  if (only_errors) {
    result$ppv             <- NA
    result$npv             <- NA
  }
  #E3_val calucations on inclusion and exclusions percentages should not be calucalted from 200, but from n_included and excluded.
  if (stratified) {
    result$false_inclusion <- ci(false_include, sum(m == 1))
    result$false_exclusion <- ci(false_exclude, sum(m == 0))
  }
  result

}

# Now we want the function above to be run on each sample.
# NOTE! E3 is stratified, for inclusions and exclusions to be calulcated not from 200, but from the amount inlcuded/excluded.:
results <- bind_rows(
  summarise_sheet("P1",                       "P1", n_screened = 104, only_errors = TRUE),
  summarise_sheet("P2",                       "P2", n_screened = 500, only_errors = TRUE),
  summarise_sheet("E1_100 sample",            "E1", n_screened = 100, only_errors = TRUE),
  summarise_sheet("E2_100 sample",            "E2"),
  summarise_sheet("E3_validation",            "E3_val", stratified = TRUE),  
  summarise_sheet("E3_100 conflic.previous.", "E3_conflict"),
  summarise_sheet("E3_prev. scr. by me",      "E3_prev")
)
results

#Error list
error_list <- bind_rows(
  P1          = read_excel(file, sheet = "P1"),
  P2          = read_excel(file, sheet = "P2"),
  E1          = read_excel(file, sheet = "E1_100 sample"),
  E2          = read_excel(file, sheet = "E2_100 sample"),
  E3_val      = read_excel(file, sheet = "E3_validation"),
  E3_conflict = read_excel(file, sheet = "E3_100 conflic.previous."),
  E3_prev     = read_excel(file, sheet = "E3_prev. scr. by me"),
  .id = "prompt"
  ) |>
  filter(`silvis choice (I=1/E=0)` != `reviewers choice (I=1/E=0)`) |>
  mutate(error_type = if_else(`silvis choice (I=1/E=0)` == 1, "false_include", "false_exclude"))

error_list

#------------------------------------
#FIGURE SECTION
#------------------------------------

#------------------------------------------------------------------------------
# FIGURE
#------------------------------------------------------------------------------
# Uses the results table above, so the figure always matches it.
# E3_conflict and E3_prev are left out because they are not random samples.

plot_data <- results |>
  filter(prompt %in% c("P1", "P2", "E1", "E2", "E3_val")) |>
  select(prompt, agreement) |>
  
  # split "92.0% (85.0 to 95.9)" into three numbers
  
  extract(agreement, into = c("est", "lower", "upper"),
          regex = "([0-9.]+)% \\(([0-9.]+) to ([0-9.]+)\\)", convert = TRUE) |>
  mutate(phase  = if_else(prompt %in% c("P1", "P2"), "Pilot", "Refinement"),
         
         phase  = factor(phase, levels = c("Pilot", "Refinement")),
         
         # x-axis order: P1 and P2 first, not alphabetical
         
         prompt = factor(prompt, levels = c("P1", "P2", "E1", "E2", "E3_val")))

# Very light grey background, in the Pilot panel only.
pilot_background <- data.frame(phase = factor("Pilot", levels = c("Pilot", "Refinement")))

# agreement per prompt, pilot and refinement as two panels

figure <- ggplot(plot_data, aes(x = prompt, y = est, ymin = lower, ymax = upper)) +
  
  scale_x_discrete() +   # must come before the background, so R knows the x-axis holds names
  geom_rect(data = pilot_background, inherit.aes = FALSE,
            aes(xmin = 0.5, xmax = 2.5, ymin = -Inf, ymax = Inf), fill = "grey50", alpha = 0.06) +   # alpha: see-through
  geom_errorbar(width = 0.12) +
  geom_point(size = 2.5) +
  geom_text(aes(label = sprintf("%.0f%%", est)), nudge_x = 0.28, size = 3) +
  facet_grid(. ~ phase, scales = "free_x", space = "free_x") +
  scale_y_continuous(limits = c(75, 100)) +
  labs(x = NULL, y = "Agreement, % (95% CI)") +
  theme_minimal(base_size = 10) +
  theme(panel.grid.minor   = element_blank(),
        panel.grid.major.x = element_blank(),
        strip.text         = element_text(face = "bold"))

figure

ggsave("eligibility_figure_v5.pdf", figure, width = 12, height = 9, units = "cm")              # for the paper
ggsave("eligibility_figure_v5.png", figure, width = 12, height = 9, units = "cm", dpi = 300)   # for Excel

#Saving results, error list, and figure in one excel file.
# an empty excel file in made:
excel_file <- createWorkbook()

#we add a sheet called results for the results table
addWorksheet(excel_file, "results")
writeData(excel_file, "results", results)

#we add a sheet called error list
addWorksheet(excel_file, "error_list")
writeData(excel_file, "error_list", error_list)

#lastly, a sheet for the figure:
addWorksheet(excel_file, "figure")
insertImage(excel_file, "figure", "eligibility_figure_v5.png", width = 12, height = 9, units = "cm")

#Save the Excel file to the working folder. It replaces the old version.
saveWorkbook(excel_file, "eligibility_results_v5.xlsx", overwrite = TRUE)