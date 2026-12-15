# This script is to make the figures that presents the results from the different prompt version.
# All data is based off of Performance results, from "Model_performance_Data_extraction_tagged_and_not_tagged_v1_kopi_v2.1"

#There are two figures.
#Figure 1: PPV with 95% CI presented.
#Figure 2: number of tags reviewed, correct/incorrect.

library(dplyr)
library(tidyr)
library(ggplot2)

folder <- "C:/Users/majas/OneDrive - Syddansk Universitet/SDU/Prægraduat og speciale 2026/Model and journals/PDS and model/Automation/Data analysis of model performance/Performance tables figures from analyses"
#Read the three result tables. They are saved with ";" between columns.
results <- bind_rows(
  read.csv("performance_table_V1.csv",   sep = ";") %>% mutate(prompt = "V1"),
  read.csv("performance_table_V2.1.csv", sep = ";") %>% mutate(prompt = "V2.1"),
  read.csv("performance_table_V2.2.csv", sep = ";") %>% mutate(prompt = "V2.2")
)

#Keep the five domains, in this order.
domains <- c("Protocol", "Pre-registration", "Data sharing", "Code sharing", "Reporting checklist")

results <- results %>%
  filter(Domain %in% domains) %>%
  mutate(Domain = factor(Domain, levels = domains)) %>%
  
  #Split "97.7 (93.5 to 99.2)" into three numbers.
  extract(ppv, into = c("est", "low", "high"),
          regex = "([0-9.]+) \\(([0-9.]+) to ([0-9.]+)\\)", convert = TRUE)



#Rounding rule for numbers shown in the figure:
#10 and above: no decimals. 1 to under 10: one decimal. Below 1: two decimals.
#Rounds half up (12.5 becomes 13). R's own round() and sprintf() round half to even (12.5 becomes 12).
round_half_up <- function(x, digits) floor(x * 10^digits + 0.5) / 10^digits

fmt_num <- function(x) {
  digits <- ifelse(x >= 10, 0, ifelse(x >= 1, 1, 2))
  #Values just under 10 that round up to 10 get no decimals.
  digits <- ifelse(digits == 1 & round_half_up(x, 1) >= 10, 0, digits)
  mapply(function(v, d) formatC(round_half_up(v, d), format = "f", digits = d), x, digits)
}



#FIGURE 1: PPV with 95% CI. Dashed line = 95% target.
fig1 <- ggplot(results, aes(x = prompt, y = est)) +
  geom_hline(yintercept = 95, linetype = "dashed", colour = "grey65", linewidth = 0.4) +
  
  #Label for the dashed line, in the first panel only.
  geom_text(data = data.frame(Domain = factor("Protocol", levels = domains), prompt = "V1"),
            aes(x = prompt, y = 95, label = "95%"), inherit.aes = FALSE,
            nudge_x = -0.45, hjust = 0, vjust = -0.5, size = 2.5, colour = "grey40") +
  
  #A thin line linking the prompt versions, better showing change
  geom_line(aes(group = Domain), colour = "grey75", linewidth = 0.4) +
  geom_linerange(aes(ymin = low, ymax = high), linewidth = 0.5) +
  geom_point(shape = 21, fill = "white", size = 2.4, stroke = 0.6) +
  
  
  #PPV written to the right of each point, with one decimal (as in the table), with a white box background for visual clarity.
  geom_label(aes(label = fmt_num(est)), nudge_x = 0.2, hjust = 0, size = 2.5,
             fill = "white", label.size = 0, label.padding = unit(0.08, "lines")) +
  
  #Removes the empty V2.2 slots
  facet_grid(~ Domain, scales = "free_x", space = "free_x") +
  
  
  #Extra room on the right so the last label in each panel is not cut off.
  scale_x_discrete(expand = expansion(add = c(0.5, 0.8))) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 25), expand = expansion(add = c(2, 4))) +
  labs(x = "Prompt version", y = "PPV, % (95% CI)") +
  
  #No gridlines that show nothing, spacing and such.
  
  theme_bw(base_size = 9) +
  theme(
    panel.grid.minor   = element_blank(),
    panel.grid.major.x = element_blank(),
    strip.background   = element_rect(fill = "grey92", colour = "grey60"),
    strip.text         = element_text(size = 8.5),
    axis.title.x       = element_text(margin = margin(t = 4)),
    panel.spacing      = unit(4, "mm")
  )


fig1
ggsave(file.path(folder, "figure1_ppv.png"), fig1, width = 180, height = 75, units = "mm", dpi = 300)

#FIGURE 2: tags reviewed, correct and incorrect.
bars <- results %>%
  select(prompt, Domain, Correct = tp, Incorrect = fp) %>%
  pivot_longer(c(Correct, Incorrect), names_to = "Tag", values_to = "n") %>%
  mutate(Tag = factor(Tag, levels = c("Incorrect", "Correct")))   #correct tags at the bottom

fig2 <- ggplot(bars, aes(x = prompt, y = n)) +
  geom_col(aes(fill = Tag), width = 0.6) +
  
  #Number of correct tags: white, in the middle of the dark part of the bar.
  
  geom_text(data = results, aes(y = tp / 2, label = tp), colour = "white", size = 2.1) +
  
  #Number of incorrect tags: just above the bar.
  geom_text(data = results, aes(y = tp + fp, label = fp), vjust = -0.4, size = 2.1) +
  scale_fill_manual(values = c(Correct = "grey25", Incorrect = "grey75"), name = NULL) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +   #bars start at 0, room for the numbers
  facet_wrap(~ Domain, nrow = 1) +
  
  labs(x = NULL, y = "Number of tags reviewed") +
  
  theme_bw(base_size = 9) +
  theme(legend.position = "top")

fig2
ggsave(file.path(folder, "figure2_tags.png"), fig2, width = 180, height = 80, units = "mm", dpi = 300)
