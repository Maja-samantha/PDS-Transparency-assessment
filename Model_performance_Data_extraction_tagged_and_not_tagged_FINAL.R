#This is the new version of measuring the model performance, from going through all tagged papers
#as well as a sample of 200 random papers that were not tagged.
#NOTE! The random sample of not-tagged papers is used to scale up.

#Model performance is measured through: ppv, npv, sensitivity and specificity.
#Install packages if not already (remove the # the first time).

#install.packages("readxl")
#install.packages("dplyr")

library(readxl)
library(dplyr)

#__________________________________________________________________________________
#SETTINGS --> CHANGE FOR EACH MODEL VERSION!!!
#File name and the names of three sheets:
#  raw_sheet:      one row per paper assessed by Silvi (the raw export)
#  tagged_sheet:   the reviewed tags (silvi_ and reviewer_ columns)
#  untagged_sheet: the random sample of untagged papers (reviewer_ columns)

file <- "export_all Data_V.2.xlsx"
raw_sheet      <- "Raw_data_V2.1"
tagged_sheet   <- "All tags for analysis_V2.1"
untagged_sheet <- "200 not tagged, excl. 2026_V2"
v21_sheet      <- "All tags for analysis_V2.1"   #V2.1 tags, needed because the sample was drawn from V2.1

#__________________________________________________________________________________

raw      <- read_excel(file, sheet = raw_sheet)

tagged   <- read_excel(file, sheet = tagged_sheet)
untagged <- read_excel(file, sheet = untagged_sheet)   #1 = Silvi missed it

v21      <- read_excel(file, sheet = v21_sheet)

#Drop sample papers that V2.2 tags. They are counted through the tag sheet.

untagged <- untagged %>% filter(!DOI %in% tagged$DOI[rowSums(tagged[, grepl("^silvi_", names(tagged))] == 1, na.rm = TRUE) > 0])


#check tags/data.
#_______________________________________________________________________________________________
#Stop if any cell is not 0, 1 or empty in the tagged papers, or not 0 or 1 in the random sample.
stopifnot(all(unlist(tagged[, grepl("^silvi_|^reviewer_", names(tagged))]) %in% c(0, 1, NA)))
stopifnot(all(unlist(untagged[, grepl("^reviewer_", names(untagged))]) %in% c(0, 1)))

#Number of papers assessed by Silvi: one row per paper in the raw sheet.
n_assessed <- nrow(raw)

#Number of papers with at least one tag. A paper with several tags counts once.
silvi_cols <- tagged[, grepl("^silvi_", names(tagged))]
n_tagged   <- sum(rowSums(silvi_cols == 1, na.rm = TRUE) > 0)

#The random sample was drawn from papers with no tag in any domain.
#Count those papers. They are the papers the sample stands for.
#The sample stands for papers that neither V2.1 nor V2.2 tagged.
v21_tagged <- v21$DOI[rowSums(v21[, grepl("^silvi_", names(v21))] == 1, na.rm = TRUE) > 0]
v22_tagged <- tagged$DOI[rowSums(silvi_cols == 1, na.rm = TRUE) > 0]
n_untagged <- n_assessed - length(union(v21_tagged, v22_tagged))

stopifnot(n_untagged > 0)

#Each paper in the untagged sample stands for this many untagged papers.
weight <- n_untagged / nrow(untagged)


#Some definition for confidence intervals and how we want the results printed.
#Wilson 95% confidence interval for x out of n. Gives NA instead of an error if n is 0.
ci <- function(x, n) {
  if (is.na(n) || n == 0) return(c(NA, NA))
  suppressWarnings(prop.test(x, n, correct = FALSE))$conf.int
}

#Write a proportion in percent as "estimate (low to high)":
fmt <- function(est, ci) sprintf("%.1f (%.1f to %.1f)", 100 * est, 100 * ci[1], 100 * ci[2])

#__________________________________________________________________________________

#Counts for one domain. 'short' is the end of the column names, for example "code".
domain_row <- function(domain, short) {
  s_col <- paste0("silvi_", short)
  r_col <- paste0("reviewer_", short)

  #Skip the domain if its columns are not in both sheets (for example data sharing in version 1).
  if (!all(c(s_col, r_col) %in% names(tagged)) || !(r_col %in% names(untagged))) {
    message("Skipped ", domain, ": columns not found in both sheets.")
    return(NULL)
  }

  silvi    <- tagged[[s_col]]
  reviewer <- tagged[[r_col]]
  sample   <- untagged[[r_col]]

  tp <- sum(silvi == 1 & reviewer == 1, na.rm = TRUE)
  fp <- sum(silvi == 1 & reviewer == 0, na.rm = TRUE)
  tn <- sum(sample == 0)
  fn <- sum(sample == 1)

 ## Because are using two different versions of prompts, V2.1 and V2.2, we must be aware of papers
 # tagged by one prompt, and not the other. 
#________________________________________________________________________
 
stopifnot(tp + fp == sum(silvi == 1, na.rm = TRUE))   #every tag has a review
  
#Known misses: V2.1 tagged it, the reviewer confirmed it, but V2.2 did not tag it.

fn_known <- sum(v21[[s_col]] == 1 & v21[[r_col]] == 1 &
                    !v21$DOI %in% tagged$DOI[silvi %in% 1], na.rm = TRUE)
   
   
   
   
  #Sample counts scaled up to ALL untagged papers. We still must consider the known misses, fn.
  tn_est <- tn * weight
  fn_est <- fn * weight + fn_known
  
  
  #CIs for sensitivity and specificity come from the CI of fn and fp.
  #rev() swaps the limits: more missed papers means lower sensitivity.
  
  fn_range <- ci(fn, tn + fn) * n_untagged + fn_known
  fp_share <- ci(fp, round(tn_est + fp))

  tibble(Domain = domain, Tags = tp + fp, tp = tp, fp = fp, tn = tn, fn = fn, fn_known = fn_known,
         
         tn_est = round(tn_est, 1), fn_est = round(fn_est, 1),
         Sensitivity = fmt(tp / (tp + fn_est),     rev(tp / (tp + fn_range))),
         Specificity = fmt(tn_est / (tn_est + fp), rev(1 - fp_share)),
         ppv         = fmt(tp / (tp + fp),         ci(tp, tp + fp)),
         npv         = fmt(tn / (tn + fn),         ci(tn, tn + fn)))
}

protocol      <- domain_row("Protocol",            "protocol")
prereg        <- domain_row("Pre-registration",    "prereg")
data_sharing  <- domain_row("Data sharing",        "data")
code_sharing  <- domain_row("Code sharing",        "code")
checklist     <- domain_row("Reporting checklist", "checklist")

#All domains: PPV and sensitivity. Specificity and NPV are left out, because pooled they say little.
#Skipped domains are left out automatically.
domains <- bind_rows(protocol, prereg, data_sharing, code_sharing, checklist)

tp_all <- sum(domains$tp)
fp_all <- sum(domains$fp)
fn_all <- sum(domains$fn)
tn_all <- sum(domains$tn)
k      <- nrow(domains)            #number of domains included

#Missed papers scaled up: each sample paper counts once per domain.
fn_est_all   <- fn_all * weight + sum(domains$fn_known)
fn_range_all <- ci(fn_all, tn_all + fn_all) * n_untagged * k + sum(domains$fn_known)

all_domains <- tibble(Domain = "All domains",
                      Tags = tp_all + fp_all, tp = tp_all, fp = fp_all, fn = fn_all,
                      fn_est = round(fn_est_all, 1),
                      Sensitivity = fmt(tp_all / (tp_all + fn_est_all), rev(tp_all / (tp_all + fn_range_all))),
                      ppv         = fmt(tp_all / (tp_all + fp_all),     ci(tp_all, tp_all + fp_all)))

#bind_rows leaves cells empty where a row has no value.
results <- bind_rows(domains, all_domains)
print(results)
write.csv(results, "performance_table2.csv", row.names = FALSE, na = "", fileEncoding = "UTF-8")
