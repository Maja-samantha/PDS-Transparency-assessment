# Transparency assessment
#===============================================================
# Articles have been screened, and data has been extracted across all papers in PDS:
#
#     protocol, pre-registration, data sharing, code sharing and reporting checklist.
#
# Before a new dataset is run, remember the following;´:
# 1.Run libraries.
#
# 2.Set working directory to source file location.
#
# 3.Check column names in dataset in excel, matches those in the code>> (run names(df) to check)
#
# 4.Check nrow() and ncol(), which confirms the file loaded correctly.
#
# 5.Now the first part of the script can be run, where the CHECKPOINT is also run, but not the counts below it.
#
# 6. CHECKPOINT
#
# 7. Counts
#===============================================================
#Install and load packages
#---------------------------------
#install.packages("readxl")    # reads Excel (.xlsx) files into R
#install.packages("dplyr")     # tools for manipulating and transforming data
#install.packages("stringr")   # tools for working with text
#install.packages("gt")        # makes clean, publication-ready tables
#install.packages("flextable") # makes tables you can copy into Word
#install.packages("officer")   # borders in the Word tables
#install.packages("writexl")   # writes cells_to_decide.xlsx

#
library(readxl)      #so it can read .xlsx files
library(dplyr)       #data manipulation
library(stringr)     #tools for working with text
library(gt)          #makes clean tables
library(flextable)   #makes tables you can copy into word
library(officer)     #Border formatting for word export
library(writexl)     #writes cells_to_decide.xlsx

getwd()   #to confirm the Working Directory is to the correct file location.


# Import data -- Make sure to write the file name, and that it is the same folder.


input_file  <- "export_all Data_V.2.xlsx"
output_file <- paste0("all_tables_", tools::file_path_sans_ext(input_file), ".docx")

# Protocol, data sharing and reporting checklist come from V2.1.
# Pre-registration and code sharing come from V2.2.
# The two sheets are in different row order, so they are joined on DOI.
v21 <- read_excel(input_file, sheet = "Raw_data_V2.1")
v22 <- read_excel(input_file, sheet = "Raw_data_V2.2")

df <- v21 %>%
  select(DOI, Year, Authors, Title,
         Protocol              = `Protocol (new)`,
         `Data sharing`        = `Data sharing (new)`,
         `Reporting checklist` = `Reporting checklist (new)`) %>%
  left_join(v22 %>% select(DOI,
                           `Pre-registration` = `Pre-registration (third)`,
                           `Code sharing`     = `Code sharing (third)`),
            by = "DOI")

# Check: one row per article, no articles lost
stopifnot(nrow(df) == nrow(v21), !anyDuplicated(df$DOI))

# Quick check: expect 2253 rows and 9 columns.

glimpse(df)
nrow(df)
ncol(df)

#=======================================================================
# Clean column names
#------------------------------
# We want to remove space from column names so they are easier to work with in R

df <- df %>%
  rename(
    doi = DOI,
    year = Year,
    authors = Authors,
    title = Title, 
    protocol = Protocol, 
    preregistration = `Pre-registration`,
    data_sharing = `Data sharing`,
    code_sharing = `Code sharing`,
    reporting = `Reporting checklist`
  )

# Fix hyphenation artifacts from PDF text extraction (e.g. "corre- sponding" -> "corresponding")
# Must run before any lowercasing or pattern matching below.
df <- df %>%
  mutate(across(
    c(protocol, preregistration, data_sharing, code_sharing, reporting),
    ~ str_replace_all(., "([a-z])-\\s+([a-z])", "\\1\\2")
  ))

# We confirm the new names by running the below code

names(df)

#=================================================================================================
# Domain: PROTOCOL
# --------------------------
# 1 = No protocol available (blank)
# 2 = Protocol available upon request to authors
# 3 = Protocol publicly available through pre-registration, appendix or similar
# 4 = Protocol available and created using a structured template (e.g. HARPER)
# Remember! R reads line of code top to bottom, and stop at first match, so the order is important.
#--------------------------------------------------------------------------------------------------

df <- df %>%
  mutate(
    proto_lower=str_to_lower(protocol),
    
    protocol_cat = case_when(
      #CATEGORY 4 Available and using a structured template
      str_detect(proto_lower, "harper|structured template") ~ 4,
      
      #CATEGORY 2 Available upon request to authors (Before 3)
      str_detect(proto_lower, "request|@") ~ 2,
      
      #CATEGORY 3 Available through pre-registration, appendix or link
      str_detect(proto_lower, "clinicaltrials|available online|eu ?pas|encepp|isrctn|osf|open ?science|sentinel|published|regist|https?|appendix|supplementary|publicly available protocol|of the protocol|described in detail in the study protocol") ~ 3,    
      
      #CATEGORY 1 No protocol (blank fields)
      is.na(protocol) ~ 1
      
      
      )
    )

  #Quick count, using the numbers, not the named categories (run to check how many in each category):

  table(df$protocol_cat)
  
  #We want readable labels:
  
  df <- df %>%
    mutate(
      protocol_cat_f=factor(
        protocol_cat,
        levels = 1:4,
        labels = c(
          "No protocol available",
          "Available upon request to authors",
          "Available (pre-registration, appendix, or similar)",
          "Available via structured template"
        )
      )
    )
  table(df$protocol_cat_f)
#=================================================================================================
# Domain: PRE-REGISTRATION
#----------------------------
# Categories:
# 1 = No pre-registration (blank columns)
# 2 = Pre-registered (at a named registry with identifier or link)
# All the pre-registered entries have a registry name as identifier, so coding is straight forward-
#---------------------------------------------------------------------------------------------------------------------------------------------------------------
  # The below counts how many where preregistered vs not (see the lines after, which count how many in each registry)

df <- df %>%
    mutate(
      prereg_cat = case_when(
        is.na(preregistration) ~1, #no pre-registration
        TRUE                   ~2  #pre-registered at a registry
      ),
      prereg_cat_f = factor(
        prereg_cat,
        levels = 1:2,
        labels = c(
          "No pre-registration",
          "Pre-registered"
        )
      )
    )

table(df$prereg_cat_f)

  #The below counts for each registry-----------------------------------------------------------------------------------------------------------------------------

df <- df %>%
  mutate(
    prereg_lower = str_to_lower(preregistration),
    
    prereg_registry = case_when(
      is.na(preregistration) ~ "None",
      str_detect(prereg_lower, "eu ?pas|encepp|european network of cent") ~ "EU PAS / ENCePP",
      str_detect(prereg_lower, "osf|open ?science|real world evidence registry") ~ "OSF / RWE Registry",
      str_detect(prereg_lower, "nct|clinicaltrials") ~ "ClinicalTrials.gov",
      str_detect(prereg_lower, "isrc-?tn") ~ "ISRCTN",
      str_detect(prereg_lower, "drks|german clinical trials? regist") ~ "German Clinical Trials Register (DRKS)",
      str_detect(prereg_lower, "umin") ~ "UMIN (Japan)",
      str_detect(prereg_lower, "italian medicines agency") ~ "Italian Medicines Agency register",
      str_detect(prereg_lower, "gsk-studyregister|glaxosmithkline trial registry") ~ "GSK study register",
      str_detect(prereg_lower, "\\[\\d+\\]") ~ "Registry in reference list"
    )
  )      

table(df$prereg_registry)



#==========================================================================================
#Domain: Data sharing
#----------------------------
# Categories
# NOTE: categories are aligned with Wang & Pottegård
#
# 1 = No mention of data availability [Level 0]
# 2 = Not available (ethical, legal, or regulatory reason) [Level 0] and Not applicable (no datasets generated) [Level 0]
# 3 = Available upon request to authors [Level 1]
# 4 = Available upon request or application to third party + purchase [Level 1]
# 5 = Publicly available / Open access with direct link [Level 2]
# 6 = Conditional access with detailed instructions [Level 2]
# 7 = Available in supplementary material, appendix or from article [Level 2]
#
# The order of the categories is important, with more specific rules coming before broader ones, to avoid misclassification

df <- df %>%
  mutate(ds_lower = str_to_lower(data_sharing),
         data_cat = case_when(
           
           # Category 7: Supplementary material ---------------------------------------------------
           str_detect(ds_lower, "supplementary material|supplementary information|additional file|available in supplementary|in the supplement|in data s1|in supporting information|presented.*supporting|appendix") ~ 7,
           
           # Category 5: Publicly/openly available with direct link --------------------------------
           str_detect(ds_lower, "zenodo|figshare|doi\\.org|r package|vigiaccess\\.org|openprescribing\\.net|(?<!not )(publicly|openly) available.*http|available for download.*https|available.*at https|available here.*https|cdc\\.gov/ncbddd|available via a public dashboard|included in this published article|available here") ~ 5,
           
           # Category 6: Conditional access with detailed instructions ----------------------------
           str_detect(ds_lower, "request.*http|request.*www|access.*http|access.*www|apply.*http|apply.*www|available.*http|available.*www|request.*@|contact.*@|please make requests.*@|email.*@|@.*request|@.*access|@.*data|data use agreement|license agreement|subject to approval|freely available to researchers with an approved|approval of a proposal|approval.*committee|approval from.*required|prespecified criteria|process for accessing|further information.*visiting|can apply directly|in cooperation with.*agreement|signing an agreement|more information.*http|more information.*www|criteria to access") ~ 6,
           
           # Category 4: Request or application to third party -----------------------------------
           str_detect(ds_lower, "application to the|application to.*authority|access to data can be requested through|request for data can be submitted to|request access to the data|data steward|closely working with.*to make the data|available in esm|as esm|eudravigilance") ~ 4,
           
           str_detect(ds_lower, "with per.?mission of|with the permission of|with permission from|available for purchase|available.*at a cost|available.*under license|available from ibm|for purchase from|data custodian|data holder|data vendor|applying to the relevant|relevant authorit|researchers can apply|researchers can request|researchers may engage|restrictions apply|used under license|public files.*available|available.*public files|github\\.com|directed to the|queries.*directed to|publicly accessible.*database|publicly available.*database|available.*through the.*database|available.*through the.*system|available.*through the.*registry|available.*through the.*website|open data section|isq|cprd|faers|nhats|per.\\s*mission of|optum|iqvia|require a fee|data can be requested from") ~ 4,
           
           # Category 3: Available upon request to authors ----------------------------------------
           str_detect(ds_lower, "upon.*request|on.*request|relevant request|available.*request|request.*available|upon reasonable request|available from the.*author|available from the first author|available from the corresponding|will be considered by the authors|will be made available by the authors|provided upon.*request|available.*formal request|requests.*directed to the corresponding|requests.*directed to the first|on reasonable reques|requested from the.*author") ~ 3,           
           
           # Category 2: Not available for legal reasons or applicable (no datasets generated) -----------------------------------
           # Checked AFTER categories 3-7: a text with a restriction AND a way to get the data is compliant
           # (reference table, Level 1: "Data are available, but restrictions apply").
           str_detect(ds_lower, "not applicable|no new data|no datasets were generated|no data were generated|cprd.*not allow|not available.*ethical|not legally authorized|not authorized|not available.*legal|not available.*restriction|not available.*security|not available.*privacy|not available.*regulation|cannot be shared|not allowed|not permitted|restricted by law|legal restriction|ethical restriction|cannot publicly release|not legally entitled|prevents data sharing|not allow the sharing|no legal rights|legal rights to share|authors are not allowed|cannot.*shared due to|not available for replication|not available for transfer|strictly restricted by the law|individual-level data cannot be shared|privacy and ethical|not publicly available.*privacy|not publicly available.*security|only available for the researchers participating|only.*for the researchers participating|for legal reasons|forbidden by law|do not have the authority to share|not covered by.*ethics|strict confidentiality|protected by agreements with|will not be made public|not (be )?(made )?(publicly |openly |freely )?(available|shared|accessible)|not share|cannot|unable to|prohibit|restricts") ~ 2,           
           
           
           # Category 5, last resort: "publicly available" with no link. Must not follow "not ".
           str_detect(ds_lower, "(?<!not )(publicly|openly) available|open source") ~ 5,
           
           # Category 1: No mention of data availability (blank field) ----------------------------
           is.na(data_sharing) ~ 1
           
         )
  )

# Check results
table(df$data_cat)

#Addition of readable tables

df <- df %>%
  mutate(
    data_cat_f = factor(
      data_cat,
      levels = 1:7,
      labels = c(
        "No mention",
        "Not available with reasoning (ethical/legal/regulatory)",
        "Upon request to authors",
        "Upon request to third party/data holder",
        "Publicly/openly available",
        "Conditional access with detailed instructions",
        "Supplementary/in-article data"
      )
    )
  )
table(df$data_cat_f)


#===============================================================================
# DOMAIN: Code sharing
#-------------------------------------
# Categories:
# 1. not available, blank
# 2. Available upon request
# 3. Available at link to Github, GitLab, OSF, Zenodo etc. 
#----------------------------------------------------------
#
df <- df %>%
  mutate(cs_lower = str_to_lower(code_sharing),
         
         code_cat = case_when(
           # Category 3: Publicly available at link or in appendix
           str_detect(cs_lower, "supplement|data s\\d|table s\\d|github|gitlab|zenodo|figshare|cran|r package|osf\\.io|appendix|supporting information|codes.*presented|can be found|is available at|publicly available|openly available|freely available|electronic supplementary material|\\besm|online resource|included in") ~ 3,          
           
           # Category 2: Available upon request to authors
           str_detect(cs_lower, "request|will be made available|contact|available from|permission from") ~ 2,           
         
           # Category 3, last resort: a link or OSF mention with no request wording
           str_detect(cs_lower, "http|osf") ~ 3,
          
           # Category 1: Not available (blank)
           is.na(code_sharing) ~ 1
           
         )
  )


# Quick count:
table(df$code_cat)

# Add labels:
df <- df %>%
  mutate(
    code_cat_f = factor(
      code_cat,
      levels = 1:3,
      labels = c(
        "No code available",
        "Available upon request to authors",
        "Available in repository or supplement"
      )
    )
  )
table(df$code_cat_f)
#==============================================================================
# DOMAIN: Reporting checklist
#--------------------------------------
# Categories:
# 1. No checklist used
# 2. Checklist used and declared
# 3. Checklist used, declared and provided in appendix
#-------------------------------------------------------------------------
df <- df %>%
  mutate(
    rep_lower = str_to_lower(reporting),
    
    reporting_cat = case_when(
      
      # --- Category 3: Checklist declared AND provided in appendix ---
      str_detect(rep_lower,
                 "appendix|provided|supplement|available|attached|table s\\d|data s\\d|file s\\d|supporting information|included at the end") ~ 3,
      
      # --- Category 2: Checklist declared (any named checklist) ---
      str_detect(rep_lower,
                 "strobe|strengthening the reporting of observational|record|tripod|consort|cioms|coreq|readus-pv|emerge|prisma|trend|stard|moose|equator|reporting.*guideline|guideline.*reporting|checklist") ~ 2,
      
      # --- Category 1: No checklist (blank) ---
      is.na(reporting) ~ 1
    )
  )


# Quick count:
table(df$reporting_cat)

# Add labels:
df <- df %>%
  mutate(
    reporting_cat_f = factor(
      reporting_cat,
      levels = 1:3,
      labels = c(
        "No checklist used",
        "Checklist stated",
        "Checklist stated and provided"
        )
    )
  )
table(df$reporting_cat_f)

#---------------------------------------------
#Counts how many for each reporting checklist
#--------------------------------------------
df <- df %>%
  mutate(
    reporting_checklist = case_when(
      str_detect(rep_lower, "record-pe|record pe") ~ "RECORD-PE",
      str_detect(rep_lower, "record") ~ "RECORD",
      str_detect(rep_lower, "strobe|strengthening the reporting of observational") ~ "STROBE",
      str_detect(rep_lower, "tripod.*stard|stard.*tripod") ~ "TRIPOD + STARD",
      str_detect(rep_lower, "tripod") ~ "TRIPOD",
      str_detect(rep_lower, "consort") ~ "CONSORT",
      str_detect(rep_lower, "cioms") ~ "CIOMS",
      str_detect(rep_lower, "emerge") ~ "EMERGE",
      str_detect(rep_lower, "stard") ~ "STARD",
      str_detect(rep_lower, "coreq") ~ "COREQ",
      str_detect(rep_lower, "readus-pv") ~ "READUS-PV",
      str_detect(rep_lower, "prisma") ~ "PRISMA",
      str_detect(rep_lower, "trend") ~ "TREND",
      str_detect(rep_lower, "moose") ~ "MOOSE",
      str_detect(rep_lower, "equator") ~ "EQUATOR",
      is.na(reporting) ~ "None"
    )
  )

table(df$reporting_checklist)

#=================================================================
# 10. CHECKPOINT AND MANUAL DECISIONS
#-----------------------------------------------------------------
# Why this section exists
# The categories above are set by search patterns. This works for most
# articles, but not all. A text can:
#   - match no pattern (category is missing, NA)
#   - match the wrong pattern (e.g. "not publicly available" read as public)
#   - be the wrong text, extracted by mistake by the AI model
# Instead of adding a new pattern for each single article, these cells are
# decided by hand and stored in overrides.xlsx.
#
# How to use it
# 1. Run the script. If it stops, open cells_to_decide.xlsx.
# 2. Copy the rows into overrides.xlsx and fill in:
#      category : the category number you decide (same numbers as above)
#      reason   : a short explanation of the decision
# 3. Run the script again. Repeat until it runs to the end.
#
# What goes in overrides.xlsx
#   a) Every cell listed in cells_to_decide.xlsx (required).
#   b) Wrong extractions the patterns cannot see, found by reading the text, like those found during extraction.
#   c) Cells affected by a definition we choose (e.g. third-party).
#
# Columns: doi | column | category | reason
# "column" is protocol_cat, prereg_cat, data_cat, code_cat, reporting_cat
#
# This section must stay after all five domains are classified, and
# before anything is counted. Order: classify -> check and correct -> count.
#=================================================================

#--- 10.1 Read the manual decisions ------------------------------
# Comes first, so the checkpoint (10.3) knows which cells are already decided.
# If overrides.xlsx does not exist yet, start with an empty list.

overrides <- if (file.exists("overrides.xlsx")) {
  read_excel("overrides.xlsx")
} else {
  tibble(doi = character(), column = character(), category = numeric(), reason = character())
}

# Each row: find the article by DOI and put your category in the named column.
for (i in seq_len(nrow(overrides))) {
  row <- df$doi == overrides$doi[i]
  df[row, overrides$column[i]] <- overrides$category[i]
}
decided <- paste(overrides$doi, overrides$column)   # cells we have decided

#--- 10.2 Data sharing: find texts the patterns may have got wrong --
# Data sharing is the only domain where one text often says two opposite things:
# "The data are not publicly available due to privacy restrictions,
#  but are available on request from the corresponding author."
# A text is flagged when it has a restriction ("no") and a route ("yes") that
# do not fit its category:
#   - counted as available (cat 3-7), but no route is named
#   - counted as not available (cat 2), but a route IS named

restriction <- "not (be )?(made )?(publicly |openly |freely )?(available|shared|allowed|permitted|accessible)|cannot|unable to|not authori[sz]ed|prohibit|forbidden|prevents?|restricts"
route       <- "request|apply|application|obtain|contact|@|https?|www|can be accessed|access may be granted|available from|available to|available upon|purchase|directed to|submit|engage with|accessible to|criteria"

df <- df %>%
  mutate(
    has_restriction = str_detect(ds_lower, restriction),
    has_route       = str_detect(ds_lower, route),
    data_check      = (data_cat >= 3 & has_restriction & !has_route) |
      (data_cat == 2 & has_route)
)


#--- 10.3 CHECKPOINT ----------------------------------------------
# Collects every cell that needs a decision: no category (NA), or a risky
# data sharing text from 10.2. Cells already in overrides.xlsx are left out.
# If any remain, they are written to cells_to_decide.xlsx and the script STOPS.

to_decide <- bind_rows(
  df %>% filter(is.na(protocol_cat))    %>% transmute(doi, column = "protocol_cat",  text = protocol),
  df %>% filter(is.na(prereg_registry)) %>% transmute(doi, column = "prereg_cat",    text = preregistration),
  df %>% filter(is.na(data_cat) | data_check) %>% transmute(doi, column = "data_cat", text = data_sharing),
  df %>% filter(is.na(code_cat))        %>% transmute(doi, column = "code_cat",      text = code_sharing),
  df %>% filter(is.na(reporting_cat) | is.na(reporting_checklist)) %>%
    transmute(doi, column = "reporting_cat", text = reporting)
) %>%
  filter(!paste(doi, column) %in% decided)

if (nrow(to_decide) > 0) {
  write_xlsx(to_decide, "cells_to_decide.xlsx")
  stop(nrow(to_decide), " cells need a decision. See cells_to_decide.xlsx. ",
       "Add them to overrides.xlsx with a category and a reason, then run again.")
}

#--- 10.4 Update labels after the decisions -----------------------
# The decisions may have changed some categories. The readable labels and
# the registry/checklist names are rebuilt, so the tables use the final categories.

df <- df %>%
  mutate(
    protocol_cat_f  = factor(protocol_cat,  levels = 1:4, labels = levels(protocol_cat_f)),
    prereg_cat_f    = factor(prereg_cat,    levels = 1:2, labels = levels(prereg_cat_f)),
    data_cat_f      = factor(data_cat,      levels = 1:7, labels = levels(data_cat_f)),
    code_cat_f      = factor(code_cat,      levels = 1:3, labels = levels(code_cat_f)),
    reporting_cat_f = factor(reporting_cat, levels = 1:3, labels = levels(reporting_cat_f)),
    prereg_registry = case_when(prereg_cat == 1 ~ "None",
                                is.na(prereg_registry) ~ "Other registry",
                                TRUE ~ prereg_registry),
    reporting_checklist = case_when(reporting_cat == 1 ~ "None",
                                    is.na(reporting_checklist) ~ "Other",
                                    TRUE ~ reporting_checklist)
  )

#--- 10.5 Levels (reference table) --------------------------------
# Each category is translated into Level 0 (not compliant), 1 or 2 (compliant).
# Protocol:   cat 1 -> 0 | cat 2 (request) -> 1 | cat 3, 4 (available, template) -> 2
# Pre-reg:    not registered -> 0 | registered, no ID or link -> 1 | registry ID or link -> 2
# Data:       cat 1, 2 -> 0 | cat 3, 4 (request authors / third party) -> 1 | cat 5, 6, 7 -> 2
# Code:       cat 1 -> 0 | cat 2 (request) -> 1 | cat 3 (repository or supplement) -> 2
# Reporting:  cat 1 -> 0 | cat 2 (stated) -> 1 | cat 3 (provided) -> 2
df <- df %>%
  mutate(
    protocol_level  = case_when(protocol_cat == 1 ~ 0, protocol_cat == 2 ~ 1, TRUE ~ 2),
    prereg_level    = case_when(prereg_cat == 1 ~ 0,
                                # years (e.g. 2012) are removed first, so they are not read as a registry ID
                                str_detect(str_remove_all(prereg_lower, "\\b(19|20)\\d{2}\\b"),
                                           "https?|www\\.|osf|doi|\\d{4,}") ~ 2,
                                TRUE ~ 1),
    data_level      = case_when(data_cat %in% 1:2 ~ 0, data_cat %in% 3:4 ~ 1, TRUE ~ 2),
    code_level      = case_when(code_cat == 1 ~ 0, code_cat == 2 ~ 1, TRUE ~ 2),
    reporting_level = case_when(reporting_cat == 1 ~ 0, reporting_cat == 2 ~ 1, TRUE ~ 2)
  )

# Percentages: one decimal, but two decimals for values between 0 and 0.1,
# so a small count (e.g. 1 of 2253 = 0.04%) is not shown as 0.0.
# Named pct_label (not fmt_pct), because flextable has its own fmt_pct()
# that multiplies by 100 and would be used by mistake.

pct_label <- function(n, total = nrow(df)) {
  p <- n / total * 100
  ifelse(p > 0 & p < 0.1, sprintf("%.2f", p), sprintf("%.1f", p))
}

#==========================================================================================
# Number of domains fulfilled.
#------------------------------------------------------------------------------------------
# A domain is fulfilled if the article reaches Level 1 or Level 2 for that domain.

df <- df %>%
  mutate(
    domains_fulfilled = (protocol_level >= 1) + (prereg_level >= 1) + (data_level >= 1) +
      (code_level >= 1) + (reporting_level >= 1)
  )
    

# Count how many articles fulfilled 0, 1, 2, 3, 4, 5 domains
# levels = 0:5 shows a row even if the count is 0; "-" is written, otherwise it calculated the % and rounds to one decimal.
#----------------------------------------------------------------------------------------
n_domains <- table(factor(df$domains_fulfilled, levels = 0:5))

table_domains <- tibble(
  `Number of domains fulfilled (n)` = names(n_domains),
  `Articles (n)`                    = as.integer(n_domains),
  `% of articles`                   = if_else(`Articles (n)` == 0, "-",
                                              as.character(round(`Articles (n)` / nrow(df) * 100, 1)))
)


# Total transparency; all domains (articles x 5) that were fulfilled
#----------------------------------------------------------------------------------
total_transparency <- round(sum(df$domains_fulfilled) / (nrow(df) * 5) * 100, 1)

# Add total transparency row to final table
#----------------------------------------------------------------------------------
# At least one domain = all articles with 1 to 5 domains fulfilled (e.g. 302 + 78 + 17 + 2).
n_any <- sum(df$domains_fulfilled >= 1)

table_domains <- bind_rows(
  table_domains,
  tibble(
    `Number of domains fulfilled (n)` = "At least one domain",
    `Articles (n)`                    = n_any,
    `% of articles`                   = pct_label(n_any)
  ),
  tibble(
    `Number of domains fulfilled (n)` = "Total transparency (%)",
    `Articles (n)`                    = NA,
    `% of articles`                   = as.character(total_transparency)
  )
)


print(table_domains)


#THIS PART SHOULD ONLY BE RUN, WHEN THE CHECKPOINT IS FINISHED AND MANUAL DECISIONS HAVE BEEN MADE!
#__________________________________________________________________________________________________
#==================================================================================================
# Frequency tables, one per domain, with "Level 1 compliant" and "Level 2 compliant" rows at the bottom.
# All percentages are of all articles (nrow(df)).
# .drop = FALSE keeps categories with 0 articles in the table.

make_table <- function(category, level) {
  df %>%
    count(Category = category, .drop = FALSE) %>%
    mutate(
      Category   = as.character(Category),
      Percentage = round(n / nrow(df) * 100, 1)
    ) %>%
    bind_rows(tibble(
      Category   = c("Level 1 compliant", "Level 2 compliant"),
      n          = c(sum(level == 1), sum(level == 2)),
      Percentage = round(n / nrow(df) * 100, 1)
    ))
}

table_protocol  <- make_table(df$protocol_cat_f,  df$protocol_level)
table_prereg    <- make_table(df$prereg_cat_f,    df$prereg_level)
table_data      <- make_table(df$data_cat_f,      df$data_level)
table_code      <- make_table(df$code_cat_f,      df$code_level)
table_reporting <- make_table(df$reporting_cat_f, df$reporting_level)

print(table_protocol)
print(table_prereg)
print(table_data)
print(table_code)
print(table_reporting)

# gt tables (for viewing in RStudio; the Word file below uses flextable)
make_gt <- function(tbl, title) {
  gt(tbl) %>%
    tab_header(title = title) %>%
    cols_label(Category = "Category", n = "n", Percentage = "%") %>%
    fmt_number(columns = Percentage, decimals = 1) %>%
    tab_style(
      style     = cell_text(weight = "bold"),
      locations = cells_body(rows = str_detect(Category, "^Level"))
      ) %>%
    opt_stylize(style = 1)
}

make_gt(table_protocol,  "Protocol")
make_gt(table_prereg,    "Pre-registration")
make_gt(table_code,      "Code sharing")
make_gt(table_reporting, "Reporting Checklist")

# Data sharing is grouped into "Available" and "Not available"
make_gt(table_data, "Data sharing") %>%
  tab_row_group(
    label = "Available",
    rows = Category %in% c("Upon request to authors",
                           "Upon request to third party/data holder",
                           "Publicly/openly available",
                           "Conditional access with detailed instructions",
                           "Supplementary/in-article data")
  ) %>%
  tab_row_group(
    label = "Not available",
    rows = Category %in% c("No mention",
                           "Not available with reasoning (ethical/legal/regulatory)")
  )



#SAVING FOR FIGURES AND TABLES SCRIPT
# The detailed results table and the figures are made in a separate script
# (Transparency_results_and_figures.R).
# It reads this file, so the figures always use the same final categories,
# levels and manual decisions as the tables in this script.

saveRDS(df, "Transparency analysis_FINAL_12_2026.rds")

# --- Save all tables in one Word document ---
#change the path name, so we don't overwrite previous data
fix_table <- function(tbl, widths = c(4, 1, 1.5)) {
  flextable(tbl) %>%
    width(j = 1:3, width = widths) %>%
    bold(i = which(str_detect(tbl[[1]], "^Level|^Total")), bold = TRUE) %>%
    hline_bottom(border = fp_border(width = 1)) %>%
    hline_top(border = fp_border(width = 1)) %>%
    border_inner_h(border = fp_border(width = 0.5))
}

save_as_docx(
  "Protocol"            = fix_table(table_protocol),
  "Pre-registration"    = fix_table(table_prereg),
  "Data sharing"        = fix_table(table_data),
  "Code sharing"        = fix_table(table_code),
  "Reporting Checklist" = fix_table(table_reporting),
  "Domains fulfilled"   = fix_table(table_domains, widths = c(3.5, 1.5, 1.5)) %>%
    align(j = 1:3, align = "center"),
  path = output_file
)