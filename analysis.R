####################################################
#                                                  #
#       RCT study Open Science in Journals         #
#                                                  #
####################################################

# Dataset file: dataset_rct.xlsx
# This dataset has been de-identified.


# Data preparation ----------------------------------------------------------------

# R Packages for the analysis
library(readxl)
library(tidyverse)
library(gtsummary)
library(writexl)
library(gt)
library(DescTools)

# Loading data
rct <- read_excel("dataset_rct.xlsx")
View(rct)

# Reordering
rct <- rct |>
        mutate(
                study_design = factor(
                        study_design,
                        levels = c("RCT", "Observational", "Systematic Review", 
                                   "Mixed-methods (with quantitative)", "Non-RCT")
                )
        )

rct <- rct |>
        mutate(
                study_arm = factor(
                        study_arm,
                        levels = c("Intervention", "Control")
                )
        )


rct <- rct |>
        mutate(
                data = factor(
                        data,
                        levels = c("Yes, available in the text", "Yes, as supplement", "Yes, in online repository",
                                   "Yes, combination either available in text and/or as supplement and/or in repository",
                                   "No, including via request or partly shared"                                )
                )
        )

rct <- rct |>
        mutate(
                code = factor(
                        code,
                        levels = c("Yes, available in the text", "Yes, as supplement", 
                                   "Yes, in online repository", 
                                   "Yes, combination either available in text and/or as supplement and/or in repository",
                                   "No, including via request or partly shared")
                )
        )



# Recoding
rct <- rct |>
        mutate(
                data_yesno = case_when(
                        str_detect(data, "Yes") ~ 1,
                        str_detect(data, "No") ~ 0,
                        TRUE ~ NA_real_
                )
        )

rct <- rct |>
        mutate(
                code_yesno = case_when(
                        str_detect(code, "Yes") ~ 1,
                        str_detect(code, "No") ~ 0,
                        TRUE ~ NA_real_
                )
        )

rct <- rct |>
        mutate(
                reproducibility_status = case_when(
                        str_detect(reproducibility, regex("Yes", ignore_case = TRUE)) ~ 2,
                        str_detect(reproducibility, regex("No", ignore_case = TRUE)) ~ 1,
                        reproducibility == "" ~ 0,
                        TRUE ~ 0
                )
        )


rct <- rct |>
        mutate(
                reproducibility_status = factor(
                        reproducibility_status,
                        levels = c(2, 1, 0),
                        labels = c("Reproducible", "Not reproducible", "Rejected/ Withdrawn/ Expired")
                )
        )



# Pre-analysis ------------------------------------------------------------


# Number of  manuscripts in each arm:
rct |>
        count(study_arm) |>
        mutate(percent = round(n / sum(n) * 100, 1))

rct |>
        group_by(journal) |>
        count(study_arm) |>
        mutate(percent = round(n / sum(n) * 100, 1))  

rct |>
        group_by(status) |>
        count(study_arm) |>
        mutate(percent = round(n / sum(n) * 100, 1)) 

# Non-evaluable manuscripts vs evaluable:
rct <- rct |>
        mutate(
                revised = if_else(
                        status == "revised",
                        "Yes",
                        "No"
                        
                )
        )

rct |>
        group_by(revised) |>
        count(study_arm) |>
        mutate(percent = round(n / sum(n) * 100, 1))

# Manuscripts characteristic by study arm
tbl10 <- tbl_summary(
        rct,
        by = study_arm,
        include = c(
                journal,
                study_design,
                data,
                code
        ),
        label = list(
                journal ~ "Journal",
                study_design ~ "Study Design",
                data ~ "Open Data",
                code ~ "Open Code"
        )
)

tbl10


tbl10_df <- tbl10 |>
        as_tibble()

write_xlsx(tbl10_df, "Table 10.xlsx")

# Reproducible manuscripts:
df <- rct |>
        filter(reproducibility_status == "Reproducible") |>
        select(study_design, study_arm, data_yesno, code_yesno)

df

# Reasons why open data + open code combined are not reproducible:
df2 <-rct |>
        filter(data_yesno == 1 & code_yesno ==1) |>
        select(study_arm, study_design, reproducibility, reason_not_reproducible)

df2


# Main analysis ----------------------------------------------------------------

# Table 1: Study characteristics
tbl1 <- tbl_summary(
        rct,
        include = c(
                journal,
                study_design,
                data,
                code
        ),
        label = list(
                journal ~ "Journal",
                study_design ~ "Study Design",
                data ~ "Open Data",
                code ~ "Open Code"
        )
)

tbl1

tbl1_df <- tbl1 |>
        as_tibble()

write_xlsx(tbl1_df, "Table 1.xlsx") # output exported in Excel


# Table 2: Table of open data and open code
table(rct$data_yesno, rct$code_yesno) 

tab <- table(rct$data_yesno, rct$code_yesno)

n <- sum(tab)

tbl2 <- data.frame(
        ` ` = c("Open Data: Yes", "Open Data: No", "Total"),
        `Open Code: Yes` = c(
                sprintf("%d (%.1f%%)", tab["1","1"], 100*tab["1","1"]/n),
                sprintf("%d (%.1f%%)", tab["0","1"], 100*tab["0","1"]/n),
                sprintf("%d (%.1f%%)", sum(tab[,"1"]), 100*sum(tab[,"1"])/n)
        ),
        `Open Code: No` = c(
                sprintf("%d (%.1f%%)", tab["1","0"], 100*tab["1","0"]/n),
                sprintf("%d (%.1f%%)", tab["0","0"], 100*tab["0","0"]/n),
                sprintf("%d (%.1f%%)", sum(tab[,"0"]), 100*sum(tab[,"0"])/n)
        ),
        Total = c(
                sprintf("%d (%.1f%%)", sum(tab["1",]), 100*sum(tab["1",])/n),
                sprintf("%d (%.1f%%)", sum(tab["0",]), 100*sum(tab["0",])/n),
                sprintf("%d (100%%)", n)
        )
)

gt(tbl2)

write_xlsx(tbl2, "Table 2.xlsx") # output exported in Excel


# Table 3: Absolute Risk Difference
table(rct$study_arm, rct$reproducibility_status, useNA = "ifany")

# ARD with confidence interval Miettinen–Nurminen (based on output above)
ard <- BinomDiffCI(
        x1 = 4, n1 = 200,
        x2 = 1, n2 = 200,
        conf.level = 0.95,
        method = "mn"
)

ard

tbl3 <- data.frame(
        `Study Arm` = c("Intervention", "Control"),
        Reproducible = c(4, 1),
        `Total Randomised` = c(200, 200),
        Risk = c(
                "4/200 (2.0%)",
                "1/200 (0.5%)"
        ),
        `Absolute Risk Difference (95% CI)` = c(
                "1.5 percentage points (-1.0 to 4.6)",
                ""
        ),
        check.names = FALSE
)

gt(tbl3)

write_xlsx(tbl3, "Table 3.xlsx") # output saved as Excel

