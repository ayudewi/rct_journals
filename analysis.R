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
library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)
library(stringr)
library(PropCIs)
library(flextable)
library(officer)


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

# !!Cleaning: intended for data and code!!
# Since the revision format is shared in one bundle PDF by the journals system
# So, coding data/code is combined :
# for category "available in the text" and " as supplement" ,
# is combined as "provided in the article as text or supplement"

rct <- rct |>
        mutate(
                data = case_when(
                        data %in% c(
                                "Yes, available in the text",
                                "Yes, as supplement"
                        ) ~ "Yes, in the article as text or supplement",
                        TRUE ~ data
                ),
                data = factor(
                        data,
                        levels = c(
                                "Yes, in the article as text or supplement",
                                "Yes, in online repository",
                                "Yes, combination either available in text and/or as supplement and/or in repository",
                                "No, including via request or partly shared"
                        )
                )
        )




rct <- rct |>
        mutate(
                code = case_when(
                        code %in% c(
                                "Yes, available in the text",
                                "Yes, as supplement"
                        ) ~ "Yes, in the article as text or supplement",
                        TRUE ~ code
                ),
                code = factor(
                        code,
                        levels = c(
                                "Yes, in the article as text or supplement",
                                "Yes, in online repository",
                                "Yes, combination either available in text and/or as supplement and/or in repository",
                                "No, including via request or partly shared"
                        )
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

# Relabeling
rct <- rct |>
        mutate(
                study_design = fct_recode(
                        study_design,
                        "Systematic Review (with Meta-analysis)" = "Systematic Review"
                )
        )

rct <- rct |>
        mutate(
                study_design = fct_recode(
                        study_design,
                        "Experimental Non-RCT" = "Non-RCT"
                )
        )

# Main analysis ----------------------------------------------------------------

# Table: Study characteristics
tbl1 <- tbl_summary(
        rct,
        by = study_arm,
        include = c(
                journal,
                study_design
        ),
        label = list(
                journal ~ "Journal",
                study_design ~ "Study Design"
        ),
        digits = all_categorical() ~ c(0, 2)
) |>
        add_overall(last = TRUE)

tbl1

tbl1_df <- tbl1 |>
        as_tibble()

write_xlsx(tbl1_df, "Table 1.xlsx") 


ft1 <- flextable(tbl1_df) |>
        theme_booktabs() |>
        bold(part = "header") |>
        fontsize(size = 10, part = "all") |>
        autofit()

doc1 <- read_docx() |>
        body_add_fpar(
                fpar(
                        ftext(
                                "",
                                prop = fp_text(bold = TRUE, font.size = 12)
                        )
                )
        ) |>
        body_add_flextable(ft1)

print(doc1, target = "Table 1.docx")

# How many did not complete first revision by journal
tbl_out <- tbl_summary(
        rct,
        by = journal,
        include = c(
                study_arm,
                status
        ),
        label = list(
                study_arm ~ "Study arm",
                status ~ "Status"
        ),
        digits = all_categorical() ~ c(0, 2)
) |>
        add_overall(last = TRUE)

tbl_out

rct |>
        group_by(journal) |>
        summarise(
                total = n(),
                not_revised = sum(status %in% c("rejected", "withdrawn", "expired"), na.rm = TRUE),
                percentage = not_revised / total * 100
        )

# Manuscript status -------------------------------------------------------

# Status count
status_counts <- rct |>
        count(study_arm, status, name = "n") |>
        mutate(
                status = factor(
                        status,
                        levels = c("revised", "rejected",
                                   "withdrawn", "expired")
                )
        ) |>
        arrange(study_arm, status)

# Box per manuscript
waffle_data <- status_counts |>
        uncount(n) |>
        group_by(study_arm) |>
        mutate(
                id = row_number(),
                x = (id - 1) %% 20 + 1,
                y = 10 - ((id - 1) %/% 20)
        ) |>
        ungroup()

# Plot waffle chart
p_waffle <- ggplot(
        waffle_data,
        aes(x = x, y = y, fill = status)
) +
        geom_tile(
                color = "white",
                linewidth = 0.35
        ) +
        facet_wrap(~study_arm, nrow = 1) +
        scale_fill_manual(
                values = c(
                        revised = "#1c9099",
                        rejected = "#de2d26",
                        withdrawn = "#fec44f",
                        expired = "#636363"
                ),
                breaks = c("revised", "rejected",
                           "withdrawn", "expired"),
                labels = c(
                        "Entered outcome assessment",
                        "Rejected",
                        "Withdrawn",
                        "Expired"
                )
        ) +
        coord_equal() +
        scale_x_continuous(expand = c(0, 0)) +
        scale_y_continuous(expand = c(0, 0)) +
        labs(
                title = NULL,
                subtitle = NULL,
                fill = NULL,
                caption = "Each square represents one manuscript"
        ) +
        theme_minimal(base_size = 12) +
        theme(
                axis.title = element_blank(),
                axis.text = element_blank(),
                axis.ticks = element_blank(),
                panel.grid = element_blank(),
                strip.text = element_text(
                        face = "bold", size = 12
                ),
                legend.position = "bottom",
                plot.title = element_text(face = "bold")
        )

p_waffle

ggsave(
        filename = "manuscript_status.png",
        plot = p_waffle,
        width = 10,
        height = 4,
        units = "in",
        dpi = 600,
        bg = "white"
)


# Primary outcome ---------------------------------------------------------

calculate_reproducibility <- function(data, analysis_name) {
        
        # Exclude missing study arm or reproducibility status
        dat <- data |>
                filter(
                        !is.na(study_arm),
                        !is.na(reproducibility_status)
                )
        
        # Count reproducible manuscripts
        x1 <- sum(
                dat$study_arm == "Intervention" &
                        dat$reproducibility_status == "Reproducible"
        )
        
        x2 <- sum(
                dat$study_arm == "Control" &
                        dat$reproducibility_status == "Reproducible"
        )
        
        # Total manuscripts per arm
        n1 <- sum(dat$study_arm == "Intervention")
        n2 <- sum(dat$study_arm == "Control")
        
        # Check denominators
        stopifnot(n1 > 0, n2 > 0)
        
        # Absolute risk difference and 95% CI
        ard <- BinomDiffCI(
                x1 = x1, n1 = n1,
                x2 = x2, n2 = n2,
                conf.level = 0.95,
                method = "mn"
        )
        
        # Fisher's exact test
        p <- fisher.test(
                matrix(
                        c(x1, n1 - x1, x2, n2 - x2),
                        nrow = 2,
                        byrow = TRUE
                )
        )$p.value
        
        # Extract estimates
        ard_est <- 100 * ard[1, "est"]
        ard_lower <- 100 * ard[1, "lwr.ci"]
        ard_upper <- 100 * ard[1, "upr.ci"]
        
        # Return results
        data.frame(
                Analysis = analysis_name,
                
                Intervention_n = x1,
                Intervention_N = n1,
                Intervention_risk = 100 * x1 / n1,
                
                Control_n = x2,
                Control_N = n2,
                Control_risk = 100 * x2 / n2,
                
                ARD = ard_est,
                Lower_CI = ard_lower,
                Upper_CI = ard_upper,
                
                P_value = p
        )
}

# Primary analysis
primary_results <- calculate_reproducibility(
        data = rct,
        analysis_name = "Primary analysis"
)

# Sensitivity analysis
revised_results <- calculate_reproducibility(
        data = rct |> filter(status == "revised"),
        analysis_name = "Revised manuscripts only"
)

# Combine results
final_results <- bind_rows(
        primary_results,
        revised_results
)


missing_audit <- rct |>
        group_by(study_arm) |>
        summarise(
                Total = n(),
                Missing_reproducibility = sum(
                        is.na(reproducibility_status)
                ),
                Included = sum(
                        !is.na(reproducibility_status)
                ),
                .groups = "drop"
        )

missing_audit

final_results

final_results <- bind_rows(
        primary_results,
        revised_results
)


table_results <- final_results |>
        mutate(
                Intervention = sprintf(
                        "%d/%d (%.2f%%)",
                        Intervention_n,
                        Intervention_N,
                        Intervention_risk
                ),
                
                Control = sprintf(
                        "%d/%d (%.2f%%)",
                        Control_n,
                        Control_N,
                        Control_risk
                ),
                
                `ARD (95% CI)` = sprintf(
                        "%.2f (%.2f to %.2f)",
                        ARD, Lower_CI, Upper_CI
                ),
                
                `P-value` = format.pval(
                        P_value,
                        digits = 2,
                        eps = 0.001
                )
        ) |>
        select(
                Analysis,
                Intervention,
                Control,
                `ARD (95% CI)`,
                `P-value`
        )

# Display table
table_results |>
        gt() |>
        tab_header(
                title = "Reproducibility of primary findings",
                subtitle = "Primary and sensitivity analyses"
        ) |>
        cols_label(
                Analysis = "Analysis",
                Intervention = "Intervention, n/N (%)",
                Control = "Control, n/N (%)",
                `ARD (95% CI)` = "ARD (95% CI), percentage points",
                `P-value` = "P-value"
        ) |>
        fmt_missing(columns = everything(), missing_text = "—")

# Create gt table
table_gt <- table_results |>
        gt() |>
        tab_header(
                title = "",
                subtitle = ""
        ) |>
        cols_label(
                Analysis = "Analysis",
                Intervention = "Intervention, n/N (%)",
                Control = "Control, n/N (%)",
                `ARD (95% CI)` = "ARD (95% CI), percentage points",
                `P-value` = "P-value"
        )

# Display table
table_gt

# Save as PNG
gtsave(
        data = table_gt,
        filename = "table_results.png"
)

# Display and export editable Word table

ft <- flextable(table_results) |>
        set_header_labels(
                Analysis = "Analysis",
                Intervention = "Intervention, n/N (%)",
                Control = "Control, n/N (%)",
                `ARD (95% CI)` = "ARD (95% CI), percentage points",
                `P-value` = "P-value"
        ) |>
        theme_booktabs() |>
        bold(part = "header") |>
        align(align = "center", part = "all") |>
        align(j = 1, align = "left", part = "all") |>
        fontsize(size = 10, part = "all") |>
        autofit()

doc <- read_docx() |>
        body_add_par(
                "Table. Reproducibility of primary findings",
                style = "Normal"
        ) |>
        body_add_flextable(ft)

print(
        doc,
        target = "Reproducibility_combined_table.docx"
)

# Export to Excel
write_xlsx(
        table_results,
        "Reproducibility_combined_table.xlsx"
)

# Prepare forest plot data

forest_data <- final_results |>
        mutate(
                Analysis = factor(
                        Analysis,
                        levels = c(
                                "Revised manuscripts only",
                                "Primary analysis"
                        )
                ),
                
                forest_label = sprintf(
                        "%.2f (%.2f to %.2f); p = %s",
                        ARD,
                        Lower_CI,
                        Upper_CI,
                        format.pval(P_value, digits = 2, eps = 0.001)
                )
        )

# Calculate space for right-side labels
plot_range <- range(
        c(forest_data$Lower_CI, forest_data$Upper_CI, 0)
)

padding <- diff(plot_range) * 0.15
if (padding == 0) padding <- 1

label_x <- max(plot_range) + padding


# Register font
windowsFonts(
        Aptos = windowsFont("Aptos")
)

# Forest plot
forest_plot <- ggplot(
        forest_data,
        aes(y = Analysis, x = ARD, color = Analysis)
) +
        
        # No-effect reference line
        geom_vline(
                xintercept = 0,
                linetype = "dashed",
                color = "#8A8A8A",
                linewidth = 0.7
        ) +
        
        # 95% confidence intervals
        geom_segment(
                aes(
                        x = Lower_CI,
                        xend = Upper_CI,
                        y = Analysis,
                        yend = Analysis
                ),
                linewidth = 1.1
        ) +
        
        # CI end caps
        geom_segment(
                aes(
                        x = Lower_CI,
                        xend = Lower_CI,
                        y = as.numeric(Analysis) - 0.10,
                        yend = as.numeric(Analysis) + 0.10
                ),
                linewidth = 0.8
        ) +
        
        geom_segment(
                aes(
                        x = Upper_CI,
                        xend = Upper_CI,
                        y = as.numeric(Analysis) - 0.10,
                        yend = as.numeric(Analysis) + 0.10
                ),
                linewidth = 0.8
        ) +
        
        # ARD point estimates
        geom_point(
                size = 4,
                shape = 15
        ) +
        
        # ARD and p-value labels
        geom_text(
                aes(
                        x = label_x,
                        label = forest_label
                ),
                hjust = 0,
                color = "#080500",
                size = 3.5,
                show.legend = FALSE
        ) +
        
        scale_color_manual(
                values = c(
                        "Primary analysis" = "#2C52C2",
                        "Revised manuscripts only" = "#E87532"
                )
        ) +
        
        scale_x_continuous(
                name = "Absolute risk difference (percentage points)",
                breaks = scales::pretty_breaks(n = 6)
        ) +
        
        labs(
                y = NULL,
                title = "Reproducibility of primary findings",
                subtitle = "Primary and sensitivity analyses",
                caption = "ARD = intervention minus control. Positive values favour intervention"
        ) +
        
        coord_cartesian(
                xlim = c(
                        min(plot_range) - padding,
                        label_x + 4 * padding
                ),
                clip = "off"
        ) +
        
        theme_classic(base_size = 12) +
        
        theme(
                text = element_text(
                        family = "Aptos",
                        color = "#080500"
                ),
                
                plot.title = element_text(
                        face = "bold",
                        size = 12,
                        hjust = 0.5
                ),
                
                plot.subtitle = element_text(
                        size = 11,
                        color = "#080500",
                        hjust = 0.5
                ),
                
                axis.title.x = element_text(
                        size = 11,
                        face = "bold",
                        margin = margin(t = 12)
                ),
                
                axis.text.y = element_text(
                        size = 10,
                        color = "#080500"
                ),
                
                axis.text.x = element_text(
                        size = 9,
                        color = "#080500"
                ),
                
                axis.line.y = element_blank(),
                axis.ticks.y = element_blank(),
                
                legend.position = "none",
                
                plot.caption = element_text(
                        size = 9,
                        color = "#080500",
                        hjust = 0.5
                ),
                
                plot.margin = margin(15, 30, 15, 15)
        )

# Display plot
forest_plot


# Export
ggsave(
        "Forest_plot_reproducibility.png",
        plot = forest_plot,
        width = 9,
        height = 4,
        dpi = 600,
        bg = "white"
)

# Secondary outcomes ------------------------------------------------------

# Open data and open code in reproducible manuscripts
df <- rct |>
        filter(reproducibility_status == "Reproducible") |>
        select(study_design, journal, study_arm, data_yesno, code_yesno) |>
        rename(
                `Study design` = study_design,
                `Journal` = journal,
                `Study arm` = study_arm,
                `Open data` = data_yesno,
                `Open code` = code_yesno
        )

ft2 <- flextable(df) |>
        theme_booktabs() |>
        autofit() |>
        align(align = "left", part = "all") |>
        bold(part = "header")

doc2 <- read_docx() |>
        body_add_par("",
                     style = "Normal") |>
        body_add_flextable(ft2)

ft2

print(doc2, target = "Reproducible_manuscripts.docx")

# Baseline characteristic data and code
rct_revised <- rct |>
        filter(status == "revised")

tbl_datacode <- tbl_summary(
        rct_revised,
        by = study_arm,
        include = c(data, code),
        label = list(
                data ~ "Open data",
                code ~ "Open code"
        ),
        statistic = all_categorical() ~ "{n} ({p}%)",
        digits = all_categorical() ~ c(0, 2),
        missing = "no"
) |>
        add_overall(last = TRUE)

tbl_datacode

ft_datacode <- as_flex_table(tbl_datacode) |>
        theme_booktabs() |>
        bold(part = "header") |>
        fontsize(size = 10, part = "all") |>
        autofit()

doc_datacode <- read_docx() |>
        body_add_flextable(ft_datacode)

print(doc_datacode, target = "Table Baseline Data Code.docx")

# Comparison data and/or code sharing practices in each arm
waffle_data <- rct |>
        mutate(
                open_data = str_detect(as.character(data), "^Yes"),
                open_code = str_detect(as.character(code), "^Yes"),
                
                sharing_category = case_when(
                        is.na(open_data) | is.na(open_code) ~ "Unknown",
                        open_data & open_code ~ "Open data + open code",
                        open_data & !open_code ~ "Open data only",
                        !open_data & open_code ~ "Open code only",
                        TRUE ~ "Neither"
                ),
                sharing_category = factor(
                        sharing_category,
                        levels = c(
                                "Open data + open code",
                                "Open data only",
                                "Open code only",
                                "Neither",
                                "Unknown"
                        )
                )
        ) |>
        arrange(study_arm, sharing_category) |>
        group_by(study_arm) |>
        mutate(
                id = row_number(),
                n_studies = n(),
                arm_label = paste0(study_arm, "\nN = ", n_studies),
                x = (id - 1) %% 20 + 1,
                y = ceiling(n_studies / 20) -
                        ((id - 1) %/% 20)
        ) |>
        ungroup()


p_waffle_data_code <- ggplot(
        waffle_data,
        aes(x = x, y = y, fill = sharing_category)
) +
        geom_tile(color = "white", linewidth = 0.35) +
        facet_wrap(~arm_label, nrow = 1) +
        scale_fill_manual(
                values = c(
                        "Open data + open code" = "#3182BD",
                        "Open data only" = "#9ECAE1",
                        "Open code only" = "#FDAE6B",
                        "Neither" = "#BDBDBD",
                        "Unknown" = "#C994C7"
                ),
                drop = FALSE
        ) +
        scale_x_continuous(
                limits = c(0.5, 20.5),
                breaks = NULL,
                expand = c(0, 0)
        ) +
        scale_y_continuous(
                breaks = NULL,
                expand = c(0, 0)
        ) +
        coord_fixed() +
        labs(
                title = NULL,
                fill = NULL,
                x = NULL,
                y = NULL,
                caption = "Each square represents one manuscript"
        ) +
        theme_minimal(base_size = 11) +
        theme(
                axis.text = element_blank(),
                axis.ticks = element_blank(),
                panel.grid = element_blank(),
                strip.text = element_text(face = "bold", size = 11),
                legend.position = "bottom",
                legend.text = element_text(size = 10),
                plot.title = element_text(face = "bold", size = 13),
                plot.caption = element_text(size = 10)
        )

p_waffle_data_code


ggsave(
        filename = "waffle_open_data_code.png",
        plot = p_waffle_data_code,
        width = 10,
        height = 3.7,
        units = "in",
        dpi = 600,
        bg = "white"
)

# Explore: ARD open data and/or open code practices

calculate_sharing_ard <- function(data, analysis_name) {
        
        # Include all manuscripts with a known study arm
        dat <- data |>
                filter(!is.na(study_arm))
        
        # Count manuscripts with documented open data and/or code
        x1 <- sum(
                dat$study_arm == "Intervention" &
                        dat$sharing_any == "Yes",
                na.rm = TRUE
        )
        
        x2 <- sum(
                dat$study_arm == "Control" &
                        dat$sharing_any == "Yes",
                na.rm = TRUE
        )
        
        # Total manuscripts per study arm
        # Includes unknown sharing status
        n1 <- sum(dat$study_arm == "Intervention")
        n2 <- sum(dat$study_arm == "Control")
        
        stopifnot(n1 > 0, n2 > 0)
        
        # Absolute risk difference and 95% CI
        ard <- DescTools::BinomDiffCI(
                x1 = x1, n1 = n1,
                x2 = x2, n2 = n2,
                conf.level = 0.95,
                method = "mn"
        )
        
        # Fisher's exact test
        p <- fisher.test(
                matrix(
                        c(x1, n1 - x1, x2, n2 - x2),
                        nrow = 2,
                        byrow = TRUE
                )
        )$p.value
        
        # Extract estimates
        ard_est <- 100 * ard[1, "est"]
        ard_lower <- 100 * ard[1, "lwr.ci"]
        ard_upper <- 100 * ard[1, "upr.ci"]
        
        # Return results
        data.frame(
                Analysis = analysis_name,
                
                Intervention_n = x1,
                Intervention_N = n1,
                Intervention_risk = 100 * x1 / n1,
                
                Control_n = x2,
                Control_N = n2,
                Control_risk = 100 * x2 / n2,
                
                ARD = ard_est,
                Lower_CI = ard_lower,
                Upper_CI = ard_upper,
                
                P_value = p
        )
}

# Prepare data for open data and/or open code analysis

sharing_data <- rct |>
        mutate(
                open_data = str_detect(as.character(data), "^Yes"),
                open_code = str_detect(as.character(code), "^Yes"),
                
                sharing_any = case_when(
                        open_data | open_code ~ "Yes",
                        !open_data & !open_code ~ "No",
                        TRUE ~ NA_character_
                )
        )

# Data and code sharing in all manuscripts
overall_sharing <- calculate_sharing_ard(
        data = sharing_data,
        analysis_name = "All manuscripts"
)

# Data and code sharing in revised manuscripts only
revised_sharing <- calculate_sharing_ard(
        data = sharing_data |>
                filter(status == "revised"),
        analysis_name = "Revised manuscripts only"
)

# Combine results
sharing_results <- bind_rows(
        revised_sharing,
        overall_sharing
)

sharing_results

table_sharing <- sharing_results |>
        mutate(
                Intervention = sprintf(
                        "%d/%d (%.2f%%)",
                        Intervention_n,
                        Intervention_N,
                        Intervention_risk
                ),
                
                Control = sprintf(
                        "%d/%d (%.2f%%)",
                        Control_n,
                        Control_N,
                        Control_risk
                ),
                
                `ARD (95% CI)` = sprintf(
                        "%.2f (%.2f to %.2f)",
                        ARD, Lower_CI, Upper_CI
                ),
                
                `P-value` = format.pval(
                        P_value,
                        digits = 2,
                        eps = 0.001
                )
        ) |>
        select(
                Analysis,
                Intervention,
                Control,
                `ARD (95% CI)`,
                `P-value`
        )

# Display table
table_sharing |>
        gt() |>
        tab_header(
                title = "Open data and/or open code sharing",
                subtitle = ""
        ) |>
        cols_label(
                Analysis = "Analysis",
                Intervention = "Intervention, n/N (%)",
                Control = "Control, n/N (%)",
                `ARD (95% CI)` = "ARD (95% CI), percentage points",
                `P-value` = "P-value"
        )

ft_sharing <- flextable(table_sharing) |>
        theme_booktabs() |>
        bold(part = "header") |>
        align(align = "center", part = "all") |>
        align(j = 1, align = "left", part = "all") |>
        fontsize(size = 10, part = "all") |>
        autofit()

doc_sharing <- read_docx() |>
        body_add_par(
                "Open data and/or open code sharing",
                style = "Normal"
        ) |>
        body_add_flextable(ft_sharing)

print(
        doc_sharing,
        target = "ARD_open_data_code.docx"
)

# audit denominator
sharing_audit <- sharing_data |>
        mutate(
                Analysis = "All manuscripts"
        ) |>
        bind_rows(
                sharing_data |>
                        filter(status == "revised") |>
                        mutate(
                                Analysis = "Revised manuscripts only"
                        )
        ) |>
        group_by(Analysis, study_arm) |>
        summarise(
                Total = n(),
                Documented_sharing = sum(
                        sharing_any == "Yes",
                        na.rm = TRUE
                ),
                No_documented_sharing = sum(
                        sharing_any != "Yes" | is.na(sharing_any)
                ),
                Unknown = sum(is.na(sharing_any)),
                .groups = "drop"
        )

sharing_audit

