###############################################################################
# NISS DFWI VISUALIZATION TEMPLATE | USER GUIDE
# Example: Kaua'i Community College. Replace the input and settings for reuse.
# Running this script creates five figures: top 10 bar, quadrant,
# enrollment-size beeswarm, and enrollment-size + modality beeswarm.
# Before running: install/load packages, review SETTINGS, and verify input columns.
# After running: check the PNGs and QC tables in output_dir.
###############################################################################

# ---- 1. Load required R packages ----
# Install any missing packages with install.packages("package_name").
library(readxl)
library(dplyr)
library(stringr)
library(janitor)
library(ggplot2)
library(ggtext)
library(tibble)
library(ggrepel)
library(ggbeeswarm)
library(scales)

# ---- 2. Set the input file, output folder, and analysis options ----
# For another institution, begin here. Confirm that the file contains
# one row per section (or non-overlapping section-level counts).
input_file <- "C:/Users/lgarcia46/OneDrive - Georgia State University/NISS/NISS_Data/Standard Data/DFW/Kaua'i-CC-DFW-mod.xlsx"
output_dir <- "C:/Users/lgarcia46/OneDrive - Georgia State University/NISS/NISS_Data/Standard Data/SD/Kauai-CC"
excel_skip <- 1  # skip the introductory row; set to 0 if headers are in row 1
top_num <- 10
selected_course <- "ENG100"  # choose the course to examine in all three beeswarm plots
# This example uses DFWI (D, F, W, and incomplete grades).
# If changing this field, verify the definition and update plot labels too.
outcome_column <- "dfwi"
# These limits reproduce the Kaua'i figures. Set either to NULL to let
# the axis adjust automatically for a different institution.
bar_x_limits <- c(0, 600)
quadrant_x_limits <- c(10, 25)
# Define section-size bands: Small <= small_max, Medium <= medium_max,
# and Large > medium_max. Adjust thresholds if the institution requires it.
small_max <- 19
medium_max <- 49
# Outputs use transparent PNG backgrounds for presentation slides.

# ---- 3. Import and standardize the dataset ----
# Read the file once. All five figures use this cleaned dataset.
raw <- read_excel(input_file, skip = excel_skip)
raw_clean <- raw %>% clean_names()
colnames(raw_clean)
dfwi <- raw %>% clean_names(case = "snake")
colnames(dfwi)

# Required columns: term, course, crn, year, total_enroll, and dfwi.
# MODALITY is optional, but is needed to distinguish delivery methods.
# If a partner uses different headers (such as course_id or section_id),
# rename those columns before the validation step below.
required_columns <- c("term", "course", "crn", "year", "total_enroll", outcome_column)
missing_columns <- setdiff(required_columns, names(dfwi))
if (length(missing_columns)) stop("Missing columns: ", paste(missing_columns, collapse = ", "))
if (!"modality" %in% names(dfwi)) {
  message("No modality column: modality plot will label all sections 'Unknown'.")
  dfwi$modality <- "Unknown"
}

dfwi <- dfwi %>%
  mutate(
    course = str_to_upper(str_squish(as.character(course))),
    crn = as.character(crn),
    term = as.character(term),
    year = str_squish(as.character(year)),
    modality = str_squish(as.character(modality)),
    total_enroll = suppressWarnings(as.numeric(total_enroll)),
    dfwi = suppressWarnings(as.numeric(.data[[outcome_column]]))
  )
# Use the selected outcome consistently throughout the analysis.
# Confirm the counts do not exceed the section enrollment totals.
if (!nrow(dfwi)) stop("No rows found in the input file.")
if (any(is.na(dfwi$dfwi) | is.na(dfwi$total_enroll)))
  stop("Missing/non-numeric DFWI or enrollment values. Review input before running.")
if (any(dfwi$total_enroll <= 0 | dfwi$dfwi < 0 | dfwi$dfwi > dfwi$total_enroll))
  stop("Enrollment must be positive and DFWI must be between 0 and enrollment.")
if (any(is.na(dfwi$year) | dfwi$year == "")) stop("YEAR is required for longitudinal figures.")
dfwi <- dfwi %>% mutate(modality = if_else(is.na(modality) | modality == "", "Unknown", modality))
if (!selected_course %in% dfwi$course) stop("Selected course not found: ", selected_course)
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# ---- 4. Identify the top 10 courses by total DFWI count ----
# Rank courses by the number of DFWI grades, not by their DFWI rate.
dfw_top_courses <- dfwi %>%
  select(term, course, crn, total_enroll, dfwi) %>%
  group_by(course) %>%
  summarise(
    TOTAL_ENROLL = sum(total_enroll, na.rm = TRUE),
    DFW_RATE = (sum(dfwi, na.rm = TRUE) / sum(total_enroll, na.rm = TRUE)) * 100,
    DFW_COUNT = sum(dfwi, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    ENROLL_LABEL = str_c("Enrollment: ", TOTAL_ENROLL),
    DFW_LABEL = str_c("DFWI Count: ", round(DFW_COUNT, 0))
  ) %>%
  arrange(desc(DFW_COUNT), course) %>%
  slice_head(n = top_num)

# Replace the course labels when adapting the template.
# Unlisted courses display their original course codes.
dfw_top_courses <- dfw_top_courses %>%
  mutate(COURSE_R = case_when(
    course == "ENG100" ~ "English: ENG100",
    course == "PSY100" ~ "Psychology: PSY100",
    course == "HIST151" ~ "History: HIST151",
    course == "SP151" ~ "Public Speaking: SP151",
    course == "HIST152" ~ "History: HIST152",
    course == "MATH103" ~ "Mathematics: MATH103",
    course == "HWST107" ~ "Hawaii Center of Pacific: HWST107",
    course == "MATH115" ~ "Mathematics: MATH115",
    course == "ICS101" ~ "Digital Tools: ICS101",
    course == "MATH100" ~ "Mathematics: MATH100",
    TRUE ~ course  # keep the original code if no label is defined
  ))
print(dfw_top_courses)

dfw_top <- dfwi %>% filter(course %in% dfw_top_courses$course)

# ---- 5. Set shared plot formatting and colors ----
# Edit colors, font sizes, or margins here to match presentation needs.
figure_theme <- theme_classic(base_size = 16) +
  theme(
    plot.title = element_markdown(size = 20),
    plot.subtitle = element_markdown(size = 18),
    plot.caption = element_text(size = 12, face = "italic", margin = margin(t = 10)),
    axis.text.y = element_text(color = "black", size = 18),
    axis.text.x = element_text(color = "black", size = 18),
    axis.title = element_text(size = 20),
    axis.title.y = element_blank(),
    legend.position = "none",
    panel.background = element_rect(fill = "transparent", color = NA),
    plot.background = element_rect(fill = "transparent", color = NA),
    legend.background = element_rect(fill = "transparent", color = NA),
    plot.margin = margin(10, 40, 10, 10)
  )
color1 <- "#320458"
color2 <- "#8246af"
color3 <- "darkgray"
color_title <- "#58595B"
color_segment <- "lightgrey"
color_label <- "#F8F6F2"
color_label2 <- "black"

# ---- 6. Create the top 10 course bar chart ----
# Each bar shows the total number of DFWI grades for a course.
# Adjust bar_x_limits in SETTINGS if a bar extends beyond the plot.
dfw_p1 <- ggplot(dfw_top_courses,
                 aes(x = DFW_COUNT, y = reorder(COURSE_R, DFW_COUNT))) +
  figure_theme +
  labs(x = "Total DFWI grades", y = NULL) +
  geom_bar(stat = "identity", fill = color1) +
  geom_text(aes(label = scales::comma(DFW_COUNT)),
            hjust = 1.1, color = "white", size = 6) +
  scale_x_continuous(breaks = if (is.null(bar_x_limits)) waiver() else
                       seq(bar_x_limits[1], bar_x_limits[2], by = 100),
                     labels = scales::comma, expand = c(0, 0)) +
  coord_cartesian(xlim = bar_x_limits, clip = "off")
print(dfw_p1)
ggsave(file.path(output_dir, "dfw_p1.png"), plot = dfw_p1,
       dpi = 600, width = 10, height = 8, units = "in", bg = "transparent")

# ---- 7. Create the quadrant plot for the top 10 courses ----
# X = standard deviation of section-level DFWI rates (percentage points).
# Y = enrollment-weighted DFWI rate for each course (percent).
# Dashed lines mark the averages of the plotted courses.
# Group by term, course, and CRN so repeated CRNs in different terms
# are treated as separate sections.
dfw_top_bysection <- dfw_top %>%
  select(term, course, crn, total_enroll, dfwi) %>%
  group_by(term, course, crn) %>%
  summarise(
    TOTAL_ENROLL = sum(total_enroll, na.rm = TRUE),
    DFW_RATE = (sum(dfwi, na.rm = TRUE) / sum(total_enroll, na.rm = TRUE)) * 100,
    DFW_COUNT = sum(dfwi, na.rm = TRUE),
    .groups = "drop"
  ) %>% arrange(course)

dfw_top_bysection_sd <- dfw_top_bysection %>%
  group_by(course) %>%
  summarise(
    TOTAL_ENROLL = sum(TOTAL_ENROLL, na.rm = TRUE),
    SD = sd(DFW_RATE, na.rm = TRUE),
    MEAN = (sum(DFW_COUNT, na.rm = TRUE) / sum(TOTAL_ENROLL, na.rm = TRUE)) * 100,
    .groups = "drop"
  ) %>%
  mutate(LABEL = str_c(course, " (", round(MEAN, 0), "%)")) %>%
  arrange(course)

# Calculate axis summary statistics for quality checks.
y_mean_quadrant <- mean(dfw_top_bysection_sd$MEAN, na.rm = TRUE)
y_max_quadrant <- max(dfw_top_bysection_sd$MEAN, na.rm = TRUE)
y_min_quadrant <- min(dfw_top_bysection_sd$MEAN, na.rm = TRUE)
y_range_quadrant <- max(y_max_quadrant - y_mean_quadrant,
                        y_mean_quadrant - y_min_quadrant)
x_mean_quadrant <- mean(dfw_top_bysection_sd$SD, na.rm = TRUE)
x_max_quadrant <- max(dfw_top_bysection_sd$SD, na.rm = TRUE)
x_min_quadrant <- min(dfw_top_bysection_sd$SD, na.rm = TRUE)
x_range_quadrant <- max(x_max_quadrant - x_mean_quadrant,
                        x_mean_quadrant - x_min_quadrant)

# Exclude courses with fewer than two sections because their SD is undefined.
quadrant_data <- dfw_top_bysection_sd %>% filter(is.finite(SD), is.finite(MEAN))
if (!nrow(quadrant_data)) stop("No courses with sufficient sections for quadrant.")
quadrant_plot <- ggplot(quadrant_data, aes(x = SD, y = MEAN)) +
  theme_classic(base_size = 16) +
  theme(
    plot.title = element_text(size = 20),
    axis.text.y = element_text(color = "black", size = 18),
    axis.text.x = element_text(color = "black", size = 18),
    axis.title = element_text(size = 20),
    panel.background = element_rect(fill = "transparent", color = NA),
    plot.background = element_rect(fill = "transparent", color = NA),
    plot.margin = margin(10, 20, 10, 10)
  ) +
  scale_x_continuous(breaks = if (is.null(quadrant_x_limits)) waiver() else
                       seq(quadrant_x_limits[1], quadrant_x_limits[2], by = 5),
                     expand = c(0, 0)) +
  scale_y_continuous(expand = expansion(mult = 0.1)) +
  coord_cartesian(xlim = quadrant_x_limits) +
  labs(x = "Variation of DFWI rates by sections", y = "DFWI rate (mean %)") +
  geom_hline(yintercept = mean(quadrant_data$MEAN),
             color = "#58595B", linetype = "dashed") +
  geom_vline(xintercept = mean(quadrant_data$SD),
             color = "#58595B", linetype = "dashed") +
  geom_point(shape = 21, color = color1, fill = color1, alpha = 1, size = 8) +
  geom_label_repel(aes(label = LABEL), max.overlaps = 100,
                   min.segment.length = 0, size = 5.5, seed = 123)
print(quadrant_plot)
ggsave(file.path(output_dir, "quadrant_plot.png"), plot = quadrant_plot,
       dpi = 600, width = 10, height = 8, units = "in", bg = "transparent")

# ---- 8. Prepare section-level data for all supplemental beeswarms ----
# The course is selected in SETTINGS; each point represents one section.
# Include TERM in the grouping to avoid merging CRNs reused
# across different terms within an academic year.
dfw_beeswarm <- dfwi %>%
  filter(course == selected_course) %>%
  group_by(year, term, course, crn, modality) %>%
  summarise(
    TOTAL_ENROLL = sum(total_enroll, na.rm = TRUE),
    DFW_COUNT = sum(dfwi, na.rm = TRUE),
    DFW_RATE = DFW_COUNT / TOTAL_ENROLL,
    .groups = "drop"
  ) %>%
  mutate(
    YEAR = factor(year, levels = sort(unique(dfwi$year))),
    ENROLLMENT_SIZE = case_when(
      TOTAL_ENROLL <= small_max ~ "Small",
      TOTAL_ENROLL <= medium_max ~ "Medium",
      TRUE ~ "Large"
    ),
    ENROLLMENT_SIZE = factor(ENROLLMENT_SIZE,
                             levels = c("Small", "Medium", "Large"))
  )
if (!nrow(dfw_beeswarm)) stop("No sections for selected course.")

# Map academic years to fill colors and delivery modes to outline colors.
# Add or revise mappings when an institution has different values.
year_colors <- c(
  "2020-2021" = "#320458", "2021-2022" = "#8246af",
  "2022-2023" = "#276600", "2023-2024" = "#83a83d",
  "2024-2025" = "#f2e1ff", "2025-2026" = "#808080"
)
other_years <- setdiff(as.character(unique(dfw_beeswarm$YEAR)), names(year_colors))
if (length(other_years)) year_colors <- c(year_colors,
  setNames(grDevices::hcl.colors(length(other_years), "Dark 3"), other_years))
modality_colors <- c("In-Person" = "#006723", "Online" = "#8246af",
                     "Hybrid" = "black", "Unknown" = "grey50")
other_modalities <- setdiff(unique(dfw_beeswarm$modality), names(modality_colors))
if (length(other_modalities)) modality_colors <- c(modality_colors,
  setNames(grDevices::hcl.colors(length(other_modalities), "Dark 3"), other_modalities))

beeswarm_theme <- theme_classic(base_size = 16) +
  theme(
    plot.title = element_blank(), plot.subtitle = element_blank(),
    plot.caption = element_blank(), axis.title.x = element_blank(),
    panel.background = element_rect(fill = "transparent", color = NA),
    plot.background = element_rect(fill = "transparent", color = NA),
    legend.background = element_rect(fill = "transparent", color = NA),
    legend.box.background = element_rect(fill = "transparent", color = NA)
  )
beeswarm_base <- ggplot(dfw_beeswarm, aes(x = YEAR, y = DFW_RATE)) +
  beeswarm_theme +
  scale_y_continuous(labels = scales::percent_format()) +
  coord_cartesian(ylim = c(0, 1)) +
  labs(y = "DFWI Rate")

# ---- 9. Create the longitudinal beeswarm ----
# Compare section-level DFWI rates across academic years.
# Each point is one section; fill color identifies the academic year.
dfw_longitudinal <- beeswarm_base +
  geom_beeswarm(aes(fill = YEAR), size = 5, cex = 1.4,
               priority = "density", shape = 21,
               color = "#374057", alpha = 0.90) +
  scale_fill_manual(values = year_colors) +
  guides(fill = "none")
print(dfw_longitudinal)
ggsave(file.path(output_dir, "dfw_beeswarm_longitudinal.png"),
       plot = dfw_longitudinal, dpi = 600, width = 8, height = 4.5,
       units = "in", bg = "transparent")

# ---- 10. Create the enrollment-size beeswarm ----
# Point size reflects section enrollment; fill shows the size category.
# Use the size legend to compare enrollment counts across sections.
dfw_enrollment <- beeswarm_base +
  geom_beeswarm(aes(size = TOTAL_ENROLL, fill = ENROLLMENT_SIZE),
               cex = 1.4, priority = "density", shape = 21,
               color = "#374057", alpha = 0.90) +
  scale_size_continuous(range = c(2, 7), name = "Section enrollment") +
  scale_fill_manual(values = c("Small" = "#f2e1ff",
                               "Medium" = "#8246af", "Large" = "#320458"),
                    name = "Enrollment size") +
  theme(legend.position = "right")
print(dfw_enrollment)
ggsave(file.path(output_dir, "dfw_beeswarm_enrollment.png"),
       plot = dfw_enrollment, dpi = 600, width = 10, height = 5.5,
       units = "in", bg = "transparent")

# ---- 11. Create the enrollment-size and modality beeswarm ----
# Point size shows enrollment and outline color identifies modality.
# In-Person = green, Online = purple, Hybrid = black by default.
# Grey fill keeps the modality outlines easy to distinguish.
dfw_enrollment_modality <- beeswarm_base +
  geom_beeswarm(aes(size = TOTAL_ENROLL, color = modality),
               cex = 1.4, priority = "density", shape = 21,
               fill = "grey75", stroke = 1.7, alpha = 0.90) +
  scale_size_continuous(range = c(2, 7), name = "Section enrollment") +
  scale_color_manual(values = modality_colors, name = "Modality") +
  theme(legend.position = "right")
print(dfw_enrollment_modality)
ggsave(file.path(output_dir, "dfw_beeswarm_enrollment_modality.png"),
       plot = dfw_enrollment_modality, dpi = 600, width = 10, height = 5.5,
       units = "in", bg = "transparent")

# ---- 12. Export quality-check tables ----
# Review these CSV files to confirm the top courses, quadrant statistics,
# and selected-course section records before using figures in a report.
write.csv(dfw_top_courses, file.path(output_dir, "dfw_top_10_QC.csv"), row.names = FALSE)
write.csv(dfw_top_bysection_sd, file.path(output_dir, "dfw_quadrant_QC.csv"), row.names = FALSE)
write.csv(dfw_beeswarm, file.path(output_dir, "dfw_beeswarm_QC.csv"), row.names = FALSE)
message("Five DFWI plots and QC tables saved to: ", output_dir)
