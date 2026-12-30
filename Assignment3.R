# EEG data from Teicher et al. (2023), PLOS ONE, 18(8), e0273269.
# Paper: https://doi.org/10.1371/journal.pone.0273269
# Eyes open (S6): https://doi.org/10.1371/journal.pone.0273269.s007
# Eyes closed (S7): https://doi.org/10.1371/journal.pone.0273269.s008

# ============================================================
# APA Tables 1 and 2
# Descriptive statistics for EEG power and LED usage
# ============================================================

# Install these packages once if they are not already installed:
# install.packages(c("tidyverse", "rempsyc", "flextable", "officer"))

library(tidyverse)
library(rempsyc)
library(flextable)


# ============================================================
# 1. Import the data
# ============================================================

# Run Assignment1.R first to create the cleaned data.
Long_Data <- read_csv(
  "data/Long_Data.csv",
  show_col_types = FALSE
)


# ============================================================
# 2. Calculate descriptive statistics for EEG power
# ============================================================

# Calculate statistics separately for each combination of
# region, band, condition, and measurement time.
#
# n_distinct(SUBJ) counts participants rather than data rows.
EEG_Summary <- Long_Data |>
  group_by(Region, Band, Condition, Status) |>
  summarize(
    Mean = mean(Power),
    SD = sd(Power),
    Median = median(Power),
    Min = min(Power),
    Max = max(Power),
    N = n_distinct(SUBJ),
    .groups = "drop"
  )


# ============================================================
# 3. Prepare the mean and standard deviation section
# ============================================================

Mean_SD_Table <- EEG_Summary |>
  mutate(
    # Combine the mean and SD into one value for the table.
    Power = paste0(
      round(Mean, 2),
      " (",
      round(SD, 2),
      ")"
    )
  ) |>
  select(Region, Band, Condition, Status, Power, N) |>
  pivot_wider(
    names_from = Status,
    values_from = Power
  ) |>
  arrange(Region, Band, Condition) |>
  mutate(
    # Show each region and band only on its first row.
    Band = replace(Band, duplicated(paste(Region, Band)), ""),
    Region = replace(Region, duplicated(Region), "")
  ) |>
  select(
    Region,
    Band,
    Condition,
    `Power Before` = pre,
    `Power After` = pst,
    N
  ) |>
  add_row(
    # Add the section label above the two power columns.
    `Power Before` = paste0(strrep("\u00A0", 25), "Mean"),
    `Power After` = paste0("(SD)", strrep("\u00A0", 25)),
    .before = 1
  )


# ============================================================
# 4. Prepare the median and range section
# ============================================================

Median_Range_Table <- EEG_Summary |>
  mutate(
    # Combine the median, minimum, and maximum into one value.
    Power = paste0(
      round(Median, 2),
      " [",
      round(Min, 2),
      " - ",
      round(Max, 2),
      "]"
    )
  ) |>
  select(Region, Band, Condition, Status, Power, N) |>
  pivot_wider(
    names_from = Status,
    values_from = Power
  ) |>
  arrange(Region, Band, Condition) |>
  mutate(
    Band = replace(Band, duplicated(paste(Region, Band)), ""),
    Region = replace(Region, duplicated(Region), "")
  ) |>
  select(
    Region,
    Band,
    Condition,
    `Power Before` = pre,
    `Power After` = pst,
    N
  ) |>
  add_row(
    `Power Before` = paste0(strrep("\u00A0", 25), "Median"),
    `Power After` = paste0("[Min - Max]", strrep("\u00A0", 25)),
    .before = 1
  )


# ============================================================
# 5. Combine the two sections of Table 1
# ============================================================

Table_1_Data <- bind_rows(
  Mean_SD_Table,
  Median_Range_Table
)

# ============================================================
# 6. Format Table 1
# ============================================================

APA_Table_1 <- Table_1_Data |>
  nice_table(
    title = c(
      "Table 1",
      "EEG Power - Before & After LED Treatment"
    ),
    note = paste(
      "EEG power is reported as M (SD) and Median [Min–Max].",
      "N = number of participants.",
      "Power Before and Power After refer to measurements before",
      "and after LED treatment.",
      sep = "\n"
    ),
    spacing = 0.95
  ) |>
  flextable::hline(
    # Add a line beneath each section label, across the two
    # power columns, as in the reference table.
    i = c(1, nrow(Mean_SD_Table) + 1),
    j = c("Power Before", "Power After")
  )


# ============================================================
# 7. Calculate LED usage statistics for Table 2
# ============================================================

# Each participant appears in multiple EEG rows. Keep one
# usage value per participant so participants are not counted
# repeatedly.
LED_Usage <- Long_Data |>
  distinct(SUBJ, Per_Use)

# Stop if a participant has more than one distinct usage value.
if (any(duplicated(LED_Usage$SUBJ))) {
  stop(
    "At least one participant has more than one LED usage value. ",
    "Check Per_Use before creating Table 2."
  )
}

Table_2_Data <- LED_Usage |>
  summarize(
    `Mean (SD)` = paste0(
      round(mean(Per_Use), 2),
      " (",
      round(sd(Per_Use), 2),
      ")"
    ),
    `Median [Min-Max]` = paste0(
      round(median(Per_Use), 2),
      " [",
      round(min(Per_Use), 2),
      " - ",
      round(max(Per_Use), 2),
      "]"
    ),
    N = n()
  )


# ============================================================
# 8. Format Table 2
# ============================================================

APA_Table_2 <- Table_2_Data |>
  nice_table(
    title = c(
      "Table 2",
      "LED Usage Descriptive Statistics"
    ),
    note = paste(
      "LED usage is reported as M (SD) and Median [Min–Max].",
      "LED usage represents the percentage of treatment used",
      "during the treatment period.",
      "N = number of participants.",
      sep = "\n"
    ),
    spacing = 0.95
  )


# ============================================================
# 9. Display the tables
# ============================================================

# Open each formatted table in a Word preview.
if (interactive()) print(APA_Table_1, preview = "docx")
if (interactive()) print(APA_Table_2, preview = "docx")


# ============================================================
# 10. Combine EEG power and LED usage into one APA table
# ============================================================

# Use six general-purpose columns to construct the table.
# Panel B will have its own headings, separate from Panel A.
Combined_Columns <- c(
  "Column_1", "Column_2", "Column_3",
  "Column_4", "Column_5", "Column_6"
)

# Create the panel titles and EEG column headings.
Panel_A_Title <- tibble(
  Column_1 = "Panel A: EEG power",
  Column_2 = "",
  Column_3 = "",
  Column_4 = "",
  Column_5 = "",
  Column_6 = ""
)

EEG_Headings <- tibble(
  Column_1 = "Region",
  Column_2 = "Band",
  Column_3 = "Condition",
  Column_4 = "Power Before",
  Column_5 = "Power After",
  Column_6 = "N"
)

Mean_SD_Title <- tibble(
  Column_1 = "",
  Column_2 = "",
  Column_3 = "",
  Column_4 = "Mean (SD)",
  Column_5 = "",
  Column_6 = ""
)

Median_Range_Title <- tibble(
  Column_1 = "",
  Column_2 = "",
  Column_3 = "",
  Column_4 = "Median [Min - Max]",
  Column_5 = "",
  Column_6 = ""
)

Panel_B_Title <- tibble(
  Column_1 = "Panel B: LED usage during the treatment period",
  Column_2 = "",
  Column_3 = "",
  Column_4 = "",
  Column_5 = "",
  Column_6 = ""
)

LED_Headings <- tibble(
  Column_1 = "Mean (SD)",
  Column_2 = "",
  Column_3 = "Median [Min - Max]",
  Column_4 = "",
  Column_5 = "",
  Column_6 = "N"
)


# The existing EEG tables already contain their results.
# Remove their first rows because those rows contain section
# labels that will be replaced with the clear labels above.
Mean_SD_Rows <- Mean_SD_Table |>
  slice(-1) |>
  set_names(Combined_Columns) |>
  mutate(
    across(everything(), as.character),
    across(everything(), ~ replace_na(.x, ""))
  )

Median_Range_Rows <- Median_Range_Table |>
  slice(-1) |>
  set_names(Combined_Columns) |>
  mutate(
    across(everything(), as.character),
    across(everything(), ~ replace_na(.x, ""))
  )


# Place LED results beneath their own headings. They are not
# assigned to an EEG region, band, condition, or time point.
LED_Rows <- Table_2_Data |>
  transmute(
    Column_1 = `Mean (SD)`,
    Column_2 = "",
    Column_3 = `Median [Min-Max]`,
    Column_4 = "",
    Column_5 = "",
    Column_6 = as.character(N)
  )


# Stack the sections in the order they should appear.
Combined_Table_Data <- bind_rows(
  Panel_A_Title,
  EEG_Headings,
  Mean_SD_Title,
  Mean_SD_Rows,
  Median_Range_Title,
  Median_Range_Rows,
  Panel_B_Title,
  LED_Headings,
  LED_Rows
)


# Identify the rows that need special formatting. Calculating
# their positions keeps the code readable if the number of EEG
# result rows changes.
Mean_Title_Row <- 3
Median_Title_Row <- Mean_Title_Row + 1 + nrow(Mean_SD_Rows)
Panel_B_Row <- Median_Title_Row + 1 + nrow(Median_Range_Rows)
LED_Heading_Row <- Panel_B_Row + 1
LED_Result_Row <- Panel_B_Row + 2

# Only the two panel titles should span the full table width.
Full_Width_Rows <- c(1, Panel_B_Row)


# Create one table with one number, one title, and one note.
APA_Combined_Table <- Combined_Table_Data |>
  flextable(
    col_keys = Combined_Columns
  ) |>
  # The panel-specific headings are in the table body, so
  # remove the generic column names from the header.
  delete_part(part = "header") |>
  add_header_lines(
    values = "EEG Power Before and After Treatment and LED Usage"
  ) |>
  add_header_lines(
    values = "Table 1"
  ) |>
  add_footer_lines(
    values = paste(
      "Note. Panel A reports EEG power before and after treatment",
      "as M (SD) and median [minimum–maximum].",
      "Panel B summarizes LED usage across participants as M (SD)",
      "and median [minimum–maximum]. Each participant has one",
      "usage value: the percentage of treatment used between",
      "recordings, independent of recording time and eye condition.",
      "N = number of participants."
    )
  ) |>
  theme_booktabs() |>
  fontsize(size = 11, part = "all") |>
  bold(i = 1, part = "header") |>
  italic(i = 2, part = "header") |>
  bold(i = c(1, Panel_B_Row), part = "body") |>
  italic(i = c(Mean_Title_Row, Median_Title_Row), part = "body") |>
  # Merge each panel title across the full table width.
  merge_h_range(
    i = Full_Width_Rows,
    j1 = "Column_1",
    j2 = "Column_6",
    part = "body"
  ) |>

  # Merge the two power columns separately in each EEG section
  # label row. The labels remain separate from the Region column.
  merge_h_range(
    i = c(Mean_Title_Row, Median_Title_Row),
    j1 = "Column_4",
    j2 = "Column_5",
    part = "body"
  ) |>
  # Merge the first two columns separately in each LED row.
  merge_h_range(
    i = c(LED_Heading_Row, LED_Result_Row),
    j1 = "Column_1",
    j2 = "Column_2",
    part = "body"
  ) |>

  # Merge columns 3 through 5 separately in each LED row.
  merge_h_range(
    i = c(LED_Heading_Row, LED_Result_Row),
    j1 = "Column_3",
    j2 = "Column_5",
    part = "body"
  ) |>
  align(
    j = c("Column_4", "Column_5", "Column_6"),
    align = "center",
    part = "body"
  ) |>
  align(
    i = c(LED_Heading_Row, LED_Result_Row),
    j = c("Column_1", "Column_3", "Column_6"),
    align = "center",
    part = "body"
  ) |>
  align(
    i = Full_Width_Rows,
    align = "left",
    part = "body"
  ) |>
  # Center the EEG section labels over the two power columns.
  align(
    i = c(Mean_Title_Row, Median_Title_Row),
    j = "Column_4",
    align = "center",
    part = "body"
  ) |>

  # Draw lines above and below the EEG and LED headings.
  # hline() places a line below the specified row, so the panel
  # title rows provide the lines above the headings.
  hline(
    i = c(1, 2, Panel_B_Row, LED_Heading_Row),
    border = officer::fp_border(color = "black", width = 0.75),
    part = "body"
  ) |>

  # As in the original EEG table, add a line below each
  # descriptive-statistics label across the two power columns.
  hline(
    i = c(Mean_Title_Row, Median_Title_Row),
    j = c("Column_4", "Column_5"),
    border = officer::fp_border(color = "black", width = 0.75),
    part = "body"
  ) |>
  # Widths are in inches. Give the EEG power columns enough
  # space for the longer median [minimum - maximum] values.
  width(j = "Column_1", width = 1.20) |>
  width(j = "Column_2", width = 0.85) |>
  width(j = "Column_3", width = 1.00) |>
  width(j = "Column_4", width = 2.25) |>
  width(j = "Column_5", width = 2.25) |>
  width(j = "Column_6", width = 0.50) |>

  # Keep the normal spacing throughout the table.
  padding(
    padding.top = 3,
    padding.bottom = 3,
    part = "body"
  ) |>

  # Add extra space before the Panel B title.
  padding(
    i = Panel_B_Row,
    padding.top = 16,
    part = "body"
  ) |>

  # Fixed layout preserves the column widths specified above.
  set_table_properties(layout = "fixed")


# Open the combined table in a Word preview.
if (interactive()) print(APA_Combined_Table, preview = "docx")


# ============================================================
# Validate EEG power summary statistics
# ============================================================

# Change these selections to inspect another row in the table.
Selected_Region <- "Frontal"
Selected_Band <- "Alpha"
Selected_Condition <- "Open"
Selected_Status <- "pre"


# ============================================================
# 1. Select and display the participant values
# ============================================================

Selected_EEG_Data <- Long_Data |>
  filter(
    Region == Selected_Region,
    Band == Selected_Band,
    Condition == Selected_Condition,
    Status == Selected_Status
  ) |>
  arrange(Power) |>
  select(SUBJ, Power)

if (nrow(Selected_EEG_Data) == 0) {
  stop("No observations match the selected combination.")
}

cat(
  "\nSelected EEG data:",
  "\nRegion:", Selected_Region,
  "\nBand:", Selected_Band,
  "\nCondition:", Selected_Condition,
  "\nStatus:", Selected_Status,
  "\n\n"
)

# Print all participant IDs and their unrounded power values.
print(Selected_EEG_Data, n = Inf)

Participant_Count <- Selected_EEG_Data |>
  summarize(N = n_distinct(SUBJ))

cat("\nNumber of participants:", Participant_Count$N, "\n")


# ============================================================
# 2. Calculate the statistics manually
# ============================================================

# Extract the sorted power values for the calculations below.
Power_Values <- Selected_EEG_Data$Power
Number_of_Values <- length(Power_Values)

if (Number_of_Values < 2) {
  stop("At least two power values are needed to calculate SD.")
}

# Mean = sum of the values divided by the number of values.
Manual_Mean <- sum(Power_Values) / Number_of_Values

# Sample SD = square root of the sum of squared differences
# from the mean, divided by the number of values minus one.
Manual_SD <- sqrt(
  sum((Power_Values - Manual_Mean)^2) /
    (Number_of_Values - 1)
)

# The values are already sorted. For an odd number of values,
# take the middle one; for an even number, average the middle two.
if (Number_of_Values %% 2 == 1) {
  Middle_Position <- (Number_of_Values + 1) / 2
  Manual_Median <- Power_Values[Middle_Position]
} else {
  Lower_Middle <- Number_of_Values / 2
  Upper_Middle <- Lower_Middle + 1

  Manual_Median <- (
    Power_Values[Lower_Middle] + Power_Values[Upper_Middle]
  ) / 2
}

# Because the values are sorted, the first and last values
# are the minimum and maximum.
Manual_Min <- Power_Values[1]
Manual_Max <- Power_Values[Number_of_Values]


# ============================================================
# 3. Find the matching row in the existing EEG summary
# ============================================================

Selected_Summary <- EEG_Summary |>
  filter(
    Region == Selected_Region,
    Band == Selected_Band,
    Condition == Selected_Condition,
    Status == Selected_Status
  )

if (nrow(Selected_Summary) != 1) {
  stop("Expected exactly one matching row in EEG_Summary.")
}


# ============================================================
# 4. Compare the manual calculations with EEG_Summary
# ============================================================

# Round both sets of results to two decimals, just as the
# existing table code does before displaying the statistics.
Validation_Comparison <- tibble(
  Statistic = c("Mean", "SD", "Median", "Minimum", "Maximum"),
  EEG_Summary_Value = round(
    c(
      Selected_Summary$Mean,
      Selected_Summary$SD,
      Selected_Summary$Median,
      Selected_Summary$Min,
      Selected_Summary$Max
    ),
    2
  ),
  Manual_Value = round(
    c(
      Manual_Mean,
      Manual_SD,
      Manual_Median,
      Manual_Min,
      Manual_Max
    ),
    2
  )
) |>
  mutate(
    Match = EEG_Summary_Value == Manual_Value
  )

cat("\nComparison with EEG_Summary, rounded to two decimals:\n")
print(Validation_Comparison, n = Inf)
