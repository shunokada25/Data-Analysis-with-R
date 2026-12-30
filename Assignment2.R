# EEG data from Teicher et al. (2023), PLOS ONE, 18(8), e0273269.
# Paper: https://doi.org/10.1371/journal.pone.0273269
# Eyes open (S6): https://doi.org/10.1371/journal.pone.0273269.s007
# Eyes closed (S7): https://doi.org/10.1371/journal.pone.0273269.s008

# Run Assignment1.R first to create the cleaned data.
library(tidyverse)
Long_Data <- read_csv("data/Long_Data.csv")

# Mean (SD)
Mean_SD_Long <- Long_Data |>
  group_by(Region, Band, Condition, Status) |>
  summarize(
    across(
      .col = Power,
      .fns = ~ paste0(
        round(mean(.x), 2),
        " (",
        round(sd(.x), 2),
        ")"
      )
    ),
    N = n()
  )


#1

Mean_SD_Table <- Mean_SD_Long |>
  ungroup() |>
  pivot_wider(
    names_from = Status,
    values_from = c(Power)
  )


#2 Arraging by how i want it to be

Mean_SD_Table <- Mean_SD_Table |>
  arrange(Region, Band, Condition)


#3 only once
Mean_SD_Table_2 <- Mean_SD_Table |>
  mutate(
    Band = replace(Band, duplicated(paste0(Region, Band)), ""),
    Region = replace(Region, duplicated(Region), "")
  )

#4
Mean_SD_Table_2 <- Mean_SD_Table_2 |>
  add_row(
    pre = paste0(strrep("\u00A0", 25), "Mean"),
    pst = paste0("(SD)", strrep("\u00A0", 25)),
    .before = 1
  )


#5
Mean_SD_Table_2 <- Mean_SD_Table_2 |>
  select(Region, Band, Condition, pre, pst, N) |>
  rename(`Power Before` = pre,
         `Power After` = pst)


#
#
#
# Meidan [Minimum - Maximum]
#
#
#
#


# Median [Minimum-Maximum]
Median_Long <- Long_Data |>
  group_by(Region, Band, Condition, Status) |>
  summarize(
    across(
      .col = Power,
      .fns = ~ paste0(
        round(median(.x), 2),
        " [",
        round(min(.x), 2),
        " - ",
        round(max(.x),2),
        "]"
      )
    ),
    N = n()
  )


#6

Median_Table <- Median_Long |>
  ungroup() |>
  pivot_wider(
    names_from = Status,
    values_from = c(Power)
  )


#7 Arraging by how i want it to be

Median_Table <- Median_Table |>
  arrange(Region, Band, Condition)


#8 only once
Median_Table_2 <- Median_Table |>
  mutate(
    Band = replace(Band, duplicated(paste0(Region, Band)), ""),
    Region = replace(Region, duplicated(Region), "")
  )


#9
Median_Table_2 <- Median_Table_2 |>
  add_row(
    pre = paste0(strrep("\u00A0", 25), "Median"),
    pst = paste0("[Min - Max]", strrep("\u00A0", 25)),
    .before = 1
  )


#10
Median_Table_2 <- Median_Table_2 |>
  select(Region, Band, Condition, pre, pst, N) |>
  rename(`Power Before` = pre,
         `Power After` = pst)


#
#
#
#
#  LED Usage
#
#
#
#

# LED Mean
LED_Usage_Mean <- Long_Data |>
  distinct(SUBJ, Per_Use) |>
  summarize(
    across(
      .cols = Per_Use,
      .fns = ~ paste0(
        round(mean(.x), 2),
        " (",
        round(sd(.x), 2),
        ")"
      )
    ),
    N = n()
  )


# LED Median
LED_Usage_Median <- Long_Data |>
  distinct(SUBJ, Per_Use) |>
  summarize(
    across(
      .col = Per_Use,
      .fns = ~ paste0(
        round(median(.x), 2),
        " [",
        round(min(.x), 2),
        " - ",
        round(max(.x),2),
        "]"
      )
    ),
    N = n()
  )


# Combine Mean an Median.
LED_Usage_Table <- LED_Usage_Mean |>
  bind_cols(LED_Usage_Median |> select(-N))


# rename
LED_Usage_Table <- LED_Usage_Table |>
  rename(
    `Mean (SD)` = Per_Use...1,
    `Median [Min-Max]` = Per_Use...3
  )


# ordering

LED_Usage_Table <- LED_Usage_Table |>
  relocate(`Mean (SD)`, `Median [Min-Max]`, N)

#
# Alternatively, use specific packages to export APA style tables.
library(flextable)
library(rempsyc)


Mean_Median_Table <- bind_rows(
  "Mean_SD" = Mean_SD_Table_2,
  "Median [Min-Max]" = Median_Table_2
)


# Create the 1st APA table
APA_Table_Final <- Mean_Median_Table |>
  ungroup() |>
  nice_table(
    title = c("Table 1", "EEG Power - Before & After LED Treatment"),
    note = "EEG power is reported as M (SD) and Median [Min–Max].
            N = number of participants.
            Power Before and Power After refer to measurements before and after LED treatment.",
    spacing = 0.95                               # vertical spacing
  )

# Preview
APA_Table_Final


APA_Table_Final <- APA_Table_Final |>
  flextable::hline(
    i = c(1, nrow(Mean_SD_Table_2) + 1),
    j = c("Power Before", "Power After")
  )


# Preview Again
APA_Table_Final


# Create the 2nd APA table (LED)
APA_Table_LED <- LED_Usage_Table |>
  ungroup() |>
  nice_table(
    title = c("Table 2", "LED Usage Descriptive Statistics"),
    note = "LED usage is reported as M (SD) and Median [Min–Max].
            LED usage represents the percentage of treatment used during the treatment period.
            N = number of participants.",
    spacing = 0.95                               # vertical spacing
  )

APA_Table_LED


# Open directly in Word
if (interactive()) print(APA_Table_Final, preview = "docx")
if (interactive()) print(APA_Table_LED, preview = "docx")
