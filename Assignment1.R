# EEG data from Teicher et al. (2023), PLOS ONE, 18(8), e0273269.
# Paper: https://doi.org/10.1371/journal.pone.0273269
# Eyes open (S6): https://doi.org/10.1371/journal.pone.0273269.s007
# Eyes closed (S7): https://doi.org/10.1371/journal.pone.0273269.s008

# Read the two EEG supplements from Teicher et al. (2023).
library(tidyverse)

# Keep a local copy so subsequent runs can work offline.
dir.create("data", showWarnings = FALSE)
plos_url <- "https://journals.plos.org/plosone/article/file?type=supplementary&id=10.1371/journal.pone.0273269."
if (!file.exists("data/EEGOPEN.csv")) {
  download.file(paste0(plos_url, "s007"), "data/EEGOPEN.csv", mode = "wb")
}
if (!file.exists("data/EEGCLOSED.csv")) {
  download.file(paste0(plos_url, "s008"), "data/EEGCLOSED.csv", mode = "wb")
}

Eyes_Closed_Data <- read_csv("data/EEGCLOSED.csv")
Eyes_Open_Data <- read_csv("data/EEGOPEN.csv")

# Shows that there are difference in samples between eyes closed and open:
Eyes_Closed_Data |>
  group_by (Status) |>
  summarize(grp_size=n())

Eyes_Open_Data |>
  group_by (Status) |>
  summarize(grp_size=n())

# To find the missing subjects I used anti_join
Eyes_Closed_Data |>
  anti_join(Eyes_Open_Data, by = "SUBJ")


# Arranged data: all samples from pre treatment are first and post treatment later.
# Status is the name of that column
Eyes_Closed_By_Sessions <- Eyes_Closed_Data |> arrange(Status)
Eyes_Open_By_Sessions <- Eyes_Open_Data |> arrange(Status)


# See variables names to know which I need to remove
paste0(names (Eyes_Open_By_Sessions))

# Omitting the irrelevant variables I don't need for my research question
Relevant_Variables_Eyes_Closed <- Eyes_Closed_By_Sessions |>
  select(!c(Delta_Fp1:Theta_O2, Beta1_Fp1:Overall_beta_theta, Per_Use2))

Relevant_Variables_Eyes_Open <- Eyes_Open_By_Sessions |>
  select(!c(Delta_Fp1:Theta_O2, Beta1_Fp1:Overall_beta_theta, Per_Use2))


# Combine electrodes values to region value, e.g., all electrodes that in the Frontal would be average of that power band.
# First need to see the list of electrodes in the datasets (it's enough only from one of them as it the same EEG cap across all subjects)
Relevant_Variables_Eyes_Closed |>
  select(starts_with("Alpha")) |>
  names()


# Now I can combine channles for a region
Relevant_Variables_Eyes_Closed <- Relevant_Variables_Eyes_Closed |>
  mutate(

    # Alpha
    Frontal_Alpha = (Alpha_Fp1 + Alpha_Fp2 + Alpha_F7 + Alpha_F3 +
                       Alpha_Fz + Alpha_F4 + Alpha_F8) / 7,
    Occipital_Alpha = (Alpha_O1 + Alpha_O2) / 2,

    # Beta12
    Frontal_Beta12 = (Beta12_Fp1 + Beta12_Fp2 + Beta12_F7 + Beta12_F3 +
                        Beta12_Fz + Beta12_F4 + Beta12_F8) / 7,
    Occipital_Beta12 = (Beta12_O1 + Beta12_O2) / 2
  )


# Same process for the Open eyes
Relevant_Variables_Eyes_Open <- Relevant_Variables_Eyes_Open |>
  mutate(

    # Alpha
    Frontal_Alpha = (Alpha_Fp1 + Alpha_Fp2 + Alpha_F7 + Alpha_F3 +
                       Alpha_Fz + Alpha_F4 + Alpha_F8) / 7,
    Occipital_Alpha = (Alpha_O1 + Alpha_O2) / 2,

    # Beta12
    Frontal_Beta12 = (Beta12_Fp1 + Beta12_Fp2 + Beta12_F7 + Beta12_F3 +
                        Beta12_Fz + Beta12_F4 + Beta12_F8) / 7,
    Occipital_Beta12 = (Beta12_O1 + Beta12_O2) / 2
  )


# And to remove now all the variables of the electrodes that I dont need anymore
Relevant_Variables_Eyes_Closed <- Relevant_Variables_Eyes_Closed |>
  select(!c(starts_with("Alpha_"),
            starts_with("Beta12_")))

# And the same for Open eyes condition
Relevant_Variables_Eyes_Open <- Relevant_Variables_Eyes_Open |>
  select(!c(starts_with("Alpha_"),
            starts_with("Beta12_")))


# Join Eyes Closed and Open dataset to create a joined dataframe
# dropping na so only samples that have both eyes closed and eyes open will remain
Closed_and_Open_Combined <- Relevant_Variables_Eyes_Closed |>
  full_join(Relevant_Variables_Eyes_Open |> select(-Per_Use),
            by = c("SUBJ", "Status"),
            suffix = c("_Closed", "_Open")) |>
  drop_na()


# Pivot to make long format of the Closed_and_Open_Combined
Long_Data <- Closed_and_Open_Combined |>
  pivot_longer(cols = Frontal_Alpha_Closed:Occipital_Beta12_Open,
                names_to = c("Region", "Band", "Condition"),
                names_sep = "_",
                values_to = "Power")


# Just for convenient, I changes the name for Beta12 to be just Beta
Long_Data <- Long_Data |>
  mutate(
    Band = recode(Band,
                  "Beta12" = "Beta"))


# Save the cleaned data for Assignments 2–4.
write.csv(Long_Data, "data/Long_Data.csv", row.names = FALSE)

# Wide Data
Wide_Data <- Long_Data |>
  select(SUBJ, Per_Use, Region, Band, Condition, Status, Power) |>
  mutate(Power = round(Power, 2)) |>
  pivot_wider(
    names_from = c(Condition, Status),
    values_from = Power)

# Descriptives

# TRYING WITH THE WIDE FORMAT

# Mean (SD)
Mean_SD_Wide <- Wide_Data |>
  group_by(Region, Band) |>
  summarize(
    across(
      .col = -c(SUBJ, Per_Use),
      .fns = ~ paste0(
        round(mean(.x), 2),
        " (",
        round(sd(.x), 2),
        ")"
      )
    ),
    N = n()
  )


# Median [Minimum - Maximum]
Median_Min_Max_Wide <- Wide_Data |>
  group_by(Region, Band) |>
  summarize(
    across(
      .col = -c(SUBJ, Per_Use),
      .fns = ~ paste0(
        round(median(.x), 2),
        " [",
        round(min(.x), 2),
        "-",
        round(max(.x), 2),
        "]"

      )
    ),
    N = n()
  )


# Descpriptives for the LED usage
LED_Usage_Wide <- Wide_Data |>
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


# Just to make a row as a "header" for Mean:
Mean_SD_Wide_2 <- Mean_SD_Wide |>
  ungroup() |>
  mutate(
    variable = paste0("\u00A0\u00A0\u00A0", Region, " ", Band)
  ) |>
  select(variable, Closed_pre, Open_pre, Closed_pst, Open_pst, N) |>
  add_row(
    variable = "Mean (SD)",
    .before = 1
  )


# Just to make a row as a "header" for Median:
Median_Min_Max_Wide_2 <- Median_Min_Max_Wide |>
  ungroup() |>
  mutate(
    variable = paste0("\u00A0\u00A0\u00A0", Region, " ", Band)
  ) |>
  select(variable, Closed_pre, Open_pre, Closed_pst, Open_pst, N) |>
  add_row(
    variable = "Median Min Max",
    .before = 1
  )


# Just to make a row as a "header" for LED usage:
LED_Usage_Wide_2 <- LED_Usage_Wide |>
  mutate(
    variable = paste0("\u00A0\u00A0\u00A0", "Mean (SD)")
  ) |>
  select(variable, Per_Use) |>
  add_row(
    variable = "LED Usage",
    .before = 1
  )


All_Descriptives_Wide <- bind_rows(
  "Mean_SD" = Mean_SD_Wide_2,
  "Median [Min-Max]" = Median_Min_Max_Wide_2,
  "LED Usage" = LED_Usage_Wide_2
) |>
  mutate(N = as.character(N)) |>
  replace_na(list(
    Closed_pre = "",
    Closed_pst = "",
    Open_pre = "",
    Open_pst = "",
    Per_Use = "",
    N = ""
  ))


All_Descriptives_Wide


# TRYING WITH THE LONG FORMAT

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


# Just to make a row as a "header":
Mean_SD_Long_2 <- Mean_SD_Long |>
  ungroup() |>
  mutate(
    variable = paste0("\u00A0\u00A0\u00A0", Region, " ", Band)
  ) |>
  select(variable, Condition, Status, Power) |>
  pivot_wider(
    names_from = c(Condition, Status),
    values_from = Power
  ) |>
  add_row(
    variable = "Mean (SD)",
    .before = 1
  )


# Median [Minimum - Maximum]
Median_Min_Max_Long <- Long_Data |>
  group_by(Region, Band, Condition, Status) |>
  summarize(
    across(
      .col = Power,
      .fns = ~ paste0(
        round(median(.x), 2),
        " [",
        round(min(.x), 2),
        "-",
        round(max(.x), 2),
        "]"

      )
    ),
    N = n()
  )


# Just to make a row as a "header":
Median_Min_Max_Long_2 <- Median_Min_Max_Long |>
  ungroup() |>
  mutate(
    variable = paste0("\u00A0\u00A0\u00A0", Region, " ", Band)
  ) |>
  select(variable, Condition, Status, Power) |>
  pivot_wider(
    names_from = c(Condition, Status),
    values_from = Power
  ) |>
  add_row(
    variable = "Median Min Max",
    .before = 1
  )


# Descpriptives for the LED usage
LED_Usage_Long <- Long_Data |>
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


# Just to make a row as a "header":
LED_Usage_Long_2 <- LED_Usage_Long |>
  mutate(
    variable = paste0("\u00A0\u00A0\u00A0", "Mean (SD)")
  ) |>
  select(variable, Per_Use) |>
  add_row(
    variable = "LED Usage",
    .before = 1
  )


All_Descriptives_Long <- bind_rows(
  "Mean_SD" = Mean_SD_Long_2,
  "Median [Min-Max]" = Median_Min_Max_Long_2,
  "LED Usage" = LED_Usage_Long_2
) |>
  replace_na(list(
    Closed_pre = "",
    Closed_pst = "",
    Open_pre = "",
    Open_pst = "",
    Per_Use = ""
  ))

All_Descriptives_Long
