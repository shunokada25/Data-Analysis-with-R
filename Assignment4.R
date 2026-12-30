# EEG data from Teicher et al. (2023), PLOS ONE, 18(8), e0273269.
# Paper: https://doi.org/10.1371/journal.pone.0273269
# Eyes open (S6): https://doi.org/10.1371/journal.pone.0273269.s007
# Eyes closed (S7): https://doi.org/10.1371/journal.pone.0273269.s008

# EEG visualizations
# Run complete statements or selected sections with Ctrl+Enter.
# Install once if needed: install.packages(c("tidyverse", "ggh4x"))
library(tidyverse)

# Shared typography for all three figures. Sizes are in points.
Figure_Theme <- theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(size = 15, face = "bold"),
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10),
    strip.text = element_text(size = 11, face = "bold"),
    legend.position = "bottom",
    legend.title = element_text(size = 11, face = "bold"),
    legend.text = element_text(size = 10),
    plot.caption = element_text(size = 9, hjust = 0),
    panel.grid.minor = element_blank()
  )

# Match each participant's pre and post measurements.
Long_Data <- read_csv("data/Long_Data.csv")

Paired_Data <- Long_Data |>
  select(SUBJ, Per_Use, Region, Band, Condition, Status, Power) |>
  pivot_wider(names_from = Status, values_from = Power) |>
  arrange(SUBJ, Band, Region, Condition)

# Figure 1: Individual proportional change in EEG power
# Log2(post) - log2(pre) equals log2(post/pre): 0 means no change,
# +1 means doubled power, and -1 means halved power.
Figure_1_Data <- Paired_Data |>
  mutate(
    # Difference of logs is the log2 of the post/pre ratio.
    Log2_Ratio = log2(pst) - log2(pre),
    # A descriptive label identifies each EEG measure.
    Comparison = factor(
      paste(Band, Region, Condition, sep = " | "),
      levels = c(
        "Beta | Occipital | Open", "Beta | Occipital | Closed",
        "Beta | Frontal | Open", "Beta | Frontal | Closed",
        "Alpha | Occipital | Open", "Alpha | Occipital | Closed",
        "Alpha | Frontal | Open", "Alpha | Frontal | Closed"
      )
    )
  )

Figure_1_Summary <- Figure_1_Data |>
  group_by(Band, Region, Condition, Comparison) |>
  summarize(
    Participants = n_distinct(SUBJ),
    Decreased = sum(pst < pre),
    Increased = sum(pst > pre),
    Unchanged = sum(pst == pre),
    Mean_Log2_Ratio = mean(Log2_Ratio),
    SD_Log2_Ratio = sd(Log2_Ratio),
    .groups = "drop"
  )

Figure_1_Count_Left <- min(Figure_1_Data$Log2_Ratio) - 0.5
Figure_1_Count_Right <- max(Figure_1_Data$Log2_Ratio) + 0.5

# Group the four frontal rows together, then the four occipital
# rows. Within each group, color distinguishes alpha from beta.
Figure_1_Row_Order <- c(
  "Alpha | Frontal | Closed", "Alpha | Frontal | Open",
  "Beta | Frontal | Closed", "Beta | Frontal | Open",
  "Alpha | Occipital | Closed", "Alpha | Occipital | Open",
  "Beta | Occipital | Closed", "Beta | Occipital | Open"
)


Figure_1_Row_Labels <- c(
  "Alpha | Frontal | Closed" = "Frontal",
  "Alpha | Frontal | Open" = "",
  "Beta | Frontal | Closed" = "",
  "Beta | Frontal | Open" = "",
  "Alpha | Occipital | Closed" = "Occipital",
  "Alpha | Occipital | Open" = "",
  "Beta | Occipital | Closed" = "",
  "Beta | Occipital | Open" = ""
)


Figure_1 <- ggplot(Figure_1_Data, aes(x = Log2_Ratio, y = Comparison)) +
  geom_vline(xintercept = 0, color = "grey45", linewidth = 0.5) +
  # Place headings over the negative and positive sides of the zero line.
  annotate("text", x = min(Figure_1_Data$Log2_Ratio) / 2, y = 8.75,
           label = "Decrease", fontface = "bold", size = 11 / .pt) +
  annotate("text", x = max(Figure_1_Data$Log2_Ratio) / 2, y = 8.75,
           label = "Increase", fontface = "bold", size = 11 / .pt) +

  geom_point(data = filter(Figure_1_Data, Condition == "Closed"),
             aes(color = Band, shape = Condition),
             position = position_jitter(height = 0.17, width = 0, seed = 123),
             alpha = 1, size = 2.5) +

  geom_point(data = filter(Figure_1_Data, Condition == "Open"),
             aes(fill = Band, shape = Condition),
             position = position_jitter(height = 0.17, width = 0, seed = 123),
             color = "black", stroke = 0.45, alpha = 0.9, size = 2.5) +

  geom_point(data = Figure_1_Summary,
             aes(x = Mean_Log2_Ratio, y = Comparison),
             inherit.aes = FALSE, shape = 18, color = "black", size = 3.5) +

  geom_text(data = Figure_1_Summary,
            aes(x = Figure_1_Count_Left, y = Comparison,
                label = paste0("n=", Decreased)),
            inherit.aes = FALSE, size = 3.5) +

  geom_text(data = Figure_1_Summary,
            aes(x = Figure_1_Count_Right, y = Comparison,
                label = sprintf("n=%d   M=%+.2f   SD=%.2f",
                                Increased, Mean_Log2_Ratio, SD_Log2_Ratio)),
            inherit.aes = FALSE, size = 3.3, hjust = 0) +

  scale_color_manual(values = c(Alpha = "#0072B2", Beta = "#CC3311")) +
  scale_fill_manual(values = c(Alpha = "#0072B2", Beta = "#CC3311")) +
  scale_shape_manual(values = c(Closed = 17, Open = 21)) +

  guides(
    fill = guide_legend(override.aes = list(shape = 21, color = "black", alpha = 1)),
    shape = guide_legend(override.aes = list(fill = "grey75", color = "black", alpha = 1))
  ) +
  scale_y_discrete(limits = rev(Figure_1_Row_Order), labels = Figure_1_Row_Labels,
                   expand = expansion(add = c(0.6, 1.1))) +
  coord_cartesian(clip = "off") +

  labs(
    title = "Proportional change in EEG power",
    x = "Change EEG power (post - pre)",
    y = "Brain region",
    color = "Frequency band",
    fill = "Frequency band",
    shape = "Eye condition",
    caption = stringr::str_wrap(paste("Each dot represents a participant’s ratio of the power value between",
                    "pre-LED treatment and post-treatment. To visualize values as proportions, power values",
                    "are transformed using log2. The black diamonds represent the Mean value.",
                    "The vertical line at zero represents the point of equality,",
                    "meaning the pre- and post-treatment power values remain the same between the sessions.",
                    "Color represents the frequency band (blue for alpha and red for beta), and shape represents",
                    "the eye conditions (circle for open eyes and triangle for closed eyes).",
                    "This figure does not show participants' LED use, raising the question of whether greater use is associated with increases or decreases in EEG power."),
                    width = 100)
  ) +
  Figure_Theme +
  theme(plot.margin = margin(5.5, 170, 5.5, 5.5))

print(Figure_1)

# Figure 2: LED use by direction of change
# Each participant belongs to the increase or decrease group within
# each measure; exact pre/post ties are excluded from the comparison.
Figure_2_Directions <- Paired_Data |>
  mutate(
    Band = factor(Band, levels = c("Alpha", "Beta")),
    Region = factor(Region, levels = c("Frontal", "Occipital")),
    Condition = factor(Condition, levels = c("Closed", "Open")),
    Direction = case_when(pst > pre ~ "Increase",
                          pst < pre ~ "Decrease",
                          TRUE ~ "No change")
  )


Figure_2_Ties <- Figure_2_Directions |>
  filter(Direction == "No change")


Figure_2_Data <- Figure_2_Directions |>
  filter(Direction %in% c("Decrease", "Increase")) |>
  mutate(Direction = factor(as.character(Direction),
                            levels = c("Decrease", "Increase")))

# Welch's two-sided t-test compares mean LED use between the two groups.
# The eight p-values are unadjusted and exploratory.
Figure_2_Results <- Figure_2_Data |>
  group_by(Band, Region, Condition) |>
  group_modify(\(measure_data, measure_key) {
    increase_use <- measure_data$Per_Use[measure_data$Direction == "Increase"]
    decrease_use <- measure_data$Per_Use[measure_data$Direction == "Decrease"]

    test_result <- t.test(increase_use, decrease_use, var.equal = FALSE)

    tibble(
      Increase_N = length(increase_use),
      Decrease_N = length(decrease_use),
      Increase_Mean_LED = if (length(increase_use) > 0) mean(increase_use) else NA_real_,
      Decrease_Mean_LED = if (length(decrease_use) > 0) mean(decrease_use) else NA_real_,
      Mean_Difference = mean(increase_use) - mean(decrease_use),
      P_Value = test_result$p.value
    )
  }) |>
  ungroup() |>
  mutate(Significance = case_when(
    is.na(P_Value) ~ "Not estimable",
    P_Value < 0.001 ~ "***",
    P_Value < 0.01 ~ "**",
    P_Value < 0.05 ~ "*",
    TRUE ~ ""
  ))


print(Figure_2_Results, n = Inf, width = Inf)

# Boxes show the median and middle 50%; points show participants.
Figure_2 <- ggplot(Figure_2_Data, aes(x = Per_Use, y = Direction)) +
  geom_boxplot(aes(group = Direction), orientation = "y", width = 0.45,
               fill = "grey85", alpha = 0.7, outlier.shape = NA) +

  geom_point(data = filter(Figure_2_Data, Condition == "Closed"),
             aes(color = Band, shape = Condition),
             position = position_jitter(width = 0, height = 0.12, seed = 123),
             size = 2.5, alpha = 1) +

  geom_point(data = filter(Figure_2_Data, Condition == "Open"),
             aes(fill = Band, shape = Condition), color = "black", stroke = 0.45,
             position = position_jitter(width = 0, height = 0.12, seed = 123),
             size = 2.5, alpha = 0.9) +

  geom_text(data = Figure_2_Results, aes(x = 98, y = 1.5, label = Significance),
            inherit.aes = FALSE, hjust = 1, size = 4, fontface = "bold") +

  ggh4x::facet_nested(rows = vars(Band, Condition), cols = vars(Region)) +

  scale_color_manual(values = c(Alpha = "#0072B2", Beta = "#CC3311")) +
  scale_fill_manual(values = c(Alpha = "#0072B2", Beta = "#CC3311")) +
  scale_shape_manual(values = c(Closed = 17, Open = 21)) +
  scale_x_continuous(limits = c(0, 100), breaks = seq(0, 100, 25)) +
  scale_y_discrete(limits = c("Decrease", "Increase"), drop = FALSE) +

  guides(
    fill = guide_legend(override.aes = list(shape = 21, color = "black", alpha = 1)),
    shape = guide_legend(override.aes = list(fill = "grey75", color = "black", alpha = 1))
  ) +

  labs(
    title = "LED use and direction of EEG power change",
    x = "LED use during treatment (%)",
    y = "Direction of EEG power change",
    color = "Frequency band", fill = "Frequency band", shape = "Eye condition",
    caption = stringr::str_wrap(paste(
      "Following Figure 1, this figure asks whether participants' varying LED-use percentages relate to the direction of EEG power change.",
      "The increase and decrease groups come from Figure 1, but this figure does not show the size of their power changes.",
      "For occipital alpha with eyes open, participants with increased power had higher mean LED use than those with decreased power.",
      "Each point is one participant, and each participant has a unique value in the x-axis. Boxes show the median of LED use.",
      "Stars compare mean LED use between increase and decrease groups using two-sided Welch t-tests: * p < .05, ** p < .01, *** p < .001."
    ), width = 100)
  ) +
  Figure_Theme +
  # Band and eye condition are already identified in the legend.
  theme(strip.text.y = element_blank(), strip.background.y = element_blank())


print(Figure_2)

# Figure 3: Pre- and post-treatment power and Pearson correlations
# Pearson's r and the two-sided p-value use log2 pre and post power.
# Stars show unadjusted p-values: * < .05 and ** < .01.
Figure_3_Axis_Limits <- Paired_Data |>
  group_by(Band) |>
  summarize(Lower = min(pre, pst), Upper = max(pre, pst), .groups = "drop") |>
  pivot_longer(c(Lower, Upper), values_to = "Axis_Value")

Figure_3_Correlations <- Paired_Data |>
  group_by(Band, Condition, Region) |>
  summarize(
    Participants = n_distinct(SUBJ),
    Correlation = cor(log2(pre), log2(pst), method = "pearson"),
    .groups = "drop"
  ) |>
  left_join(
    Paired_Data |>
      group_by(Band) |>
      summarize(Axis_Lower = min(pre, pst), Axis_Upper = max(pre, pst),
                .groups = "drop"),
    by = "Band"
  )

Figure_3_Correlation_Tests <- Paired_Data |>
  group_by(Band, Region, Condition) |>
  group_modify(\(Measure_Data, Group_Key) {
    Test <- cor.test(log2(Measure_Data$pre), log2(Measure_Data$pst),
                     method = "pearson", alternative = "two.sided")
    tibble(P_Value = Test$p.value)
  }) |>
  ungroup() |>
  mutate(Significance = case_when(
    P_Value < 0.01 ~ "**",
    P_Value < 0.05 ~ "*",
    TRUE ~ ""
  ))

Figure_3_Star_Labels <- Figure_3_Correlations |>
  left_join(Figure_3_Correlation_Tests, by = c("Band", "Region", "Condition")) |>
  mutate(Label = sprintf("r = %.2f%s", Correlation, Significance))

Figure_3_Region_Label <- function(Panel_Labels) {
  list(Region = ifelse(Panel_Labels$Band == "Alpha", Panel_Labels$Region, ""))
}

Figure_3 <- ggplot(Paired_Data, aes(x = pre, y = pst, color = Band)) +
  geom_blank(data = Figure_3_Axis_Limits,
             aes(x = Axis_Value, y = Axis_Value), inherit.aes = FALSE) +
  geom_abline(intercept = 0, slope = 1, color = "black",
              linetype = "dashed", linewidth = 0.6, show.legend = FALSE) +

  geom_point(data = filter(Paired_Data, Condition == "Closed"),
             aes(shape = Condition), alpha = 1, size = 2.5) +

  geom_point(data = filter(Paired_Data, Condition == "Open"),
             aes(fill = Band, shape = Condition), color = "black",
             stroke = 0.45, alpha = 0.9, size = 2.5) +
  # Both axes are log2-scaled, so this line fits the relationship
  # between log2 pre and log2 post power within each panel.
  # Draw a wider black line first, then the band-colored line on
  # top, leaving a black outline around each fitted regression.

  geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
              color = "black", linewidth = 1.6, show.legend = FALSE) +

  geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
              linewidth = 0.8, show.legend = FALSE) +

  geom_label(data = Figure_3_Star_Labels,
             aes(x = Axis_Lower, y = Axis_Upper, label = Label), inherit.aes = FALSE,
             hjust = -0.1, vjust = 1.1, size = 3.2, fontface = "bold",
             color = "black", fill = NA, linewidth = 0) +

  facet_wrap(vars(Band, Condition, Region), scales = "free", ncol = 4,
             labeller = Figure_3_Region_Label) +

  scale_color_manual(values = c(Alpha = "#0072B2", Beta = "#CC3311")) +
  scale_fill_manual(values = c(Alpha = "#0072B2", Beta = "#CC3311")) +
  scale_shape_manual(values = c(Closed = 17, Open = 21)) +

  guides(
    fill = guide_legend(override.aes = list(shape = 21, color = "black", alpha = 1)),
    shape = guide_legend(override.aes = list(fill = "grey75", color = "black", alpha = 1))
  ) +
  scale_x_continuous(trans = "log2") +
  scale_y_continuous(trans = "log2") +

  labs(
    title = "EEG power before and after treatment: correlation tests",
    x = "Pre-LED EEG power (log2 scale)",
    y = "Post-LED EEG power (log2 scale)",
    color = "Frequency band",
    fill = "Frequency band",
    shape = "Eye condition",
    caption = stringr::str_wrap(paste(
      "Each dot represents a participant's pre- and post-LED treatment power values.",
      "Power values are displayed on log2 scales to show their wide range more clearly; axis ranges differ by band.",
      "The colored lines represent linear relationships, and the dashed line represents equal pre and post values.",
      "Color represents the frequency band (blue for alpha and red for beta), and shape represents the eye condition",
      "(circle for open eyes and triangle for closed eyes). The r value represents the Pearson correlation.",
      "Stars indicate whether the correlation differs from zero (* p < .05; ** p < .01)."
    ), width = 100)
  ) +
  Figure_Theme +
  theme(aspect.ratio = 1)

print(Figure_3)
