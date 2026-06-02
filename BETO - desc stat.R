rm(list=ls()) #Erase workspace
library(rstudioapi)
library(dplyr)
library(ggplot2)
library(boot)
library(purrr)
library(tidyr)
setwd(dirname(getActiveDocumentContext()$path)) #set file location as working directory

dt <- read.csv("BETO - MDCA Consolidated.csv", row.names = 1, check.names = FALSE)
dt[31:36,] <- dt[31:36,]/20
group_cols <- colnames(dt)

n_bootstraps <- 1000

all_rows_summary <- map_dfr(1:nrow(dt), function(.x) {
  row_data <- as.numeric(dt[.x, ])
  
  boot_means <- replicate(n_bootstraps, {
    mean(sample(row_data, replace = TRUE))
  })
  
  tibble(
    Variable = rownames(dt)[.x],
    mean = mean(boot_means),
    lower_95 = quantile(boot_means, 0.025),
    upper_95 = quantile(boot_means, 0.975)
  )
})

c_summary <- all_rows_summary[1:30, ]
rs_summary <- all_rows_summary[31:36, ]

print("Bootstrap Results for 'C' Group Variables (Rows 1-30)")
print(c_summary)

cat("\n\n")

print("Bootstrap Results for 'RS' Group Variables (Rows 31-36)")
print(rs_summary)

c_summary$Variable <- factor(c_summary$Variable, levels = c_summary$Variable)

# 1. Extract 'C' group and 'O' number for proper grouping and ordering
c_summary_processed <- c_summary %>%
  mutate(
    # Extract the 'C' part (e.g., C1, C2)
    c_group_raw = sub("(C[0-9]+)O[0-9]+", "\\1", Variable),
    # Extract the 'O' number (e.g., 1, 2)
    o_number = as.numeric(sub("C[0-9]+O([0-9]+)", "\\1", Variable))
  ) %>%
  # 2. Create a new factor variable with custom labels for faceting
  mutate(
    c_group_label = factor(c_group_raw,
                           levels = c("C1", "C2", "C3", "C4", "C5", "C6"), # Ensure correct order
                           labels = c("Cost", "Ease of Testing", "Speed/Timeliness",
                                      "Performance", "Data Interpretation", "Generality"))
  ) %>%
  # Arrange the data for consistent plotting order
  arrange(c_group_raw, o_number) # Still arrange by raw for internal consistency

# Now, create the line plot with faceting using the new label variable
c_plot_faceted <- ggplot(c_summary_processed, aes(x = o_number, y = mean, group = 1)) +
  geom_line(linewidth = 1, colour = "steelblue") +
  geom_point(size = 3, colour = "steelblue") +
  geom_errorbar(
    aes(ymin = lower_95, ymax = upper_95),
    width = 0.2,
    colour = "black",
    alpha = 0.9,
    linewidth = 0.8
  ) +
  labs(
    title = "Sub-criteria scores",
    subtitle = "Mean values with 95% confidence intervals",
    x = "Option Number",
    y = "Option Weighting"
  ) +
  scale_x_continuous(breaks = unique(c_summary_processed$o_number)) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 0, hjust = 0.5),
    panel.grid.major.x = element_line(colour = "grey90", linetype = "dashed"),
    strip.text = element_text(face = "bold") # Make facet titles bold for clarity
  ) +
  # --- Use the new c_group_label for faceting ---
  facet_wrap(~ c_group_label, scales = "free_y", ncol = 3)

print(c_plot_faceted)

rs_summary$Variable <- factor(rs_summary$Variable, levels = rs_summary$Variable)

# Assuming rs_summary is already created from your previous code

# Define the original variable names and their desired labels
# Make sure these lists match the order of your 'Variable' in rs_summary initially
original_rs_variables <- c("RS - C", "RS - EoT", "RS - S/T", "RS - P", "RS - DI", "RS - G")
custom_rs_labels <- c("Cost", "Ease of Testing", "Speed/Timeliness",
                      "Performance", "Data Interpretation", "Generality")

# Create a named vector for easy lookup of custom labels based on original variable names
label_lookup <- setNames(custom_rs_labels, original_rs_variables)

# 1. Order the data by 'mean' in descending order
# 2. Then, create a new factor variable for the x-axis with custom labels
rs_summary_ordered_labelled <- rs_summary %>%
  arrange(desc(mean)) %>% # Sort by mean in descending order
  mutate(
    # Create the factor for Variable_label
    # The 'levels' argument uses the 'Variable' column in its new sorted order
    # The 'labels' argument uses the lookup vector to assign the correct custom label
    Variable_label = factor(Variable,
                            levels = Variable, # Use the Variable column (now sorted by mean) as levels
                            labels = label_lookup[Variable] # Apply custom labels based on the sorted Variable names
    )
  )

rs_summary_ordered_labelled$mean <-  rs_summary_ordered_labelled$mean * 100
rs_summary_ordered_labelled$lower_95 <-  rs_summary_ordered_labelled$lower_95 * 100
rs_summary_ordered_labelled$upper_95 <-  rs_summary_ordered_labelled$upper_95 * 100

rs_plot <- ggplot(rs_summary_ordered_labelled, aes(x = Variable_label, y = mean)) +
  geom_bar(stat = "identity", fill = "tomato3", alpha = 0.8) +
  geom_errorbar(
    aes(ymin = lower_95, ymax = upper_95),
    width = 0.4,
    colour = "black",
    alpha = 0.9,
    linewidth = 0.8
  ) +
  labs(
    title = "Criteria Scoring",
    subtitle = "Mean values with 95% confidence intervals",
    x = "Relative Score of Criteria",
    y = "Mean Value (%)"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 12),
    axis.text.y = element_text(size = 12),
    axis.title.x = element_text(size = 14),
    axis.title.y = element_text(size = 14),
    plot.title = element_text(size = 18),
    plot.subtitle = element_text(size = 14)
  )

print(rs_plot)
