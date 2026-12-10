library(tidyverse)
library(ggplot2)
library(showtext)
library(ggfx)

# Load data, preserving leading zeros in OPEID
crimes_2023 <- read_csv("All Crimes - 2023.csv", col_types = cols(OPEID = col_character()))
crimes_2024 <- read_csv("All Crimes - 2024.csv", col_types = cols(OPEID = col_character()))


cornell_2023 <- crimes_2023 %>% # All violent crimes @ Cornell in 2023
  filter(OPEID == "00271100") %>%
  select(Geography, INSTNM, Total, starts_with("RAPE"), starts_with("FONDL"), 
         starts_with("ROBBE"), starts_with("AGG_A"), starts_with("BURGLA"), starts_with("VEHIC"))

print(cornell_2023)


cornell_2024 <- crimes_2024 %>% # All violent crimes @ Cornell in 2024
  filter(OPEID == "00271100") %>%
  select(Geography, INSTNM, Total, starts_with("RAPE"), starts_with("FONDL"), 
         starts_with("ROBBE"), starts_with("AGG_A"), starts_with("BURGLA"), starts_with("VEHIC"))

print(cornell_2024)


brown_2023 <- crimes_2023 %>% # All violent crimes @ Brown in 2023
  filter(OPEID == "00340100") %>%
  select(Geography, INSTNM, Total, starts_with("RAPE"), starts_with("FONDL"), 
         starts_with("ROBBE"), starts_with("AGG_A"), starts_with("BURGLA"), starts_with("VEHIC"))

# -------------------------------------------------------------------------


print(brown_2023)

brown_2024 <- crimes_2024 %>% #  # All violent crimes @ Brown in 2024
  filter(OPEID == "00340100") %>%
  select(Geography, INSTNM, Total, starts_with("RAPE"), starts_with("FONDL"), 
         starts_with("ROBBE"), starts_with("AGG_A"), starts_with("BURGLA"), starts_with("VEHIC"))

print(brown_2024)

# -------------- COMPARISONS ---------------


compare_2024 <- bind_rows(cornell_2024, brown_2024) %>%
  # No double-counting— "on-campus" calculates the ones that happen in Residence Hall, so IGNORE.
  filter(Geography != "Residence Hall") %>%
  # Group by Institution and Total Enrollment
  group_by(INSTNM, Total) %>% 
  summarize(
    Total_Rape_24 = sum(RAPE24, na.rm = TRUE),
    Total_Fondl_24 = sum(FONDL24, na.rm = TRUE),
    Total_Robbery_24 = sum(ROBBE24, na.rm = TRUE),
    Total_Agg_Assault_24 = sum(AGG_A24, na.rm = TRUE),
    Total_Burglary_24 = sum(BURGLA24, na.rm = TRUE),
    Total_Vehicle_24 = sum(VEHIC24, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  # Calculate per 1,000 students metrics
  mutate(
    Enrollment = as.numeric(Total),
    Rape_Per_1000 = (Total_Rape_24 / Enrollment) * 1000,
    Total_Violent_Crime = Total_Rape_24 + Total_Robbery_24 + Total_Agg_Assault_24,
    Violent_Crime_Per_1000 = (Total_Violent_Crime / Enrollment) * 1000,
    Total_All_Crime = Total_Violent_Crime + Total_Burglary_24 + Total_Vehicle_24,
    Total_Crime_Per_1000 = (Total_All_Crime / Enrollment) * 1000
  ) %>%
  select(INSTNM, Enrollment, Total_Rape_24, Rape_Per_1000, 
         Total_Violent_Crime, Violent_Crime_Per_1000, 
         Total_All_Crime, Total_Crime_Per_1000)

print(compare_2024)

# Non-violent Crimes

compare_2024_nonviolent <- bind_rows(cornell_2024, brown_2024) %>%
  # Prevent double-counting of dorms
  filter(Geography != "Residence Hall") %>%
  group_by(INSTNM, Total) %>% 
  summarize(
    Total_Burglary_24 = sum(BURGLA24, na.rm = TRUE),
    Total_Vehicle_24 = sum(VEHIC24, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Enrollment = as.numeric(Total),
    Total_NonViolent_Crime = Total_Burglary_24 + Total_Vehicle_24,
    NonViolent_Crime_Per_1000 = (Total_NonViolent_Crime / Enrollment) * 1000
  )


# ----------- VISUALIZATIONS --------------

font_add_google("IBM Plex Sans", "ibm_plex")
showtext_auto()
theme_set(theme_minimal(base_family = "ibm_plex"))

# 1. Reshape the data for a combined plot
plot_data <- compare_2024 %>%
  # Ensure Non-Violent crime is calculated in the main dataframe
  mutate(
    NonViolent_Crime_Per_1000 = compare_2024_nonviolent$NonViolent_Crime_Per_1000
  ) %>%
  select(INSTNM, Violent_Crime_Per_1000, NonViolent_Crime_Per_1000, Total_Crime_Per_1000) %>%
  # Pivot the data so Crime Type becomes a categorical variable
  pivot_longer(
    cols = ends_with("1000"),
    names_to = "Crime_Type",
    values_to = "Rate"
  ) %>%
  # Rename the categories for clean facet labels
  mutate(
    Crime_Type = factor(Crime_Type, 
                        levels = c("Violent_Crime_Per_1000", "NonViolent_Crime_Per_1000", "Total_Crime_Per_1000"),
                        labels = c("Violent Crime", "Non-Violent Crime", "Total Crime"))
  )

# 2. Generate the combined faceted plot (No Shadows)
ggplot(plot_data, aes(x = INSTNM, y = Rate, fill = INSTNM)) +
  geom_col(width = 0.5) + 
  facet_wrap(~ Crime_Type) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) + 
  theme_gray() + 
  labs(
    title = "\nCrime Rates Per 1000 Students @ Cornell and Brown (2024)\n", 
    x = "\nInstitution", 
    y = "Crimes Per 1000 Students", 
    caption = "Source: Campus Safety and Security, https://ope.ed.gov", 
    fill = "Key"
  ) +
  geom_text(aes(label = round(Rate, 2)), vjust = -0.5) +
  scale_fill_manual(values = c("Brown University" = "#6B5149", "Cornell University" = "#C74646")) +
  theme(
    text = element_text(family = "ibm_plex"), 
    plot.title = element_text(hjust = 0.5, face = "bold"),
    strip.text = element_text(size = 12, face = "bold"),
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank()
  )
