#installing packages

# load library()
library(janitor)
library(lubridate)
library(dplyr)
library("readr")
library(ggplot2)
# Load the dataset and clean names for better formatting
df <- read_csv("Delta State 3rd UPDATE Line list Report on Human Rabies Outbreak_DumebiNCDC_1st_June_31st_Oct_2023 - Sheet1.csv") %>%
  clean_names()

# Data Cleaning -- converting date from character string to a real date object
df_clean <- df %>%
  mutate(
    date_of_report = dmy(date_of_report_dd_mm_yyyy),
    date_of_investigation = dmy(date_of_investigation_dd_mm_yyyy),
    date_of_birth = ymd(date_of_birth_year_month_day),
    date_of_outcome = dmy(date_of_outcome_dd_mm_yyyy)
  )

# --- Demographic Analysis: Age and Sex Distribution ---
# 1. Summary Statistics for Age
demographics_summary <- df_clean %>%
  summarise(
    total_cases = n(),
    average_age = mean(age, na.rm = TRUE),
    median_age = median(age, na.rm = TRUE),
    age_range = paste(min(age, na.rm = TRUE), "-", max(age, na.rm = TRUE))
  )

# 2. Cases by Sex
sex_cases <- df_clean %>%
  count(sex, name = "count") %>%
  mutate(percentage = (count / sum(count)) * 100)

# Print results
print("Demographic Summary:")
print(demographics_summary)

print("Cases by Sex:")
print(sex_cases)



# --- Temporal Distribution of Cases ---
# 3. Time Series Plot of Cases
temporal_cases <- df_clean %>%
  mutate(week_of_report = floor_date(date_of_report, "week")) %>%
  count(week_of_report)

# Create a plot of weekly case reports
ggplot(temporal_cases, aes(x = week_of_report, y = n)) +
  geom_line(color = "dodgerblue") +
  geom_point(color = "firebrick") +
  labs(
    title = "Weekly Reported Human Rabies Cases in Delta State",
    subtitle = "April - October 2023",
    x = "Date",
    y = "Number of Cases"
  ) +
  theme_minimal()

prophylaxis_outcome <- df_clean %>%
  count(vaccination_status, present_condition_of_person, sort = TRUE)

print("Prophylaxis Status by Patient Condition:")
print(prophylaxis_outcome)




# Create the pie chart for gender distribution
ggplot(sex_cases, aes(x = "", y = percentage, fill = sex)) +
  geom_bar(width = 1, stat = "identity") +
  coord_polar("y", start = 0) +
  geom_text(aes(label = paste0(round(percentage, 1), "%")),
            position = position_stack(vjust = 0.5), color = "white", size = 5) +
  scale_fill_manual(values = c("Female" = "#E69F00", "Male" = "#56B4E9")) +
  labs(title = "Gender Distribution of Rabies Victims") +
  theme_void() +
  theme(legend.title = element_blank(),
        plot.title = element_text(hjust = 0.5, face = "bold"))



# barchar that shows occurence per LGAs
# Count cases per LGA and sort them
# Create a bar chart of cases by LGA
lga_case_counts <- df_clean %>%
  count(responsible_lga, sort = TRUE)

ggplot(lga_case_counts, aes(x = reorder(responsible_lga, n), y = n, fill = responsible_lga)) +
  geom_bar(stat = "identity") +
  labs(
    title = "Reported Rabies Cases by LGA",
    subtitle = "Delta State, April - October 2023",
    x = "Local Government Area (LGA)",
    y = "Number of Cases"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  guides(fill = "none") # remove legend if you just want color differences



# Verify Confirmed and Fatal Cases
case_outcomes <- df_clean %>%
  summarise(
    reported_cases = n(),
    confirmed_cases = sum(case_classification == "Confirmed", na.rm = TRUE),
    fatal_cases = sum(present_condition_of_person %in% c("Dead", "Deceased"), na.rm = TRUE)
  )
print("Summary of Case Outcomes:")
print(case_outcomes)


# Verify Cases and Vaccination Status by LGA
spatial_data <- df_clean %>%
  group_by(responsible_lga) %>%
  summarise(
    total_cases = n(),
    vaccinated_cases = sum(vaccination_status == "Vaccinated", na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  arrange(desc(total_cases))
print("Total Cases and Vaccinated Cases per LGA:")
print(spatial_data)


# Age Disrtibutioplot(# Load necessary libraries
# Create age groups (bins)
age_groups <- df_clean %>%
  mutate(age_group = cut(age, breaks = c(0, 10, 20, 30, 40, 50, 60, 70, 80), right = FALSE,
                         labels = c("0-10", "11-20", "21-30", "31-40", "41-50", "51-60", "61-70", "71-80"))) %>%
  count(age_group)

# Create the bar chart
ggplot(age_groups, aes(x = age_group, y = n)) +
  geom_bar(stat = "identity", fill = "dodgerblue") +
  labs(title = "Rabies Cases by Age Group",
       x = "Age Group (Years)",
       y = "Number of Cases") +
  theme_minimal()


# Summarize case classifications and outcomes
library(ggplot2)
library(dplyr)

# Summarize case classifications and outcomes
case_summary <- df_clean %>%
  mutate(
    outcome = case_when(
      present_condition_of_person %in% c("Dead", "Deceased") ~ "Fatal",
      #errorr in column name confrimed as confirmed
      case_classification == "Confrimed case" ~ "Confirmed",
      TRUE ~ "Suspected"
    )
  ) %>%
  count(outcome) %>%
  mutate(outcome = factor(outcome, levels = c("Fatal", "Confirmed", "Suspected")))

# Create a bar chart for case classifications and outcomes
ggplot(case_summary, aes(x = outcome, y = n)) +
  geom_bar(stat = "identity", fill = "purple") +
  labs(title = "Rabies Case Classifications and Outcomes",
       x = "Outcome",
       y = "Number of Cases") +
  theme_minimal()



# shapefile   --localgvmt.shp
install.packages('tmap')
install.packages('sf')
library(sf)     # For handling spatial data (shapefiles)
library(tmap)

delta_lga_sf <- st_read("localgvmt.shp")

# --- Step 2: Prepare the rabies data for joining ---
# Assuming df_clean is already in your environment from previous steps.
# We will create a summary of cases and vaccination rates by LGA.
case_data_by_lga <- df_clean %>%
  group_by(responsible_lga) %>%
  summarise(
    total_cases = n(),
    vaccinated_cases = sum(vaccination_status == "Vaccinated", na.rm = TRUE),
    .groups = 'drop'
  )

# --- Step 3: Clean LGA names to ensure they match the shapefile ---
# This is a critical step. LGA names often have different spellings or cases.
# We will inspect and standardize them to ensure a successful join.
# Example: Convert to uppercase and replace spaces with underscores.
delta_lga_sf <- delta_lga_sf %>%
  mutate(LGA_Name = toupper(LGA_Name)) # assuming the LGA name column is 'LGA_Name'
case_data_by_lga <- case_data_by_lga %>%
  mutate(responsible_lga = toupper(responsible_lga))

# --- Step 4: Join the rabies data to the geographical data ---
# We perform a left join to add our case data to the LGA polygons.
lga_map_data <- delta_lga_sf %>%
  left_join(case_data_by_lga, by = c("LGA_Name" = "responsible_lga"))

# --- Step 5: Create the choropleth map ---
# We will create a map showing the total number of cases per LGA.
# We can also add points to represent vaccinated cases.
tmap_mode("view") # Use "view" for an interactive map or "plot" for a static image
choropleth_map <- tm_shape(lga_map_data) +
  tm_polygons("total_cases",
              style = "jenks", # Use jenks for natural breaks in data
              title = "Total Rabies Cases",
              popup.vars = c("LGA" = "LGA_Name", "Cases" = "total_cases", "Vaccinated" = "vaccinated_cases")) +
  tm_layout(title = "Spatial Distribution of Rabies Cases and Vaccination",
            title.position = c("center", "top")) +
  tm_scale_bar(position = c("left", "bottom"))

# Print the map
choropleth_map


# delta state shape file issues
lga_vaccination_data <- df_clean %>%
  count(responsible_lga, vaccination_status, sort = TRUE) %>%
  filter(!is.na(responsible_lga)) %>% # Remove any rows without an LGA
  group_by(responsible_lga) %>%
  mutate(total_cases = sum(n)) %>%
  ungroup() %>%
  arrange(desc(total_cases)) %>%
  filter(!is.na(vaccination_status))


print(lga_vaccination_data)
# Create the grouped bar chart
ggplot(lga_vaccination_data, aes(x = reorder(responsible_lga, -total_cases), y = n, fill = vaccination_status)) +
  geom_bar(stat = "identity", position = "stack") +
  labs(
    title = "Rabies Cases and Prophylaxis Status by LGA",
    subtitle = "Delta State, April - October 2023",
    x = "Local Government Area (LGA)",
    y = "Number of Cases",
    fill = "Vaccination Status"
  ) +
  scale_fill_manual(values = c("Vaccinated" = "dodgerblue", "Unvaccinated" = "firebrick", "Deceased" = "gray", "Unknown" = "orange", "NA" = "darkgray")) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))





# Unvaccinated Risk Burden (URB) Analysis and Response Efficiency Ratio (RER)
# 1. Summarize Cases, Vaccinated, and Unvaccinated counts per LGA
lga_response_summary <- df_clean %>%
  # Filter out rows where LGA is missing before grouping
  filter(!is.na(responsible_lga) & responsible_lga != "") %>%
  group_by(responsible_lga) %>%
  summarise(
    Total_Cases = n(),
    Vaccinated = sum(vaccination_status == "Vaccinated", na.rm = TRUE),
    Unvaccinated = sum(vaccination_status == "Unvaccinated", na.rm = TRUE),
    .groups = 'drop'
  )

# 2. Calculate Advanced Metrics
spatial_metrics <- lga_response_summary %>%
  mutate(
    # Unvaccinated Risk Burden (URB): Percentage of total LGA cases that were unvaccinated
    Unvaccinated_Risk_Pct = round((Unvaccinated / Total_Cases) * 100, 1),

    # Response Efficiency Ratio (RER): Percentage of total LGA cases that were successfully vaccinated
    Response_Efficiency_Pct = round((Vaccinated / Total_Cases) * 100, 1)
  ) %>%
  # Arrange by the total case count (Spatial Clustering) for clear prioritization
  arrange(desc(Total_Cases))

# Print the final table
print("Advanced Spatial and Response Efficiency Metrics by LGA:")
print(spatial_metrics)


# Load necessary libraries
library(dplyr)

# 1. Summarize Cases, Vaccinated, and Unvaccinated counts per LGA
lga_response_summary <- df_clean %>%
  # Filter out rows where LGA is missing before grouping
  filter(!is.na(responsible_lga) & responsible_lga != "") %>%
  group_by(responsible_lga) %>%
  summarise(
    Total_Cases = n(),
    # Count only documented 'Vaccinated' cases
    Vaccinated = sum(vaccination_status == "Vaccinated", na.rm = TRUE),
    # Count only documented 'Unvaccinated' cases (assuming other statuses are unknowns/pending)
    Unvaccinated = sum(vaccination_status == "Unvaccinated", na.rm = TRUE),
    .groups = 'drop'
  )

# 2. Calculate Advanced Metrics
spatial_metrics <- lga_response_summary %>%
  mutate(
    # Unvaccinated Risk Burden (URB): Percentage of total LGA cases that were unvaccinated
    Unvaccinated_Risk_Pct = round((Unvaccinated / Total_Cases) * 100, 1),

    # Response Efficiency Ratio (RER): Percentage of total LGA cases that were successfully vaccinated
    Response_Efficiency_Pct = round((Vaccinated / Total_Cases) * 100, 1)
  ) %>%
  # Arrange by the total case count (Spatial Clustering) for clear prioritization
  arrange(desc(Total_Cases))

spatial_metrics_report <- spatial_metrics %>%
  select(responsible_lga, Total_Cases, Vaccinated, Unvaccinated, Unvaccinated_Risk_Pct, Response_Efficiency_Pct)

print(spatial_metrics_report)


# Spatial Age Group Vulnerabiliy

# --- Step 1: Definnig Top 5 LGAs (The Crisis Cluster) ---
# Based on the table provided, the top 5 are:
top_5_lgas <- c("Ndokwa East", "Oshimili North", "Ughelli North", "Uvwie", "Oshimili South")

# --- Step 2: Create a Summary Table for Age and Vaccination ---
age_vax_summary <- df_clean %>%
  filter(responsible_lga %in% top_5_lgas) %>%
  mutate(
    # Classify victims into key age groups
    Age_Category = ifelse(age <= 18, "Minor (≤18 Yrs)", "Adult (>18 Yrs)")
  ) %>%
  group_by(responsible_lga, Age_Category) %>%
  summarise(
    Total_Cases = n(),
    Vaccinated_Count = sum(vaccination_status == "Vaccinated", na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  mutate(
    Vaccination_Rate = round((Vaccinated_Count / Total_Cases) * 100, 1)
  )

# --- Step 3: Visualize Age Vulnerability in Clusters (Grouped Bar Chart) ---
age_vax_plot <- ggplot(age_vax_summary, aes(x = responsible_lga, y = Vaccination_Rate, fill = Age_Category)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(
    title = "Vaccination Rate by Age Group in Top 5 Outbreak Clusters",
    subtitle = "Identifying where prophylaxis delivery fails the most",
    x = "Local Government Area (LGA)",
    y = "Vaccination Rate (%)",
    fill = "Age Category"
  ) +
  scale_fill_manual(values = c("Minor (≤18 Yrs)" = "#FF8C00", "Adult (>18 Yrs)" = "#00BFFF")) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Print the table and the plot
print("Age and Vaccination Summary in Crisis Clusters:")
print(age_vax_summary)
print(age_vax_plot)

