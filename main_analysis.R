survey_data <- read.csv("surf_data/sch_level_surf_data.csv",
                        colClasses = c(DESE.School.Code = "character"))
  
# Source analysis functions
source("analysis_did.R")

# Merge with distance panel
merged_data <- merge_survey_with_distances(survey_data)

# Visualize cross-sectional relationship between distance and cannabis use
ggplot(merged_data |> filter(year_spring == 2024), 
       aes(x = distance_miles, y = anyCNN.Past31)) + 
  geom_point() + geom_smooth() + 
  theme_minimal() + ggtitle("School Cannabis Use and Distance to Dispensaries") + 
  labs(y = "Proportion Students Reporting MJ Use (past month)", 
       x = "Miles to Nearest Dispensary")

multi_results <- fit_did_multiple_thresholds(merged_data, 1:25)
print(multi_results$comparison_plot)
write_csv(multi_results$summary, 'did_results_by_distance.csv')