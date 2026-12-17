library(tidyverse)


# -------------
# Read in data
# -------------

# College results data
college_results <- read_delim('COLLEGE_RESULTS_VIEW_2021.CSV', delim = '|', na = c('', 'NA', '\\N'), col_types = cols('UNIQUE_IDENTIFICATION_NUMBER_OF_THE_INSTITUTION' = 'c'))%>%
  select(-`Institution Name`, -`Institution Size Category`, -`Degree of Urbanization`, -`Sector of Institution`, -`City of Institution`)                                                                                   

# IPEDS data
ipeds <- read_csv('ipeds.csv', col_types = cols('UnitID' = 'c'))

# College scorecard data
scorecard <- read_csv('scorecard.csv', col_types = cols('UnitID' = 'c'))


# --------------------
# Merge and save data AND RENAMING VARIABLES
# --------------------

results <- college_results %>% 
  left_join(ipeds, by = c('UNIQUE_IDENTIFICATION_NUMBER_OF_THE_INSTITUTION' = 'UnitID')) %>% 
  left_join(scorecard, by = c('UNIQUE_IDENTIFICATION_NUMBER_OF_THE_INSTITUTION' = 'UnitID'))

write_csv(results, file = 'results.csv')


# -----------------
# Summarizing data
# -----------------

# # View dataframe
# View(results)
# 
# # Sort by column
# View(results %>% arrange(`Number of Bachelor Degrees Grand Total`))
# View(results %>% arrange(desc(`Number of Bachelor Degrees Grand Total`)))
# 
# # Summarize dataframe
# summary(results)
# 
# # Plot histogram for numeric variables
# hist(results$`Median Student Loan Debt (0-30,000)`)
# 
# # View counts for categorical variables
# table(results$`Institution Type`)


# --------------
# Pivoting data
# --------------

# # Select number of bachelor degrees variables
# results %>% select(contains('Number of Bachelor Degrees')) %>% names() %>% writeLines()
# 
# degrees_df <- results %>%
#   select(UNIQUE_IDENTIFICATION_NUMBER_OF_THE_INSTITUTION, `Institution Name`, matches('Number of Bachelor Degrees [^G].+ Total'))
# 
# # Regex tool: https://regex101.com/
# 
# # Remove NA rows
# degrees_df <- results %>%
#   select(UNIQUE_IDENTIFICATION_NUMBER_OF_THE_INSTITUTION, `Institution Name`, matches('Number of Bachelor Degrees [^G].+ Total')) %>%
#   filter(!is.na(`Number of Bachelor Degrees White Total`))
# 
# # Pivot wide to long
# degrees_df <- degrees_df %>%
#   pivot_longer(
#     cols = -c(UNIQUE_IDENTIFICATION_NUMBER_OF_THE_INSTITUTION, `Institution Name`),
#     names_to = 'race',
#     names_pattern = 'Number of Bachelor Degrees (.+) Total',
#     values_to = 'total'
#   )
# 
# # Pivot long to wide
# degrees_df %>%
#   pivot_wider(
#     names_from = 'race',
#     names_glue = 'Number of Bachelor Degrees {race} Total',
#     values_from = 'total'
#   ) %>%
#   View()
# 
# # More on tidy data: https://anyone-can-cook.github.io/rclass1/lectures/tidy_data/tidy_data.html
# 
# # Create bar plot
# degrees_df %>%
#   filter(`Institution Name` == 'University of California-Los Angeles') %>%
#   ggplot(aes(x = total, y = race)) +
#   geom_col() +
#   theme_minimal()


# ------------------
# Linear regression
# ------------------

# # Select net price and debt variables for low income group
# price_debt_df <- results %>%
#   select(UNIQUE_IDENTIFICATION_NUMBER_OF_THE_INSTITUTION, `Average Net Price for Students Awarded Title IV Federal Financial Aid, Income Level (0-30,000)`, `Median Student Loan Debt (0-30,000)`)
# 
# # Create scatterplot
# price_debt_df %>%
#   ggplot(aes(x = `Average Net Price for Students Awarded Title IV Federal Financial Aid, Income Level (0-30,000)`, y = `Median Student Loan Debt (0-30,000)`)) +
#   geom_point() +
#   stat_smooth(method = 'lm') +
#   xlab('Average net price') + ylab('Median debt')
# 
# # Run linear regression
# model <- lm(
#   data = price_debt_df,
#   formula = `Median Student Loan Debt (0-30,000)` ~ `Average Net Price for Students Awarded Title IV Federal Financial Aid, Income Level (0-30,000)`
# )
# 
# # View model info
# model
# summary(model)
