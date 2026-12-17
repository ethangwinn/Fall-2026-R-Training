# See College Scorecard source here: https://collegescorecard.ed.gov/data/
# R library to download data: https://github.com/btskinner/rscorecard
# Sign up for API key: https://api.data.gov/signup/


library(tidyverse)
library(rscorecard)


# -----------------------
# Search data dictionary
# -----------------------

# Search keyword
sc_dict('debt')

# Search by source
sc_dict('NSLDS', search_col = 'source')

# Save dictionary as dataframe
sc_dict_df <- sc_dict('.', limit = Inf, return_df = T)


# ----------------
# Fetch variables
# ----------------

# Store API key
sc_key('9WQJwcqCP7CnDNHMQQFW7PmHrWcwzhbfWMMjbpCC')

sc <- sc_init() %>% 
  sc_select(
    unitid,
    mn_earn_wne_inc1_p10, mn_earn_wne_inc1_p6, md_earn_wne_inc1_p6, md_earn_wne_inc1_p8, md_earn_wne_inc1_p10, lo_inc_debt_mdn, lo_inc_debt_n,
    hbcu, pbi, annhi, tribal, aanapii, hsi, nanti
  ) %>%
  sc_year('latest') %>%
  sc_get()

# Request multiple years of data
# sc_multiyrs <- do.call(
#   bind_rows,
#   lapply(2020:2019, function(yr) {
#     sc_init() %>%
#       sc_select(
#         unitid,
#         mn_earn_wne_inc1_p10, mn_earn_wne_inc1_p6, md_earn_wne_inc1_p6, md_earn_wne_inc1_p8, md_earn_wne_inc1_p10, lo_inc_debt_mdn, lo_inc_debt_n,
#         hbcu, pbi, annhi, tribal, aanapii, hsi, nanti
#       ) %>%
#       sc_year(yr) %>%
#       sc_get()
#   })
# )

# Add MSI variable
sc <- sc %>% 
  mutate(across(hbcu:nanti, ~if_else(.x == 1, cur_column(), NA_character_), .names = '{.col}_text')) %>%
  unite(msi, hbcu_text:nanti_text, sep = ';', remove = T, na.rm = T) %>% 
  relocate(year, .after = last_col())


# ------------------
# Edit column names
# ------------------

# Get column names from data dictionary
names(sc)

plyr::mapvalues(names(sc), sc_dict_df$varname, sc_dict_df$description, warn_missing = F)
plyr::mapvalues(names(sc), sc_dict_df$varname, sc_dict_df$source, warn_missing = F)

sc <- sc %>%
  rename(
    'UnitID' = 'unitid',
    '10 Year Mean Earnings (0-30,000)' = 'mn_earn_wne_inc1_p10',
    '6 Year Mean Earnings (0-30,000)' = 'mn_earn_wne_inc1_p6',
    '6 Year Median Earnings (0-30,000)' = 'md_earn_wne_inc1_p6',
    '8 Year Median Earnings (0-30,000)' = 'md_earn_wne_inc1_p8', 
    '10 Year Median Earnings (0-30,000)' = 'md_earn_wne_inc1_p10', 
    'Median Student Loan Debt (0-30,000)' = 'lo_inc_debt_mdn',	 
    'Number of Students in the Median Debt, Low-Income (0-30,000) Student Cohort' = 'lo_inc_debt_n' 
  )


# ----------
# Save data
# ----------

write_csv(sc, file = 'scorecard.csv')


# --------------------
# Merge and save data
# --------------------

# IPEDS data
ipeds <- read_csv('ipeds.csv', col_types = cols('UnitID' = 'c'))

# Scorecard data
sc <- read_csv('scorecard.csv', col_types = cols('UnitID' = 'c'))

results <- ipeds %>% 
  left_join(sc, by = 'UnitID')  # same scorecard data joined for each year of IPEDS data

write_csv(results, file = 'results.csv')
