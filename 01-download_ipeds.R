# Download downloadipeds.R & ipeds_file_list.txt from https://github.com/btskinner/downloadipeds
# Change out_dir on line 61 in downloadipeds.R and create that directory as needed
# Edit ipeds_file_list.txt to include desired files
# See IPEDS source here: https://nces.ed.gov/ipeds/datacenter/datafiles.aspx
# Run downloadipeds.R, which will download zipped data and dictionary
 

library(tidyverse)
library(readxl)


# ------------------
# Unzip IPEDS files
# ------------------

ipeds <- readLines('./ipeds_file_list.txt')
ipeds <- ipeds[ipeds != '' & !grepl('^#', ipeds)]

ipeds_data_dir <- file.path('ipeds', 'data')
ipeds_dict_dir <- file.path('ipeds', 'dictionary')

for (i in ipeds) {
  unzip(zipfile = file.path(ipeds_data_dir, paste0(i, '.zip')), exdir = ipeds_data_dir)
  unzip(zipfile = file.path(ipeds_dict_dir, paste0(i, '_Dict.zip')), exdir = ipeds_dict_dir)
}


# -------------
# Read in data
# -------------

yrs <- 2022:2020

# HD
hd <- do.call(
  bind_rows,
  lapply(yrs, function(yr) {
    read_csv(
      file.path(ipeds_data_dir, str_c('hd', yr, '.csv')),
      col_types = cols_only(
        UNITID = 'c', INSTNM = 'c', ADDR = 'c', CITY = 'c', STABBR = 'c', ZIP = 'c', FIPS = 'c',
        OPEID = 'c', OPEFLAG = 'c', WEBADDR = 'c', SECTOR = 'c', ICLEVEL = 'c', CONTROL = 'c', LOCALE = 'c',
        C15BASIC = 'c', INSTSIZE = 'c', CBSA = 'c', COUNTYCD = 'c', COUNTYNM = 'c', LONGITUD = 'n', LATITUDE = 'n'
      )
    ) %>% 
      mutate(Year = yr)
  })
)

# EFA

# EFALEVEL	1	  All students total
# EFALEVEL	2	  All students, Undergraduate total
# EFALEVEL	3	  All students, Undergraduate, Degree/certificate-seeking total
# EFALEVEL	4	  All students, Undergraduate, Degree/certificate-seeking, First-time
# EFALEVEL	5	  All students, Undergraduate, Other degree/certificate-seeking
# EFALEVEL	19	All students, Undergraduate, Other degree/certificatee-seeking, Transfer-ins
# EFALEVEL	20	All students, Undergraduate, Other degree/certificatee-seeking, Continuing
# EFALEVEL	11	All students, Undergraduate, Non-degree/certificate-seeking
# EFALEVEL	12	All students, Graduate
# EFALEVEL	21	Full-time students total
# EFALEVEL	22	Full-time students, Undergraduate total
# EFALEVEL	23	Full-time students, Undergraduate, Degree/certificate-seeking total
# EFALEVEL	24	Full-time students, Undergraduate, Degree/certificate-seeking, First-time
# EFALEVEL	25	Full-time students, Undergraduate, Degree/certificate-seeking, Other degree/certificate-seeking
# EFALEVEL	39	Full-time students, Undergraduate, Other degree/certificatee-seeking, Transfer-ins
# EFALEVEL	40	Full-time students, Undergraduate, Other degree/certificatee-seeking, Continuing
# EFALEVEL	31	Full-time students, Undergraduate, Non-degree/certificate-seeking
# EFALEVEL	32	Full-time students, Graduate
# EFALEVEL	41	Part-time students total
# EFALEVEL	42	Part-time students, Undergraduate total
# EFALEVEL	43	Part-time students, Undergraduate, Degree/certificate-seeking total
# EFALEVEL	44	Part-time students, Undergraduate, Degree/certificate-seeking, First-time
# EFALEVEL	45	Part-time students, Undergraduate, Degree/certificate-seeking, Other degree/certificate-seeking
# EFALEVEL	59	Part-time students, Undergraduate, Other degree/certificatee-seeking, Transfer-ins
# EFALEVEL	60	Part-time students, Undergraduate, Other degree/certificatee-seeking, Continuing
# EFALEVEL	51	Part-time students, Undergraduate, Non-degree/certificate-seeking
# EFALEVEL	52	Part-time students, Graduate

efa <- do.call(
  bind_rows,
  lapply(yrs, function(yr) {
    read_csv(
      file.path(ipeds_data_dir, str_c('ef', yr, 'a.csv')),
      col_types = cols_only(
        UNITID = 'c', EFALEVEL = 'c',
        EFTOTLT = 'n', EFTOTLM = 'n', EFTOTLW = 'n',
        EFAIANT = 'n', EFAIANM = 'n', EFAIANW = 'n',
        EFASIAT = 'n', EFASIAM = 'n', EFASIAW = 'n',
        EFBKAAT = 'n', EFBKAAM = 'n', EFBKAAW = 'n',
        EFHISPT = 'n', EFHISPM = 'n', EFHISPW = 'n',
        EFNHPIT = 'n', EFNHPIM = 'n', EFNHPIW = 'n',
        EFWHITT = 'n', EFWHITM = 'n', EFWHITW = 'n',
        EF2MORT = 'n', EF2MORM = 'n', EF2MORW = 'n',
        EFUNKNT = 'n', EFUNKNM = 'n', EFUNKNW = 'n',
        EFNRALT = 'n', EFNRALM = 'n', EFNRALW = 'n'
      )
    ) %>% 
      filter(EFALEVEL == '22') %>% 
      mutate(Year = yr)
  })
)

# SFA
sfa <- do.call(
  bind_rows,
  lapply(yrs, function(yr) {
    read_csv(
      file.path(ipeds_data_dir, str_c('sfa', str_sub(yr, 3, 4), str_sub(yr + 1, 3, 4), '.csv')),
      col_types = cols_only(
        UNITID = 'c', SCFA1N = 'n',
        
        # Average net price by income band
        NPIST2 = 'n', NPIS412 = 'n', NPIS422 = 'n', NPIS432 = 'n', NPIS442 = 'n', NPIS452 = 'n'
      )
    ) %>% 
      mutate(Year = yr)
  })
)


# -------------------------------
# Renaming column (dummy) values
# -------------------------------

get_col_values <- function(objectname, filename, varnames) {
  dict <- read_excel(file.path(ipeds_dict_dir, str_c(filename, '.xlsx')), sheet = 'Frequencies')
  
  for (v in varnames) {
    d <- dict %>% filter(varname == v)
    objectname[[v]] <- plyr::mapvalues(objectname[[v]], d$codevalue, d$valuelabel, warn_missing = F)
  }

  objectname
}

hd <- get_col_values(hd, str_c('hd', yrs[[1]]), c('SECTOR', 'LOCALE', 'C15BASIC', 'ICLEVEL', 'INSTSIZE', 'CBSA', 'COUNTYCD', 'CONTROL', 'FIPS', 'OPEFLAG'))
efa <- get_col_values(efa, str_c('ef', yrs[[1]], 'a'), 'EFALEVEL')


# ----------------------
# Renaming column names
# ----------------------

get_col_names <- function(objectname, filename) {
  dict <- read_excel(file.path(ipeds_dict_dir, str_c(filename, '.xlsx')), sheet = 'varlist')
  
  names(objectname) <- plyr::mapvalues(names(objectname), dict$varname, dict$varTitle, warn_missing = F)
  
  objectname
}

hd <- get_col_names(hd, str_c('hd', yrs[[1]]))
efa <- get_col_names(efa, str_c('ef', yrs[[1]], 'a'))
sfa <- get_col_names(sfa, str_c('sfa', str_sub(yrs[[1]] - 1, 3, 4), str_sub(yrs[[1]], 3, 4)))

names(sfa) <- str_split(names(sfa), ', ', simplify = T)[,1]  # remove years in SFA column names


# --------------------------
# Alternative: Wide dataset
# --------------------------

# Latest HD data
hd2022 <- hd %>% filter(Year == 2022)

# Wide EFA data
efa_wide <- efa %>% 
  pivot_wider(
    names_from = 'Year',
    values_from = -c('Unique identification number of the institution', 'Level of student', 'Year'),
    names_glue = '{.value} (EF{Year}A)',  # specifies naming of columns
    names_vary = 'slowest'  # specifies order of columns
  )

# Wide SFA data
sfa_wide <- sfa %>% 
  pivot_wider(
    names_from = 'Year',
    values_from = -c('Unique identification number of the institution', 'Year'),
    names_glue = '{.value} (SFA{str_c(str_sub(Year, 3, 4), str_sub(Year + 1, 3, 4))})',  # specifies naming of columns
    names_vary = 'slowest'  # specifies order of columns
  )

# Merge wide data
ipeds_wide <- hd2022 %>% 
  left_join(efa_wide, by = 'Unique identification number of the institution') %>% 
  left_join(sfa_wide, by = 'Unique identification number of the institution') %>% 
  rename(
    'UnitID' = 'Unique identification number of the institution'
  )

# Note: Using left_join() above would only include univs in HD2022
# Below are data that would be excluded
efa_wide %>% anti_join(hd2022, by = 'Unique identification number of the institution') %>% View()
sfa_wide %>% anti_join(hd2022, by = 'Unique identification number of the institution') %>% View()


# --------------------
# Merge and save data
# --------------------

ipeds <- hd %>%
  left_join(efa, by = c('Unique identification number of the institution', 'Year')) %>% 
  left_join(sfa, by = c('Unique identification number of the institution', 'Year')) %>%
  relocate(Year) %>% 
  rename(
    'UnitID' = 'Unique identification number of the institution'
  )

write_csv(ipeds, file = 'ipeds.csv')
