############ LIBRARIES
library(dplyr)       # data wrangling
library(janitor)     # clean names
library(readxl)      # read excel files


############ CARNEGIE DATA SOURCE
#### read carnegie data and select vars
# source: Longitudinal Public Data File 1973-2021  (12 June 2025)
# https://carnegieclassifications.acenet.edu/carnegie-classification/resources/?type=data-file
carnegie = read_excel('data/carnegie-historical.xlsx', sheet="CCData")
carnegie = carnegie |> select(
  UNITID, #IPEDS 6-digit Unit ID Number
  YEAR, #Year of Update
  INSTNM, #Institution Name at the time
  RecentName,  #Most recent name under which the university appeared
  STATE, #State in which institution is located
  CITY, #City in which institution is located
  CONTROL, #Financial control status
  LEVEL, #Institutional level
  GrpLabel, #Label for the group category
  NewVal, #New value that is consistent across years, noting that there are some misalignments in categories
  RSDoc, #Number of Research/Scholarship Doctorates (since 2010) and Doctorates before that
  UGFTEnr, #Full-time undergraduate fall headcount enrollment: previous year for modern updates (since 2005); average of three years for which data was available at the time for early updates
  UGPTEnr, #Part-time undergraduate fall headcount
  GRFTEnr, #Full-time graduate headcount
  GRPTEnr, #Part-time graduate headcount
  HCTTOT #Total Headcount
)

#### clean data
carnegie = clean_names(carnegie) # clean names
carnegie = carnegie |> filter(year > 2009) # filter to 2010 plus
carnegie = rename(carnegie, carnegie_year = year) # distinguish from herd year

# rename to distinguish from herd
carnegie = carnegie |> rename(carnegie_name = instnm)
carnegie = carnegie |> rename(carnegie_city = city)

# filter to doctoral only
carnegie = carnegie |> filter(grp_label == "Doctoral")
carnegie |> distinct(grp_label) # check only doctoral





############ HERD DATA SOURCE
# read data and filter
herd = read.csv('data/herd.csv')
herd = herd |> filter(year >2009) # create unique year vars
herd = rename(herd, herd_year = year) #distinguish from carnegie year

# HERD data are collected every year, carnegie data are in cycles
# create a carnegie cycle year col for herd data for fuzzy match to carnegie
herd = herd |>
  mutate(herd_carnegieCycle = case_when(
    herd_year == 1974 ~ 1973,
    herd_year == 1975 ~ 1973,
    herd_year == 1976 ~ 1976,
    herd_year == 1977 ~ 1976,
    herd_year == 1978 ~ 1976,
    herd_year == 1979 ~ 1976,
    herd_year == 1980 ~ 1976,
    herd_year == 1981 ~ 1976,
    herd_year == 1982 ~ 1976,
    herd_year == 1983 ~ 1976,
    herd_year == 1984 ~ 1976,
    herd_year == 1985 ~ 1976,
    herd_year == 1986 ~ 1976,
    herd_year == 1987 ~ 1987,
    herd_year == 1988 ~ 1987,
    herd_year == 1989 ~ 1987,
    herd_year == 1990 ~ 1987,
    herd_year == 1991 ~ 1987,
    herd_year == 1992 ~ 1987,
    herd_year == 1993 ~ 1987,
    herd_year == 1994 ~ 1994,
    herd_year == 1995 ~ 1994,
    herd_year == 1996 ~ 1994,
    herd_year == 1997 ~ 1994,
    herd_year == 1998 ~ 1994,
    herd_year == 1999 ~ 1994,
    herd_year == 2000 ~ 2000,
    herd_year == 2001 ~ 2000,
    herd_year == 2002 ~ 2000,
    herd_year == 2003 ~ 2000,
    herd_year == 2004 ~ 2000,
    herd_year == 2005 ~ 2005,
    herd_year == 2006 ~ 2005,
    herd_year == 2007 ~ 2005,
    herd_year == 2008 ~ 2005,
    herd_year == 2009 ~ 2005,
    herd_year == 2010 ~ 2010,
    herd_year == 2011 ~ 2010,
    herd_year == 2012 ~ 2010,
    herd_year == 2013 ~ 2010,
    herd_year == 2014 ~ 2010,
    herd_year == 2015 ~ 2015,
    herd_year == 2016 ~ 2015,
    herd_year == 2017 ~ 2015,
    herd_year == 2018 ~ 2018,
    herd_year == 2019 ~ 2018,
    herd_year == 2020 ~ 2018,
    herd_year == 2021 ~ 2021,
    herd_year == 2022 ~ 2021,
    herd_year == 2023 ~ 2021,
    herd_year == 2024 ~ 2021,
    herd_year == 2025 ~ 2025
  ))





############ JOIN DATA BY EXACT MATCH, POST 2010
herd_filtered = herd |>
  inner_join(carnegie, by = c("ipeds" = "unitid", "herd_carnegieCycle" = "carnegie_year"))







############ SAVE
write.csv(herd_filtered, "data/herd-post2010.csv", row.names = FALSE)


######################## TIDY
rm(list = ls())
gc()
