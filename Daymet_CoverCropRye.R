library(daymetr)
library(dplyr)
library(here)


#Georgetown DE 2018 Site
#---------------------------------------------------------
df1 <- download_daymet(
  site = "Oak Ridge National Laboratories",
  lat = 38.6423,
  lon = -75.4575,
  start = 2017,
  end = 2019,
  internal = TRUE,
)



#--- get the data part ---#
df1_data <- df1$data


df1_data <- df1_data %>%
  mutate(site_name="Georgetown DE 2018",
          .before=year)

#Rename required column headers
df1_data <- rename(df1_data, prcp = prcp..mm.day., srad = srad..W.m.2., tmin = tmin..deg.c., tmax = tmax..deg.c.) 

#Delete unnecessary columns
df1_data <- select(df1_data,-c('dayl..s.','swe..kg.m.2.', 'vp..Pa.'))

# Function to convert 'yday' to date using a specified year
yday_to_date <- function(yday, year) {
  as.Date(yday - 1, origin = paste0(year, "-01-01"))
}

# Add a 'date' field to the data frame using 'yday' and 'year'
df1_data <- df1_data %>%
  rowwise() %>%
  mutate(date = yday_to_date(yday, year)) %>%
  ungroup()

# Get the column names
column_names <- colnames(df1_data)

# Find the current position of the 'date' column
date_index <- which(column_names == "date")

# Reorder the columns to place 'date' at the 5th position
if (date_index != 4) {
  column_names <- append(column_names[-date_index], column_names[date_index], after = 3)
  df1_data <- df1_data[, column_names]
}

# Define the base temperature
Tbase <- -4.52

# Filter the data frame for the specified date range and site name
df1_data <- df1_data %>%
  filter(date >= as.Date("2017-11-10") & date <= as.Date("2018-05-15") & site_name == "Georgetown DE 2018")


# Calculate the daily GDD and ensure it's not negative
df1_data <- df1_data %>%
  mutate(
    GDD = ((tmax + tmin) / 2) - Tbase,  # Calculate GDD
    GDD = ifelse(GDD < 0, 0, GDD)       # Assign 0 if GDD is negative
  )



#Georgetown DE 2019
#--------------------------------------------------------------------
df2 <- download_daymet(
  site = "Oak Ridge National Laboratories",
  lat = 38.6322,
  lon = -75.4548,
  start = 2017,
  end = 2019,
  internal = TRUE,
)


#--- get the data part ---#
df2_data <- df2$data

df2_data <- df2_data %>%
  mutate(site_name="Georgetown DE 2019",
         .before=year)

#Rename required column headers
df2_data <- rename(df2_data, prcp = prcp..mm.day., srad = srad..W.m.2., tmin = tmin..deg.c., tmax = tmax..deg.c.) 

#Delete unnecessary columns
df2_data <- select(df2_data,-c('dayl..s.','swe..kg.m.2.', 'vp..Pa.'))

# Function to convert 'yday' to date using a specified year
yday_to_date <- function(yday, year) {
  as.Date(yday - 1, origin = paste0(year, "-01-01"))
}

# Add a 'date' field to the data frame using 'yday' and 'year'
df2_data <- df2_data %>%
  rowwise() %>%
  mutate(date = yday_to_date(yday, year)) %>%
  ungroup()

# Get the column names
column_names <- colnames(df2_data)

# Find the current position of the 'date' column
date_index <- which(column_names == "date")

# Reorder the columns to place 'date' at the 5th position
if (date_index != 4) {
  column_names <- append(column_names[-date_index], column_names[date_index], after = 3)
  df2_data <- df2_data[, column_names]
}

# Define the base temperature
Tbase <- -4.52

# Filter the data frame for the specified date range and site name
df2_data <- df2_data %>%
  filter(date >= as.Date("2018-11-09") & date <= as.Date("2019-05-09") & site_name == "Georgetown DE 2019")


# Calculate the daily GDD and ensure it's not negative
df2_data <- df2_data %>%
  mutate(
    GDD = ((tmax + tmin) / 2) - Tbase,  # Calculate GDD
    GDD = ifelse(GDD < 0, 0, GDD)       # Assign 0 if GDD is negative
  )


#Queenstown MD 2017
#--------------------------------------------------------------------------

df3 <- download_daymet(
  site = "Oak Ridge National Laboratories",
  lat = 38.9084,
  lon = -76.1474,
  start = 2016,
  end = 2017,
  internal = TRUE,
)


#--- get the data part ---#
df3_data <- df3$data

df3_data <- df3_data %>%
  mutate(site_name="Queenstown MD 2017",
         .before=year)

#Rename required column headers
df3_data <- rename(df3_data, prcp = prcp..mm.day., srad = srad..W.m.2., tmin = tmin..deg.c., tmax = tmax..deg.c.) 

#Delete unnecessary columns
df3_data <- select(df3_data,-c('dayl..s.','swe..kg.m.2.', 'vp..Pa.'))

# Function to convert 'yday' to date using a specified year
yday_to_date <- function(yday, year) {
  as.Date(yday - 1, origin = paste0(year, "-01-01"))
}

# Add a 'date' field to the data frame using 'yday' and 'year'
df3_data <- df3_data %>%
  rowwise() %>%
  mutate(date = yday_to_date(yday, year)) %>%
  ungroup()

# Get the column names
column_names <- colnames(df3_data)

# Find the current position of the 'date' column
date_index <- which(column_names == "date")

# Reorder the columns to place 'date' at the 5th position
if (date_index != 4) {
  column_names <- append(column_names[-date_index], column_names[date_index], after = 3)
  df3_data <- df3_data[, column_names]
}

# Define the base temperature
Tbase <- -4.52

# Filter the data frame for the specified date range and site name
df3_data <- df3_data %>%
  filter(date >= as.Date("2016-10-30") & date <= as.Date("2017-05-02") & site_name == "Queenstown MD 2017")


# Calculate the daily GDD and ensure it's not negative
df3_data <- df3_data %>%
  mutate(
    GDD = ((tmax + tmin) / 2) - Tbase,  # Calculate GDD
    GDD = ifelse(GDD < 0, 0, GDD)       # Assign 0 if GDD is negative
  )



#Queenstown MD 2018
#--------------------------------------------------------------------------

df4 <- download_daymet(
  site = "Queenstown MD 2018",
  lat = 38.9147,
  lon = -76.1426,
  start = 2017,
  end = 2019,
  internal = TRUE,
)


#--- get the data part ---#
df4_data <- df4$data

df4_data <- df4_data %>%
  mutate(site_name="Queenstown MD 2018",
         .before=year)


#Rename required column headers
df4_data <- rename(df4_data, prcp = prcp..mm.day., srad = srad..W.m.2., tmin = tmin..deg.c., tmax = tmax..deg.c.) 

#Delete unnecessary columns
df4_data <- select(df4_data,-c('dayl..s.','swe..kg.m.2.', 'vp..Pa.'))

# Function to convert 'yday' to date using a specified year
yday_to_date <- function(yday, year) {
  as.Date(yday - 1, origin = paste0(year, "-01-01"))
}

# Add a 'date' field to the data frame using 'yday' and 'year'
df4_data <- df4_data %>%
  rowwise() %>%
  mutate(date = yday_to_date(yday, year)) %>%
  ungroup()

# Get the column names
column_names <- colnames(df4_data)

# Find the current position of the 'date' column
date_index <- which(column_names == "date")

# Reorder the columns to place 'date' at the 5th position
if (date_index != 4) {
  column_names <- append(column_names[-date_index], column_names[date_index], after = 3)
  df4_data <- df4_data[, column_names]
}

# Define the base temperature
Tbase <- -4.52

# Filter the data frame for the specified date range and site name
df4_data <- df4_data %>%
  filter(date >= as.Date("2017-11-22") & date <= as.Date("2018-05-04") & site_name == "Queenstown MD 2018")


# Calculate the daily GDD and ensure it's not negative
df4_data <- df4_data %>%
  mutate(
    GDD = ((tmax + tmin) / 2) - Tbase,  # Calculate GDD
    GDD = ifelse(GDD < 0, 0, GDD)       # Assign 0 if GDD is negative
  )



#Beltsville MD 2017
#-------------------------------------------------------------------------
df5 <- download_daymet(
  site = "Oak Ridge National Laboratories",
  lat = 39.031,
  lon = -76.9274,
  start = 2016,
  end = 2019,
  internal = TRUE,
)


#--- get the data part ---#
df5_data <- df5$data

df5_data <- df5_data %>%
  mutate(site_name="Beltsville MD 2017",
         .before=year)

#Rename required column headers
df5_data <- rename(df5_data, prcp = prcp..mm.day., srad = srad..W.m.2., tmin = tmin..deg.c., tmax = tmax..deg.c.) 

#Delete unnecessary columns
df5_data <- select(df5_data,-c('dayl..s.','swe..kg.m.2.', 'vp..Pa.'))

# Function to convert 'yday' to date using a specified year
yday_to_date <- function(yday, year) {
  as.Date(yday - 1, origin = paste0(year, "-01-01"))
}

# Add a 'date' field to the data frame using 'yday' and 'year'
df5_data <- df5_data %>%
  rowwise() %>%
  mutate(date = yday_to_date(yday, year)) %>%
  ungroup()

# Get the column names
column_names <- colnames(df5_data)

# Find the current position of the 'date' column
date_index <- which(column_names == "date")

# Reorder the columns to place 'date' at the 5th position
if (date_index != 4) {
  column_names <- append(column_names[-date_index], column_names[date_index], after = 3)
  df5_data <- df5_data[, column_names]
}

# Define the base temperature
Tbase <- -4.52

# Filter the data frame for the specified date range and site name
df5_data <- df5_data %>%
  filter(date >= as.Date("2016-10-16") & date <= as.Date("2017-05-02") & site_name == "Beltsville MD 2017")


# Calculate the daily GDD and ensure it's not negative
df5_data <- df5_data %>%
  mutate(
    GDD = ((tmax + tmin) / 2) - Tbase,  # Calculate GDD
    GDD = ifelse(GDD < 0, 0, GDD)       # Assign 0 if GDD is negative
  )



#Beltsville MD 2018
#---------------------------------------------------------------------------
df6 <- download_daymet(
  site = "Oak Ridge National Laboratories",
  lat = 39.0164,
  lon = -76.9432,
  start = 2017,
  end = 2019,
  internal = TRUE,
)


#--- get the data part ---#
df6_data <- df6$data

df6_data <- df6_data %>%
  mutate(site_name="Beltsville MD 2018",
         .before=year)

#Rename required column headers
df6_data <- rename(df6_data, prcp = prcp..mm.day., srad = srad..W.m.2., tmin = tmin..deg.c., tmax = tmax..deg.c.) 

#Delete unnecessary columns
df6_data <- select(df6_data,-c('dayl..s.','swe..kg.m.2.', 'vp..Pa.'))

# Function to convert 'yday' to date using a specified year
yday_to_date <- function(yday, year) {
  as.Date(yday - 1, origin = paste0(year, "-01-01"))
}

# Add a 'date' field to the data frame using 'yday' and 'year'
df6_data <- df6_data %>%
  rowwise() %>%
  mutate(date = yday_to_date(yday, year)) %>%
  ungroup()

# Get the column names
column_names <- colnames(df6_data)

# Find the current position of the 'date' column
date_index <- which(column_names == "date")

# Reorder the columns to place 'date' at the 5th position
if (date_index != 4) {
  column_names <- append(column_names[-date_index], column_names[date_index], after = 3)
  df6_data <- df6_data[, column_names]
}

# Define the base temperature
Tbase <- -4.52

# Filter the data frame for the specified date range and site name
df6_data <- df6_data %>%
  filter(date >= as.Date("2017-10-20") & date <= as.Date("2018-05-04") & site_name == "Beltsville MD 2018")


# Calculate the daily GDD and ensure it's not negative
df6_data <- df6_data %>%
  mutate(
    GDD = ((tmax + tmin) / 2) - Tbase,  # Calculate GDD
    GDD = ifelse(GDD < 0, 0, GDD)       # Assign 0 if GDD is negative
  )


#Amherst MA 2018
#---------------------------------------------------------------------------------------------

df7 <- download_daymet(
  site = "Oak Ridge National Laboratories",
  lat = 42.4759,
  lon = -72.5841,
  start = 2017,
  end = 2019,
  internal = TRUE,
)


#--- get the data part ---#
df7_data <- df7$data


df7_data <- df7_data %>%
  mutate(site_name="Amherst MA 2018",
         .before=year)

#Rename required column headers
df7_data <- rename(df7_data, prcp = prcp..mm.day., srad = srad..W.m.2., tmin = tmin..deg.c., tmax = tmax..deg.c.) 

#Delete unnecessary columns
df7_data <- select(df7_data,-c('dayl..s.','swe..kg.m.2.', 'vp..Pa.'))

# Function to convert 'yday' to date using a specified year
yday_to_date <- function(yday, year) {
  as.Date(yday - 1, origin = paste0(year, "-01-01"))
}

# Add a 'date' field to the data frame using 'yday' and 'year'
df7_data <- df7_data %>%
  rowwise() %>%
  mutate(date = yday_to_date(yday, year)) %>%
  ungroup()

# Get the column names
column_names <- colnames(df7_data)

# Find the current position of the 'date' column
date_index <- which(column_names == "date")

# Reorder the columns to place 'date' at the 5th position
if (date_index != 4) {
  column_names <- append(column_names[-date_index], column_names[date_index], after = 3)
  df7_data <- df7_data[, column_names]
}

# Define the base temperature
Tbase <- -4.52

# Filter the data frame for the specified date range and site name
df7_data <- df7_data %>%
  filter(date >= as.Date("2017-09-12") & date <= as.Date("2018-05-15") & site_name == "Amherst MA 2018")


# Calculate the daily GDD and ensure it's not negative
df7_data <- df7_data %>%
  mutate(
    GDD = ((tmax + tmin) / 2) - Tbase,  # Calculate GDD
    GDD = ifelse(GDD < 0, 0, GDD)       # Assign 0 if GDD is negative
  )


#Amherst MA 2019
#------------------------------------------------------------------------------
df8 <- download_daymet(
  site = "Oak Ridge National Laboratories",
  lat = 42.4759,
  lon = -72.5848,
  start = 2017,
  end = 2019,
  internal = TRUE,
)


#--- get the data part ---#
df8_data <- df8$data

df8_data <- df8_data %>%
  mutate(site_name="Amherst MA 2019",
         .before=year)

#Rename required column headers
df8_data <- rename(df8_data, prcp = prcp..mm.day., srad = srad..W.m.2., tmin = tmin..deg.c., tmax = tmax..deg.c.) 

#Delete unnecessary columns
df8_data <- select(df8_data,-c('dayl..s.','swe..kg.m.2.', 'vp..Pa.'))

# Function to convert 'yday' to date using a specified year
yday_to_date <- function(yday, year) {
  as.Date(yday - 1, origin = paste0(year, "-01-01"))
}

# Add a 'date' field to the data frame using 'yday' and 'year'
df8_data <- df8_data %>%
  rowwise() %>%
  mutate(date = yday_to_date(yday, year)) %>%
  ungroup()

# Get the column names
column_names <- colnames(df8_data)

# Find the current position of the 'date' column
date_index <- which(column_names == "date")

# Reorder the columns to place 'date' at the 5th position
if (date_index != 4) {
  column_names <- append(column_names[-date_index], column_names[date_index], after = 3)
  df8_data <- df8_data[, column_names]
}

# Define the base temperature
Tbase <- -4.52

# Filter the data frame for the specified date range and site name
df8_data <- df8_data %>%
  filter(date >= as.Date("2018-09-14") & date <= as.Date("2019-05-21") & site_name == "Amherst MA 2019")


# Calculate the daily GDD and ensure it's not negative
df8_data <- df8_data %>%
  mutate(
    GDD = ((tmax + tmin) / 2) - Tbase,  # Calculate GDD
    GDD = ifelse(GDD < 0, 0, GDD)       # Assign 0 if GDD is negative
  )


#State College PA 2018
#------------------------------------------------------------------------
df9 <- download_daymet(
  site = "Oak Ridge National Laboratories",
  lat = 40.7242,
  lon = -77.9269,
  start = 2017,
  end = 2019,
  internal = TRUE,
)


#--- get the data part ---#
df9_data <- df9$data

df9_data <- df9_data %>%
  mutate(site_name="State College PA 2018",
         .before=year)

#Rename required column headers
df9_data <- rename(df9_data, prcp = prcp..mm.day., srad = srad..W.m.2., tmin = tmin..deg.c., tmax = tmax..deg.c.) 

#Delete unnecessary columns
df9_data <- select(df9_data,-c('dayl..s.','swe..kg.m.2.', 'vp..Pa.'))

# Function to convert 'yday' to date using a specified year
yday_to_date <- function(yday, year) {
  as.Date(yday - 1, origin = paste0(year, "-01-01"))
}

# Add a 'date' field to the data frame using 'yday' and 'year'
df9_data <- df9_data %>%
  rowwise() %>%
  mutate(date = yday_to_date(yday, year)) %>%
  ungroup()

# Get the column names
column_names <- colnames(df9_data)

# Find the current position of the 'date' column
date_index <- which(column_names == "date")

# Reorder the columns to place 'date' at the 5th position
if (date_index != 4) {
  column_names <- append(column_names[-date_index], column_names[date_index], after = 3)
  df9_data <- df9_data[, column_names]
}

# Define the base temperature
Tbase <- -4.52

# Filter the data frame for the specified date range and site name
df9_data <- df9_data %>%
  filter(date >= as.Date("2017-10-04") & date <= as.Date("2018-05-14") & site_name == "State College PA 2018")


# Calculate the daily GDD and ensure it's not negative
df9_data <- df9_data %>%
  mutate(
    GDD = ((tmax + tmin) / 2) - Tbase,  # Calculate GDD
    GDD = ifelse(GDD < 0, 0, GDD)       # Assign 0 if GDD is negative
  )



#State College PA 2019
#-------------------------------------------------------------------
df10 <- download_daymet(
  site = "Oak Ridge National Laboratories",
  lat = 40.7251,
  lon = -77.9267,
  start = 2017,
  end = 2019,
  internal = TRUE,
)


#--- get the data part ---#
df10_data <- df10$data

df10_data <- df10_data %>%
  mutate(site_name="State College PA 2019",
         .before=year)

#Rename required column headers
df10_data <- rename(df10_data, prcp = prcp..mm.day., srad = srad..W.m.2., tmin = tmin..deg.c., tmax = tmax..deg.c.) 

#Delete unnecessary columns
df10_data <- select(df10_data,-c('dayl..s.','swe..kg.m.2.', 'vp..Pa.'))

# Function to convert 'yday' to date using a specified year
yday_to_date <- function(yday, year) {
  as.Date(yday - 1, origin = paste0(year, "-01-01"))
}

# Add a 'date' field to the data frame using 'yday' and 'year'
df10_data <- df10_data %>%
  rowwise() %>%
  mutate(date = yday_to_date(yday, year)) %>%
  ungroup()

# Get the column names
column_names <- colnames(df10_data)

# Find the current position of the 'date' column
date_index <- which(column_names == "date")

# Reorder the columns to place 'date' at the 5th position
if (date_index != 4) {
  column_names <- append(column_names[-date_index], column_names[date_index], after = 3)
  df10_data <- df10_data[, column_names]
}

# Define the base temperature
Tbase <- -4.52

# Filter the data frame for the specified date range and site name
df10_data <- df10_data %>%
  filter(date >= as.Date("2018-10-04") & date <= as.Date("2019-05-17") & site_name == "State College PA 2019")


# Calculate the daily GDD and ensure it's not negative
df10_data <- df10_data %>%
  mutate(
    GDD = ((tmax + tmin) / 2) - Tbase,  # Calculate GDD
    GDD = ifelse(GDD < 0, 0, GDD)       # Assign 0 if GDD is negative
  )


#Ithaca NY 2018
#--------------------------------------------------------------------------
df11 <- download_daymet(
  site = "Oak Ridge National Laboratories",
  lat = 42.4609,
  lon = -76.437,
  start = 2017,
  end = 2019,
  internal = TRUE,
)


#--- get the data part ---#
df11_data <- df11$data

df11_data <- df11_data %>%
  mutate(site_name="Ithaca NY 2018",
         .before=year)

#Rename required column headers
df11_data <- rename(df11_data, prcp = prcp..mm.day., srad = srad..W.m.2., tmin = tmin..deg.c., tmax = tmax..deg.c.) 

#Delete unnecessary columns
df11_data <- select(df11_data,-c('dayl..s.','swe..kg.m.2.', 'vp..Pa.'))

# Function to convert 'yday' to date using a specified year
yday_to_date <- function(yday, year) {
  as.Date(yday - 1, origin = paste0(year, "-01-01"))
}

# Add a 'date' field to the data frame using 'yday' and 'year'
df11_data <- df11_data %>%
  rowwise() %>%
  mutate(date = yday_to_date(yday, year)) %>%
  ungroup()

# Get the column names
column_names <- colnames(df11_data)

# Find the current position of the 'date' column
date_index <- which(column_names == "date")

# Reorder the columns to place 'date' at the 5th position
if (date_index != 4) {
  column_names <- append(column_names[-date_index], column_names[date_index], after = 3)
  df11_data <- df11_data[, column_names]
}

# Define the base temperature
Tbase <- -4.52

# Filter the data frame for the specified date range and site name
df11_data <- df11_data %>%
  filter(date >= as.Date("2017-10-20") & date <= as.Date("2018-05-17") & site_name == "Ithaca NY 2018")


# Calculate the daily GDD and ensure it's not negative
df11_data <- df11_data %>%
  mutate(
    GDD = ((tmax + tmin) / 2) - Tbase,  # Calculate GDD
    GDD = ifelse(GDD < 0, 0, GDD)       # Assign 0 if GDD is negative
  )



#Ithaca NY 2019
#-------------------------------------------------------------------------------
df12 <- download_daymet(
  site = "Oak Ridge National Laboratories",
  lat = 42.4616,
  lon = -76.4394,
  start = 2017,
  end = 2019,
  internal = TRUE,
)


#--- get the data part ---#
df12_data <- df12$data

df12_data <- df12_data %>%
  mutate(site_name="Ithaca NY 2019",
         .before=year)

#Rename required column headers
df12_data <- rename(df12_data, prcp = prcp..mm.day., srad = srad..W.m.2., tmin = tmin..deg.c., tmax = tmax..deg.c.) 

#Delete unnecessary columns
df12_data <- select(df12_data,-c('dayl..s.','swe..kg.m.2.', 'vp..Pa.'))

# Function to convert 'yday' to date using a specified year
yday_to_date <- function(yday, year) {
  as.Date(yday - 1, origin = paste0(year, "-01-01"))
}

# Add a 'date' field to the data frame using 'yday' and 'year'
df12_data <- df12_data %>%
  rowwise() %>%
  mutate(date = yday_to_date(yday, year)) %>%
  ungroup()

# Get the column names
column_names <- colnames(df12_data)

# Find the current position of the 'date' column
date_index <- which(column_names == "date")

# Reorder the columns to place 'date' at the 5th position
if (date_index != 4) {
  column_names <- append(column_names[-date_index], column_names[date_index], after = 3)
  df12_data <- df12_data[, column_names]
}

# Define the base temperature
Tbase <- -4.52

# Filter the data frame for the specified date range and site name
df12_data <- df12_data %>%
  filter(date >= as.Date("2018-10-22") & date <= as.Date("2019-05-16") & site_name == "Ithaca NY 2019")


# Calculate the daily GDD and ensure it's not negative
df12_data <- df12_data %>%
  mutate(
    GDD = ((tmax + tmin) / 2) - Tbase,  # Calculate GDD
    GDD = ifelse(GDD < 0, 0, GDD)       # Assign 0 if GDD is negative
  )


##----------------------------------------------------------------------##------------------------------------------------

# Identify all csv files in folder
all_data <- bind_rows(df1_data, df2_data, df3_data, df4_data, df5_data, 
                      df6_data, df7_data,df8_data, df9_data, 
                      df10_data, df11_data, df12_data)            # Combine data sets into one data set 

data_all_df<- as.data.frame(all_data)                             # Convert tibble to data.frame

#check for NAs
summary(data_all_df$prcp)
summary(data_all_df$srad)
summary(data_all_df$GDD)

write.csv(data_all_df, file = here('weather', "Rye_DailyDaymetData.csv"))



# calculate cumulative amounts --------------------------------------------


# Calculate the cumulative GDD
data_season <- data_all_df %>%
  group_by(site_name,year) %>%
  reframe(CGDD = sum(GDD),
          CSRAD = sum(srad),
          CPRCP_mm= sum(prcp))

#inspect outputs
data_season
write.csv(data_season, file =  here('weather', "Rye_SeasonDaymetData.csv"))



