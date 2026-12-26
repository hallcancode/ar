# HourlyDataset.R: Create Hourly Dataset of Atmospheric Rivers
#
# This script creates a single CSV file with the Integrated Vapor Transport
# (IVT), IVT components (i.e., u and v components), Integrated Water Vapor 
# (IWV), and atmospheric river category.  It can also download USGS stream
# gauge data, such as discharge.  Additionally, it will assign each atmospheric
# river its own unique ID.  
# 
# Author: Daniel Hall <hall7324@vandals.uidaho.edu>

# a.   Preamble
library(dataRetrieval)
library(dplyr)
library(lubridate)
library(sf)


# b.   Configuration

# `CW3E_coordinate` is the CW3E monitoring station coordinate that you intend to
# use.  It must be formatted off the file name, and you must download that file 
# to the correct location:
# 
#   Atmospheric river output files:  \datasets\CW3E\AR_output\...
#   Point data files:                \datasets\CW3E\point_data\...
#
# If you keep the cordinate style from CW3E this will likely be formatted 
# similar to: `475_1245`, for "47.5 N, 124.5 W".  
CW3E_coordinate <- "480_1245"

# `USGS_station_ID` is the station to download stream gauge history of.  
USGS_station_ID <- "USGS-12043000"

# `USGS_parameter_IDs` are a collection of USGS parameters and their names that 
# will be downloaded by the script.  
USGS_parameter_IDs <- c(
  "00060" = "discharge"
)

# `time_init` is the time from which you want the dataset to start at.  It must
# be after both the CW3E dataset and stream gauge history start.  
time_init <- as.Date("1989-10-01")

# `time_final` is the time that you want the dataset to end at.  It must be 
# before the CW3E dataset ends.  Stream gauge history is downloaded by the 
# script, but you may wish to limit it off the USGS data if there is an active
# outage for the station.  
time_final <- as.Date("2026-01-09")


# c.   Constants
CW3E_base_path <- "datasets\\CW3E\\"

CW3E_point_data_path <- paste0(
    CW3E_base_path,
    "point_data\\",
    CW3E_coordinate,
    ".csv"
)

CW3E_AR_output_path <- paste0(
    CW3E_base_path,
    "AR_output\\",
    CW3E_coordinate,
    ".csv"
)

CW3E_point_data_schema <- c("time", "IVT", "uIVT", "vIVT", "IWV")
CW3E_AR_output_schema <- c("start", "max_ivt_date", "end", "duration",
    "max_ivt", "CAT", "avg_ivt", "dir_max", "dir_avg", "max_iwv", "avg_iwv",
    "avg_uivt", "avg_vivt")

time_unit <- "hour"
time_chunks <- seq(time_init, time_final, by = "3 years")

# 1-a. First, we will read the CW3E point data into a dataframe.
raw_CW3E_point_data <- read.csv(CW3E_point_data_path, header = FALSE,
    col.names = CW3E_point_data_schema)


# 1-b. Now, we can parse the data therewitin. 
raw_CW3E_point_data$time <- ymd_h(raw_CW3E_point_data$time)


# 2-a. Next, we will read in the CW3E atmospheric river output data into
#      another dataframe.  
raw_CW3E_AR_output_data <- read.csv(CW3E_AR_output_path, header = FALSE,
    col.names = CW3E_AR_output_schema)


# 2-b. Which we can also now parse that data contained within.  Here we will
#      also give each a four digit unique ID.  
raw_CW3E_AR_output_data$start <- ymd_h(raw_CW3E_AR_output_data$start)
raw_CW3E_AR_output_data$end   <- ymd_h(raw_CW3E_AR_output_data$end)

raw_CW3E_AR_output_data$event_id <- sprintf(
    "AR_%04d",
    seq_len(nrow(raw_CW3E_AR_output_data))
)

# 3-a. Now, we can download the USGS data parameters for each time chunk.  
raw_USGS_water_data <- vector("list", length(raw_CW3E_AR_output_data))

for (i in seq_along(time_chunks)) {
    # First, we define a time range that is a subset of our `time_chunks` data,
    # such that it does not exceed our `time_final`.  
    time_range = c(
        time_chunks[i], 
        min(time_chunks[i] %m+% years(3), time_final)
    )

    # Now, we can actually retrieve the continuous waterdata.  
    raw_USGS_water_data[[i]] <- read_waterdata_continuous(
        USGS_station_ID, 
        parameter_code = names(USGS_parameter_IDs),
        time = as.Date(time_range)
    ) %>% st_drop_geometry()
}


# 3-b. With the raw data downloaded we can bind each time chunk downloaded into
#      a single dataframe.  
USGS_water_data <- bind_rows(raw_USGS_water_data) %>%
  mutate(time = floor_date(ymd_hms(time), unit = time_unit)) %>%
  group_by(time) %>%
  summarise(
    discharge = mean(value, na.rm = TRUE),
    .groups = "drop"
  )


# 4-a. Now, we can merge the point data, atmospheric river output data, and USGS
#      data into a single dataframe.  
raw_CW3E_AR_output_data <- raw_CW3E_AR_output_data %>%
    filter(between(time, time_init, time_final))

data <- raw_CW3E_point_data %>%
    filter(between(time, time_init, time_final)) %>%
    left_join(
        raw_CW3E_AR_output_data,
        by = join_by(between(time, start, end))
    ) %>%
    left_join(
        USGS_water_data,
        by = "time"
    ) %>%
    filter(!is.na(CAT), !is.na(discharge))


# 4-b. Next, we can verify and change data names, as needed.  
names(data)


# 4-c. Finally, we can write out the dataframe to a CSV file.
write.csv(data, "datasets\\hourly.csv")
