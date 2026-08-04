library(lubridate)
library(tibble)
library(tidyr)
library(fluxfinder)
library(dplyr)
library(broom)
library(ggplot2)
library(readr)
library(gt)
# library(performance) KENDALL RECOMMENDED THIS YOU SHOULD CHECK IT OUT

# Soil probe specs: https://stevenswater.com/products/hydraprobe/
# IRGA specs: https://www.licor.com/products/trace-gas/LI-7810
# Smart Chamber data file guide:https://www.licor.com/support/Smart-Chamber/topics/data-files.html

# Find the data files
files <- list.files(pattern = "json$", path='TEMPEST/', full.names = TRUE) 
message("Found ", length(files), " data files")
results_list <- list()

options(fluxfinder.quiet = TRUE) # so as to not print a million things in the console

for(f in files) {
  message("Reading ", f)
  results_list[[f]] <- ffi_read_LIsmartchamber(f) |> 
    # (auto drops err != 0 rows)
    # convert to tibble and down-select columns to make it easier to work with
    as_tibble() |> 
    rename(Collar = label) |>
    select( -remark, -Chamber,-InstrumentSerialNumber, -latitude, -longitude, -gps_hdop, -gps_sats, -TimeZone, -Version, -InstrumentModel)}
# now use bind_rows() to join everything together

results <- bind_rows(results_list)

# clean up cols, map sensor labels to treatments and collars 
mapping <- read_csv('mapping.csv', show_col_types = FALSE)
temp <- results |> 
  mutate(Collar = as.integer(Collar)) |>
  left_join(mapping, by = 'Collar')

# add am/pm column
temp <- temp |> mutate(ampm = if_else(as.integer(hour(TIMESTAMP))>12,'pm','am'))

# prepping data for manual flux calculations
temp <- temp |> 
  mutate(ChamVolume = ChamVolume/1000000) |>
  mutate(chamber_p = chamber_p*1000) |>
  mutate(Area = Area/10000)

temp <- temp |>
  mutate(co2_umol_m2 = ffi_ppm_to_umol(co2_C_o, ChamVolume, chamber_t, chamber_p)/Area) |>
  mutate(ch4_nmol_m2 = ffi_ppb_to_nmol(ch4_C_o, ChamVolume, chamber_t, chamber_p)/Area)
  


# Outliers 1: gets rid of impossible measurements (e.g. negative co2 flux, co2 flux > 100, etc.)

message(paste('Removed', temp |> filter(co2_F_o < 0 | co2_F_o >100) |> nrow() ,
              'impossible Co2 flux(es) greater than', 100, 'or less than', 0))
temp <- temp |> filter(co2_F_o > 0 & co2_F_o < 100) 

message(paste('Removed', temp |> filter(ch4_F_o < -20 | ch4_F_o > 10) |> nrow() ,
              'impossible Ch4 flux(es) greater than', 10, 'or less than', -20))
temp <- temp |> filter(ch4_F_o > -20 & ch4_F_o < 10)

message(paste('Found', temp |> filter(soilp_m == 0) |> nrow() ,
              'impossible VWC(s) equal to', 0, '(accounting for',
              round((nrow(filter(temp,soilp_m == 0)))/(nrow(temp)),4)*100, 'percent of total VWC measurements)', '\n(Set all to NA)'))
temp$soilp_m[temp$soilp_m == 0] <- NA

# Outliers 2: statistically improbable values using median absolute deviation, returns logical vector
is_outlier <- function(x, THRESHOLD = 3.5) {
  x <- as.numeric(unlist(x))
  modz <- 0.6745 * (x-median(x)) / median(abs(x - median(x)))
  outliers <- abs(modz) > THRESHOLD
  outliers[is.na(outliers)] <- FALSE
  return(outliers)
}
temp <- temp |> mutate(co2_outliers = is_outlier(co2_F_o))
temp <- temp |> mutate(ch4_outliers = is_outlier(ch4_F_o))

# adds and elapsed time column to give each observation a time since the observing started
temp <- temp |> 
  arrange(TIMESTAMP) |>
  group_by(day(TIMESTAMP),ampm,Collar,RepNum) |> 
  mutate(elapsed_time = as.numeric(TIMESTAMP - min(TIMESTAMP)))



# The plots get increasingly more specific as you go further down General trends > Specific things
# MAKE SURE ANY TIME YOU SEE A MODEL BEFORE THE GGPLOT TO RUN THE MODEL AS WELL TO UPDATE THE
# SUBTITLE SUMMARY OF THE LM

# Basic plot of Co2 Flux over time with shaded region representing flooding occurring (outliers excluded)
temp |> 
  filter(!co2_outliers) |> 
  ggplot(aes(TIMESTAMP,co2_F_o)) + 
  geom_point(aes(color = Plot)) + 
  theme_linedraw() +
  labs(x = 'Time', y = 'CO2 Flux')

# takes in list of deadband times and gets an r2 and flux for each
db_to_dat <- function(time,gas,db){
  results <- tibble(db = db,r2 = NA, poly_r2 = NA, flux = NA, hm81 = NA)
  for(i in seq_along(db)){
    df <- tibble(time = time, gas = gas, db = db[i])
    flux_dat <- ffi_compute_fluxes(df,
                                   group_column = NULL,
                                   time_column = 'time',
                                   gas_column = 'gas',
                                   dead_band = db[i])
    results$lin_r2[i] <- flux_dat$lin_r.squared
    results$poly_r2[i] <- flux_dat$poly_r.squared
    results$lin_flux[i] <- flux_dat$lin_flux.estimate
    results$hm81_flux[i] <- flux_dat$HM81_flux.estimate
    results$hm81_r2[i] <- flux_dat$HM81_r.squared
  }
  return(results)
}

db <- c(0,5,10,20)


temp |> 
  # filter(Collar == 8) |> 
  group_by(day(TIMESTAMP),ampm,Collar,RepNum) |> 
  reframe(db_to_dat(elapsed_time,co2,db)) |> 
  rename(day = `day(TIMESTAMP)`) -> db_data

