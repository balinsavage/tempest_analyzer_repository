library(lubridate)
library(tibble)
library(tidyr)
library(fluxfinder)
library(dplyr)
library(broom)
library(ggplot2)
library(readr)
library(gt)
library(stringr)
set_theme(theme_bw())
library(ggbreak)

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

# give each unique recording trial its own id
temp <- temp |> group_by(day(TIMESTAMP),ampm,Collar,RepNum) |> mutate(trial_num = cur_group_id()) |> ungroup()

# prepping data for manual flux calculations (unit conversions)
temp <- temp |> 
  mutate(ChamVolume = ChamVolume/1000000) |>
  mutate(chamber_p = chamber_p*1000) |>
  mutate(Area = Area/10000)

# Converting concentrations in ppmv to micro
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

# Uses an equation from the documentation above to calculate a predicted gas concentration
temp |> 
  mutate(pred_co2 = co2_C_x + (co2_C_o - co2_C_x)*2.718^(-co2_a*(elapsed_time - co2_t_o))) |>
  mutate(pred_ch4 = ch4_C_x + (ch4_C_o - ch4_C_x)*2.718^(-ch4_a*(elapsed_time - ch4_t_o)))-> temp

# Uses pred_co2 from above to figure out when the co2 and predicted co2 converge
# Returns a dataframe of times for each measurement trial that can be interpreted as a dynamic dead band 

temp |>
  group_by(ampm, Collar, RepNum, day(TIMESTAMP)) |> 
  mutate(co2_db = which.max(abs(co2-pred_co2) < 1)) |> 
  mutate(ch4_db = which.max(abs(ch4-pred_ch4) < 1)) |> ungroup() -> temp


# takes in list of deadband times and gets an r2 and flux for each
db_to_dat <- function(time_column,gas_column,db){
  results <- tibble(db = db)
  for(i in seq_along(db)){
    df <- tibble(time = time_column, gas = gas_column, db = db[i])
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



# Function used in the measurement length calculator, just to cut off any points not within the measurement length
set_measurement_length <- function(data, time_column, end_time){
  suppressWarnings( data |> 
    filter(select(data, time_column) < end_time) -> data)
  return(data)
}



# Function that computes all of the important flux information for each measurement length for each trial
ml_to_dat <- function(time_column, gas_column, ml){
  results <- tibble(ml = ml)
  for(i in seq_along(ml)){
    df <- tibble(time_column,gas_column)
    df <- set_measurement_length(df, 'time_column', ml[i])
    flux_dat <- ffi_compute_fluxes(df,
                                   group_column = NULL,
                                   time_column = 'time_column',
                                   gas_column = 'gas_column')
    results$lin_r2[i] <- flux_dat$lin_r.squared
    results$poly_r2[i] <- flux_dat$poly_r.squared
    results$lin_flux[i] <- flux_dat$lin_flux.estimate
    results$hm81_flux[i] <- flux_dat$HM81_flux.estimate
    results$hm81_r2[i] <- flux_dat$HM81_r.squared    
    }
  return(results)
}


# Setting up two tables holding all of the important ffi_cf info with respect to each of the measurement lengths in the list
# 
# 
# ml <- c(45,50,55,60)
# 
# temp |>
#     group_by(day(TIMESTAMP),ampm,Collar,RepNum) |>
#     reframe(ml_to_dat(elapsed_time,co2,ml)) |>
#     rename(day = `day(TIMESTAMP)`) |>
#     ungroup() -> ml_co2
# 
# temp |>
#   group_by(day(TIMESTAMP),ampm,Collar,RepNum) |>
#   reframe(ml_to_dat(elapsed_time,ch4,ml)) |>
#   rename(day = `day(TIMESTAMP)`) |>
#   ungroup() -> ml_ch4

# Setting up two tables holding all of the important ffi_cf info with respect to each of the deadbands in the list

db <- c(0,10,40)

temp |>
  group_by(day(TIMESTAMP),ampm,Collar,RepNum) |>
  reframe(db_to_dat(elapsed_time,co2,db)) |>
  rename(day = `day(TIMESTAMP)`) |>
  ungroup() -> db_co2

temp |>
  group_by(day(TIMESTAMP),ampm,Collar,RepNum) |>
  reframe(db_to_dat(elapsed_time,ch4,db)) |>
  rename(day = `day(TIMESTAMP)`) |>
  ungroup() -> db_ch4
# 
# db_ghg <- tibble(
#   select(db_co2, )
# )

# Function that was temporarily used to display mean flux over time
find_means <- function(data, group, mean_col) {
  groupings <- unique(select(data,group))
  results <- tibble(groupings, means = NA)
  
  for(i in seq_len(nrow(groupings))) {
    current_group <- groupings[[i, 1]]
    value <- data |> 
      filter(.data[[group]] == current_group) |> 
      pull(mean_col)
    
    results$means[i] <- mean(value, na.rm = TRUE)
  }
  
  return(results)
}

# Plot showing why hypothetical db came to be blue = pred, red = actual
temp |> 
  filter(Collar == 1, RepNum == 1, ampm == 'pm', day(TIMESTAMP) == 7) |>
  ggplot(aes(x = elapsed_time)) + geom_point(aes(y = co2), color = 'red') + 
  geom_point(aes(y = pred_co2), color = 'blue') +
  geom_vline(aes(xintercept = co2_db), linewidth = 2, linetype = 'dashed') + 
  geom_vline(aes(xintercept = 60), linewidth = 2, linetype = 'dotted') + 
  labs(x = 'Elapsed Time', y = 'Co2 Concentration') +
  scale_x_continuous(limits = c(0,60)) +
  scale_y_continuous(limits = c(440,500)) + 
  theme_bw(base_size = 20)

db_co2 |>
  filter(hm81_r2 < 0.95) |> # Personally believe that if the hm81 r2 was this high then it probably wasn't worth using a linear r2 for that point
  ggplot(aes(db,lin_r2, color = hm81_flux)) + geom_boxplot(aes(group = db)) +
  # geom_boxplot(aes(group = db)) +
  labs(x = 'Dead Band', y = 'Linear Flux Value') +
  theme_bw()

db_co2 |>
  filter(hm81_r2 < 0.95) |>
  ggplot(aes(db,lin_r2)) +
  geom_boxplot(aes(group = db)) +
  labs(x = 'Dead Band', y = 'Linear Model R2') +
  theme_bw()

# Deadband violin plot               
db_ghg |> 
  ggplot(aes(x = db)) + 
  geom_violin(aes(y = co2_r2, group = db), color = 'blue') + 
  stat_summary(aes(y = co2_r2), color = 'blue', fun = 'mean', geom = 'crossbar', size = 1) +
  geom_violin(aes(y = ch4_r2, group = db), alpha = 0.5, color = 'red') + 
  stat_summary(aes(y = ch4_r2), color = 'red', fun = 'mean', geom = 'crossbar', size = 1) +
  labs(x = 'Dead Band Duration (s)', y = expression(paste('Linear ', italic("R")^2 , ' value'))) + 
  theme_bw(base_size = 20) + 
  scale_x_break(c(22.5,37.5), expand = FALSE, ticklabels = 40)

# Measurement length violin plot
ml_ghg |> 
  ggplot(aes(x = ml)) + 
  geom_violin(aes(y = co2_r2, group = ml), color = 'blue') +
  stat_summary(aes(y = co2_r2), color = 'blue', fun = 'mean', geom = 'crossbar', size = 1) +
  geom_violin(aes(y = ch4_r2, group = ml), alpha = 0.5, color = 'red') + 
  stat_summary(aes(y = ch4_r2), color = 'red', fun = 'mean', geom = 'crossbar', size = 1) +
  labs(x = 'Measurement Length (s)', y = expression(paste('Linear ', italic("R")^2 , ' value'))) + 
  theme_bw(base_size = 20)

# Calculating the linear r2 value for each trial given the calculated deadband value
temp |> mutate(co2_hyp_r2 = NA, ch4_hyp_r2 = NA) -> temp
df <- tibble()
df2 <- tibble()
for(i in 1 : (nrow(unique(select(temp, trial_num))) + 1) ){
  temp |> 
    filter(trial_num == i) |>
      mutate(co2_hyp_r2 = as_tibble(ffi_compute_fluxes(data = temp |>
                                       filter(trial_num == i),
                                       group_column = NULL,
                                       time_column = 'elapsed_time',
                                       gas_column = 'co2',
                                       dead_band = 'co2_db'))$lin_r.squared) |> 
    mutate(ch4_hyp_r2 = as_tibble(ffi_compute_fluxes(data = temp |>
                                                       filter(trial_num == i),
                                                     group_column = NULL,
                                                     time_column = 'elapsed_time',
                                                     gas_column = 'ch4',
                                                     dead_band = 'ch4_db'))$lin_r.squared) -> df
bind_rows(df2,df) -> df2
}
temp <- df2
rm(df,df2)

# Dynamic deadband linear r2 violin plot
temp |> ggplot(aes(x = DeadBand)) + 
  geom_violin(aes(y = co2_hyp_r2, group = DeadBand), color = 'blue') + 
  geom_violin(aes(y = ch4_hyp_r2, group = DeadBand), alpha = 0.5, color = 'red') +
  labs(y = expression(paste('Linear ', italic("R")^2 , ' value'))) + 
  theme_bw(base_size = 20) +
  stat_summary(aes(y = co2_hyp_r2), color = 'blue', fun = 'mean', geom = 'crossbar') +
  stat_summary(aes(y = ch4_hyp_r2), color = 'red', fun = 'mean', geom = 'crossbar') +
  theme(axis.title.x=element_blank(),
           axis.text.x=element_blank(),
           axis.ticks.x=element_blank())

model <- lm(ch4_slope ~ log(soilp_m), data = temp |> filter(!ch4_outliers))
model_exclude <- lm(ch4_slope ~ log(soilp_m), data = temp |> 
                      filter(!ch4_outliers & !possible_user_err))

# Possibly attributable user error bc at the given soil moisture, ch4 flux should really not be negative
# Mostly added bc when concentrations weren't in use, this group of points (the user error blob) were not there
# such that when concentrations were included, it tanked the r2 value, which is why two models are used
temp <- temp |> mutate(possible_user_err = (soilp_m < 0.1) & (ch4_F_o > -1))

temp |> filter(!ch4_outliers, !is.na(soilp_m)) |>
  ggplot(aes(soilp_m,ch4_slope)) + 
  geom_point(aes(color = possible_user_err)) + 
  labs(x = 'Soil Moisture' ,
       y = 'Methane Flux',
       color = 'User error',
       title = 'Methane flux vs Soil Moisture',
       subtitle = paste('Linear model (including err) => ',
                        round(as.double(model$coefficients[[1]]),3),
                        'ln(Moisture) +',round(as.double(model$coefficients[[2]]),3),
                        '  R^2 =', round(summary(model)$r.squared,3),
                        '\n', 'Linear model (excluding err) => ',
                        round(as.double(model_exclude$coefficients[[1]]),3),
                        'ln(Moisture) +',round(as.double(model_exclude$coefficients[[2]]),3),
                        '  R^2 =', round(summary(model_exclude)$r.squared,3))) +
  theme(plot.subtitle = element_text(face = 'italic')) +
  geom_smooth(method = lm, formula = y ~ log(x),linewidth = 1.5, color = 'purple') +
  geom_smooth(data = temp |> filter(!possible_user_err & soilp_m > 0),
              method = lm, formula = y ~ log(x),linewidth = 1.5, color = 'red') +
  theme_bw(base_size = 15)  
