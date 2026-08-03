library(lubridate)
library(tibble)
library(tidyr)
library(fluxfinder)
library(dplyr)
library(broom)
library(ggplot2)
library(readr)

<<<<<<< Updated upstream

# Soil probe documentation: https://stevenswater.com/products/hydraprobe/

=======
# Soil probe specs: https://stevenswater.com/products/hydraprobe/
# IRGA specs: https://www.licor.com/products/trace-gas/LI-7810
# Smart Chamber data file guide:https://www.licor.com/support/Smart-Chamber/topics/data-files.html
>>>>>>> Stashed changes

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
mapping <- read_csv('mapping.csv',show_col_types = FALSE)
temp <- results |> 
  mutate(Collar = as.integer(Collar)) |>
  left_join(mapping, by = 'Collar')
<<<<<<< Updated upstream
  
# 'manually' calculating co2 flux from concentration and pv=nrt
temp <- temp |>
  mutate(Area = Area/10000) |> 
  mutate(co2_umol_m2 = ffi_ppm_to_umol(co2_C_o,ChamVolume/1000000,chamber_t,chamber_p*1000)/Area)

co2_flux <- ffi_compute_fluxes(temp, group_column = 'Plot', time_column = 'TIMESTAMP', gas_column = 'co2_umol_m2', dead_band = 20)
  
  
=======

# prepping data for manual flux calculations

>>>>>>> Stashed changes
# add am/pm column
temp <- temp |> mutate(ampm = if_else(as.integer(hour(TIMESTAMP))>12,'pm','am'))


# Outliers 1: gets rid of impossible measurements (e.g. negative co2 flux, co2 flux > 100, etc.)

message(paste('Removed', temp |> filter(co2_F_o < 0 | co2_F_o >100) |> nrow() ,
              'impossible Co2 flux(es) greater than', 100, 'or less than', 0))
temp <- temp |> filter(co2_F_o > 0 & co2_F_o < 100) 

message(paste('Removed', temp |> filter(ch4_F_o < -20 | ch4_F_o > 10) |> nrow() ,
              'impossible Ch4 flux(es) greater than', 10, 'or less than', -20))
temp <- temp |> filter(ch4_F_o > -20 & ch4_F_o < 10)

# Outliers 2: statistically improbable values using median absolute deviation, returns logical vector
is_outlier <- function(x) {
  x <- as.numeric(unlist(x))
  modz <- 0.6745*(x-median(x))/median(abs(x - median(x)))
  outliers <-abs(modz) > 3.5
  outliers[is.na(outliers)] <- FALSE
  return(outliers)
}
temp <- temp |> mutate(co2_outliers = is_outlier(co2_F_o))
temp <- temp |> mutate(ch4_outliers = is_outlier(ch4_F_o))
temp <- temp |> 
  mutate(ChamVolume = ChamVolume/1000000) |>
  mutate(chamber_p = chamber_p*1000) |>
  mutate(Area = Area/10000)

temp <- temp |>
  mutate(co2_umol_m2 = ffi_ppm_to_umol(co2_C_o, ChamVolume, chamber_t, chamber_p)/Area) |>
  mutate(ch4_nmol_m2 = ffi_ppb_to_nmol(ch4_C_o, ChamVolume, chamber_t, chamber_p)/Area)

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


# WIP PLOT showing mean co2 fluxes
temp|> 
  mutate(times = floor_date(TIMESTAMP,'hour')) |> 
  group_by(times) |> 
  summarise(mean(co2_F_o)) |> 
  ungroup()  |>
  mutate(floodtimes = 
           as.character(ymd_hms('2026-06-08 5:00:00') < times & times < ymd_hms('2026-06-11 17:00:00'))) |> 
  ggplot(aes(times,`mean(co2_F_o)`)) +
  geom_boxplot(orientation = 'x',aes(group = floor_date(times, 'day'))) +
  geom_point(size = 5, aes(color = floor_date(times,'day'), shape = floodtimes)) + 
  labs(x = 'Date', y = 'Mean co2 flux per hour', color = 'Day', shape = 'Flooding active')


# The R^2 of 0 displayed by the graph above does seem to be pretty accurate though


# CH4 flux  vs temp in freshwater has strange bump at ~ 25 C, probably confounded by smth else though
# to be fair, control has odd dip at ~ 25 C and saltwater has a peak there too, so I wonder if something
# happened or if that's just random. Could methanogens be most productive at that temp? Considering that 
# you only see this increase in flux in the flooded plots that would make sense (increased soil moisture)
# also this graph looks really cool you should check it out

temp |> 
<<<<<<< Updated upstream
  filter(!ch4_outliers) |> 
  ggplot(aes(soilp_t,ch4_F_o, color = Treatment)) + 
  geom_point(alpha = 0.5) +
  geom_rect(data = data.frame(Plot = "Freshwater" ,xmin = 23.5, xmax = 26, ymin = -0.6, ymax = 0.4),
            aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
            fill = '#F5E7A4', inherit.aes = FALSE, linewidth = 1, color = 'black', alpha = 0.8) +
  geom_rect(data = data.frame(Plot = "Control" ,xmin = 24.75, xmax = 27.25, ymin = -2.1, ymax = -1.1),
            aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
            fill = '#F5E7A4', inherit.aes = FALSE, linewidth = 1, color = 'black', alpha = 0.8) +
  geom_rect(data = data.frame(Plot = "Saltwater" ,xmin = 23, xmax = 25.5, ymin = -0.4, ymax = 0.6),
            aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
            fill = '#F5E7A4', inherit.aes = FALSE, linewidth = 1, color = 'black', alpha = 0.8) +
  geom_smooth(se = FALSE, linewidth = 1.5) +
  xlab('Soil Temperature (C)') + ylab('Methane Flux') +
  facet_wrap(~Plot) 

# the same behavior is not really present in the co2 flux:
temp |> 
  filter(!co2_outliers) |>
  ggplot(aes(soilp_t,co2_F_o, color = Treatment)) + 
  geom_point(alpha = 0.5) +
  geom_rect(data = data.frame(Plot = "Freshwater" ,xmin = 23, xmax = 25, ymin = 2.3, ymax = 8),
            aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
            fill = '#F5E7A4', inherit.aes = FALSE, linewidth = 1, color = 'black', alpha = 0.8) +
  geom_rect(data = data.frame(Plot = "Saltwater" ,xmin = 23, xmax = 27, ymin = 2.3, ymax = 3.7),
            aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
            fill = '#FCCDC2', inherit.aes = FALSE, linewidth = 1, color = 'black', alpha = 0.8) +
  geom_rect(data = data.frame(Plot = "Control" ,xmin = 25, xmax = 27, ymin = 7.6, ymax = 12),
            aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
            fill = '#FCCDC2', inherit.aes = FALSE, linewidth = 1, color = 'black', alpha = 0.8) +
  geom_smooth(se = FALSE, linewidth = 1.5) +
  xlab('Soil Temperature (C)') + ylab('CO2 Flux') +
  facet_wrap(~Plot) 
=======
  mutate(across(where(is.numeric)), round(across(where(is.numeric)),3)) |>
  select(starts_with('soilp'),ends_with('F_o'),Collar,Plot,Treatment,TIMESTAMP,co2_umol_m2,ch4_nmol_m2) |>
  head(15) |>
  gt() |> 
  cols_move_to_start(TIMESTAMP) |>
  tab_header(
    title = md('**2026 Tempest Event Relevant Data**'),
    subtitle = md('Not *all* data recorded is represented by this table, just the good stuff')
  ) |>
  tab_spanner(
    label = 'Soil Probe Measurements',
    columns = starts_with('soilp')
  ) |>
  tab_spanner(
    label = 'Greenhouse Gas Fluxes',
    columns = ends_with('F_o')
  ) |>
  tab_spanner(
    label = 'Identifiers',
    columns = c(Collar,Plot,Treatment)
  ) |>
  cols_label(
    soilp_t = html('Temp(&deg;C)'),
    soilp_m = 'VWC (moisture)',
    soilp_c = 'EC',
    ch4_F_o = 'Methane',
    co2_F_o = 'Co2'
  )
>>>>>>> Stashed changes

# co2 in relation to moisture
temp <- temp |> mutate(possible_user_err = (soilp_m < 0.1) & (ch4_F_o > -1))

model <- lm(co2_F_o ~ soilp_m, data = temp |> filter(!co2_outliers & soilp_m > 0))
model_exclude <- lm(co2_F_o ~ soilp_m, data = temp |> 
                      filter(!co2_outliers & soilp_m > 0 & !possible_user_err))

temp |> filter(!co2_outliers) |>
  ggplot(aes(soilp_m,co2_F_o)) + geom_point(aes(color = possible_user_err)) + 
  labs(x = 'Soil Moisture' ,
       y = 'Co2 Flux',
       color = 'Point attributable to user error',
       title = 'Interesting Log Relationship',
       subtitle = paste('Linear model purple (including) => ', round(as.double(model$coefficients[[1]]),3),
                        'ln(Moisture) +',round(as.double(model$coefficients[[2]]),3),
                        '  R^2 =', round(summary(model)$r.squared,3),
                        '\n', 'Linear model red (excluding) => ', round(as.double(model_exclude$coefficients[[1]]),3),
                        'ln(Moisture) +',round(as.double(model_exclude$coefficients[[2]]),3),
                        '  R^2 =', round(summary(model_exclude)$r.squared,3))) +
  theme(plot.subtitle = element_text(face = 'italic')) +
  geom_smooth(method = lm, formula = y ~ x,linewidth = 1.5, color = 'purple') +
  geom_smooth(data = temp |> filter(!possible_user_err & soilp_m > 0), method = lm, formula = y ~ x,linewidth = 1.5, color = 'red') +
  theme_bw(base_size = 13)
  


# Soil moisture vs Methane Flux producing logarithmic relationship 
#(R^2 of 0.48 when you do not exclude modified z-score outliers)

model <- lm(ch4_F_o ~ log(soilp_m), data = temp |> filter(!ch4_outliers & soilp_m > 0))
model_exclude <- lm(ch4_F_o ~ log(soilp_m), data = temp |> 
                      filter(!ch4_outliers & soilp_m > 0 & !possible_user_err))

temp |> filter(!ch4_outliers & soilp_m > 0) |>
  ggplot(aes(soilp_m,ch4_F_o)) + 
  geom_point(aes(color = possible_user_err)) + 
  labs(x = 'Soil Moisture' ,
       y = 'Methane Flux',
       color = 'Point attributable to user error',
       title = 'Interesting Log Relationship',
       subtitle = paste('Linear model (including) => ', round(as.double(model$coefficients[[1]]),3),
                        'ln(Moisture) +',round(as.double(model$coefficients[[2]]),3),
                        '  R^2 =', round(summary(model)$r.squared,3),
                        '\n', 'Linear model (excluding) => ', round(as.double(model_exclude$coefficients[[1]]),3),
                        'ln(Moisture) +',round(as.double(model_exclude$coefficients[[2]]),3),
                        '  R^2 =', round(summary(model_exclude)$r.squared,3))) +
  theme(plot.subtitle = element_text(face = 'italic')) +
  geom_smooth(method = lm, formula = y ~ log(x),linewidth = 1.5, color = 'purple') +
  geom_smooth(data = temp |> filter(!possible_user_err & soilp_m > 0), method = lm, formula = y ~ log(x),linewidth = 1.5, color = 'red') +
  theme_bw(base_size = 13)

# Both fluxes in relation to temperature

# excluding possible user err in this doesn't change anything (ASK KENDALL WHAT USER ERR FOR THIS SHOULD BE)
model <- lm(co2_F_o ~ soilp_t, data = temp |> filter(!co2_outliers))
temp |> filter(!co2_outliers) |> ggplot(aes(soilp_t, co2_F_o)) + 
  geom_point(color = 'black') + geom_smooth(method = lm, formula = y ~ exp(x), color = 'black') +
  theme_light() + 
  labs(x = 'Soil Temperature (C)', y = 'co2 Flux',
       subtitle = paste('Linear model => ', round(as.double(model$coefficients[[1]]),3),
                        'Temp +',round(as.double(model$coefficients[[2]]),3),
                        '  R^2 =', round(summary(model)$r.squared,3)))

model <- lm(ch4_F_o ~ soilp_t, data = temp |> filter(!ch4_outliers))
temp |> filter(!ch4_outliers) |> ggplot(aes(soilp_t, ch4_F_o)) + 
  geom_point(color = 'black') + geom_smooth(method = lm, color = 'black') +
  theme_light() + 
  labs(x = 'Soil Temperature (C)', y = 'ch4 Flux',
       subtitle = paste('Linear model => ', round(as.double(model$coefficients[[1]]),3),
                        'Temp +',round(as.double(model$coefficients[[2]]),3),
                        '  R^2 =', round(summary(model)$r.squared,3)))


# takes in list of deadband times and gets an r2 and flux for each
# db_to_dat <- function(df,group,time,gas,db){
#   results <- tibble(db = db,r2 = NA, flux = NA)
#   for(dead_band in length(db)){
#     flux_dat <- ffi_compute_fluxes(df,
#                                    group_column = group,
#                                    time_column = time,
#                                    gas_column = gas,
#                                    dead_band = db[dead_band])
#     results$r2[dead_band] <- flux_dat$lin_r.squared
#     results$flux[dead_band] <- flux_dat$lin_flux.estimate
#   }
#   return(results)
# }
# 
# db <- c(0,5,10,20)
# temp |> 
#   filter(day(TIMESTAMP) < 8) |> 
#   group_by(day(TIMESTAMP),ampm,Collar,RepNum,co2_F_o) |> 
#   reframe(db_to_dat(temp,'co2_F_o','TIMESTAMP','co2',db))
# 







# testing this stuff so dont worry about it
# man_temp <- as.tibble(c(ffi_compute_fluxes(temp,'co2_F_o','TIMESTAMP','co2_umol_m2'),
#                         select(unique(select(temp, co2_F_o, Collar, Plot, Treatment)), -co2_F_o))) |>
#   mutate(obs_length = as.numeric(TIMESTAMP_max-TIMESTAMP_min))
  # mutate(r2_0 = ffi_compute_fluxes(temp,'co2_F_o','TIMESTAMP','co2_umol_m2', 0)$lin_r.squared) |> 
  # mutate(r2_5 = ffi_compute_fluxes(temp,'co2_F_o','TIMESTAMP','co2_umol_m2', 5)$lin_r.squared) |> 
  # mutate(r2_10 = ffi_compute_fluxes(temp,'co2_F_o','TIMESTAMP','co2_umol_m2', 10)$lin_r.squared) |> 
  # mutate(r2_20 = ffi_compute_fluxes(temp,'co2_F_o','TIMESTAMP','co2_umol_m2', 20)$lin_r.squared)