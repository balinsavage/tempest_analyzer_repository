library(lubridate)
library(tidyr)
library(fluxfinder)
library(dplyr)
library(broom)
library(ggplot2)
library(readr)

# Soil probe documentation: https://stevenswater.com/products/hydraprobe/


# Find the data files
files <- list.files(pattern = "json$", path='TEMPEST/', full.names = TRUE) 
message("Found ", length(files), " data files")
results_list <- list()

options(fluxfinder.quiet = TRUE) # so as to not print a million things in the console

for(f in files) {
  message("Reading ", f)
  results_list[[f]] <- ffi_read_LIsmartchamber(f, concentrations = FALSE) |> 
    # convert to tibble and down-select columns to make it easier to work with
    as_tibble() |> 
    select(Collar = label, TIMESTAMP, ch4_F_o, starts_with("soilp"), co2_F_o)
}
# now use bind_rows() to join everything together

results <- bind_rows(results_list)

# clean up cols, map sensor labels to treatments and collars, drop rows where err != 0 bc they mess up the data
mapping <- read_csv('mapping.csv',show_col_types = FALSE)
temp <- results |> 
  mutate(Collar = as.integer(Collar)) |>
  left_join(mapping, by = 'Collar')



# Outliers 1: gets rid of impossible measurements (e.g. negative co2 flux, co2 flux > 100, etc.)
temp <- temp |> filter(co2_F_o > 0 & co2_F_o < 100) 
 
temp <- temp |> filter(ch4_F_o > -30 & ch4_F_o < 10)

# Outliers 2: statistically improbable values using median absolute deviation, returns logical vector
is_outlier <- function(x) {
  modz <- 0.6745*(x-median(x))/abs(median(x - median(x)))
  outliers <- modz > 3.5
  for(i in 1:length(outliers)){if(is.na(outliers[i])){outliers[i] <- FALSE}}
  return(outliers)
}

# Soil moisture vs Methane Flux producing logarithmic relationship (R^2 of 0.48)
temp %>%
  ggplot(aes(soilp_m,ch4_F_o)) + 
  geom_point() +
  labs(x = 'Soil Moisture' , y = 'Methane Flux', title = 'Interesting Log Relationship') +
  geom_smooth(method = lm, formula = y ~ log(x))

# Equation and R^2 of the line of best fit
mod <- lm(ch4_F_o ~ log(soilp_m), data = temp)
summary(mod)

