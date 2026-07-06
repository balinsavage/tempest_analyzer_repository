library(lubridate)
library(tidyr)
library(fluxfinder)
library(dplyr)
library(broom)
library(ggplot2)
library(readr)

# Soil probe documentation: https://stevenswater.com/products/hydraprobe/


# Find the data files
files <- list.files(pattern = "json$", path='TEMPEST/', full.names = TRUE) # read about regular expressions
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

# clean up cols, map sensor labels to treatments and collars, drop rows where err != 0 bc they mess up my data
mapping <- read_csv('mapping.csv')
fintemp <- results |> 
  mutate(Collar = as.integer(Collar)) |>
  left_join(mapping, by = 'Collar')

# 1. Fluxes over time, colored by treatment (point plot)
# It's ALWAYS a good idea to visualize raw data

# 2. Same plot but boxplot (group is treatment) or other summarization

# 3. TEMPEST 4 flood was 6 AM Monday through 5 PM Thursday the 11th
# add a visual indicator (perhaps using geom_ribbon) for this

# 3.5. Plot soil probe data (temp, vwc, EC) over time

# 4. Are there flux outliers to consider filtering?

# 5. Is there a relationship between CO2 and CH4 fluxes?
# As soil gets very wet we do expect CO2 to go down and CH4 to go up

# 6. Is there a relationship between soil temp and fluxes?
# What about soil moisture?
# Start with visual exploration but you can also calculate (do a test)

# 7. You could compute Q10 (temperature sensitivity) 
# See https://github.com/Julianna-Mullen/JM_TreeFlux/issues/12
# Probably on a per-plot basis, at least to start


