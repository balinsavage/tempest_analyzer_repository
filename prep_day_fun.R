library(lubridate)
library(tidyr)
library(fluxfinder)
library(dplyr)
library(broom)
library(ggplot2)
library(readr)

# Soil probe documentation: https://stevenswater.com/products/hydraprobe/

# 1. try to install fluxfinder from github -- see webpage
# 2. regular expressions - DONE
# 3. 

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

-1.49667-1.5*(0.04196-1.49667)
0.04196+1.5*(0.04196-1.49667)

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


# create new column for day of treatment

fintemp <- fintemp |> mutate(daynum = day(TIMESTAMP) - 6)

# create new column for specifying if it was an am or pm treatment

fintemp <- fintemp |> mutate(ampm = 
   ifelse(as.integer(hour(TIMESTAMP))>12, 'pm', 'am'))

# cleaning up for rows that have a nonzero 'err' impacting their flux values + adding outlier column

temperr_ch4<- unique(dplyr::select(fintemp,ch4_F_o)[which(dplyr::select(fintemp, err) != 0),])
temperr_col<- unique(dplyr::select(fintemp,Collar)[which(dplyr::select(fintemp, err) != 0),])

rm(temperr_ch4)
rm(temperr_col)

fintemp <- filter(fintemp, !(ch4_F_o %in% temperr_ch4 & Collar %in% temperr_col))

fintemp <- fintemp |> mutate(outlierco2 = ifelse(co2_F_o>17.715|co2_F_o< -6.405,TRUE,FALSE))
fintemp <- fintemp |> mutate(outlierch4 = ifelse(ch4_F_o>2.349|ch4_F_o< -3.805,TRUE,FALSE))


# test plot of ch4 flux over time line plot faceted between treatment groups with color depending on the plot + control plot test graph
fintemp|> ggplot(aes(TIMESTAMP,ch4_F_o, color = Treatment)) + geom_line(aes(group = Collar)) + facet_wrap(~Plot,scales = 'free_y')
# fintemp |> filter(Plot == 'Control') |> ggplot(aes(TIMESTAMP,ch4_F_o, color = Treatment,)) + geom_line() + facet_wrap(~Treatment) + labs(x= 'Date', y = 'Methane Flux') + theme(legend.position = 'none')
# fintemp |> filter(Plot == 'Freshwater') |> ggplot(aes(TIMESTAMP,ch4_F_o, color = Treatment,)) + geom_line() + facet_wrap(~Treatment) + labs(x= 'Date', y = 'Methane Flux') + theme(legend.position = 'none')
# fintemp |> filter(Plot == 'Saltwater') |> ggplot(aes(TIMESTAMP,ch4_F_o, color = Treatment,)) + geom_line() + facet_wrap(~Treatment) + labs(x= 'Date', y = 'Methane Flux') + theme(legend.position = 'none')

# maybe try to group_by dates so that you can look at each individual am/pm session in a unique plot??
# data is just a little to cramped in these plots so it couldn't hurt
