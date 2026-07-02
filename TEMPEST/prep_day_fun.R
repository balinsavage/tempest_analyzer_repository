library(lubridate)
library(dplyr)
library(tidyr)
library(fluxfinder)
library(MASS)
library(broom)
library(ggplot2)


# 1. try to install fluxfinder from github -- see webpage
# 2. regular expressions - DONE
# 3. 

# Find the data files
files <- list.files(pattern = "json$", full.names = TRUE) # read about regular expressions
message("Found ", length(files), " data files")
results_list <- list()

options(fluxfinder.quiet = TRUE) # so as to not print a million things in the console

for(f in files) {
  message("Reading ", f)
  results_list[[f]] <- ffi_read_LIsmartchamber(f) 
}
# now use bind_rows() to join everything together

results <- bind_rows(results_list)

# clean up cols, map sensor labels to treatments and collars, drop rows where err != 0 bc they mess up my data
mapping <- read.csv('mapping.csv')
fintemp <- results |> rename(Collar = 'label') |>
  mutate(Collar = as.integer(unlist(Collar))) |>
  left_join(mapping, by = 'Collar') |>
  dplyr::select(-Chamber, -Version,-InstrumentModel,-InstrumentSerialNumber,-TimeZone,-DeadBand,-remark)

-1.49667-1.5*(0.04196-1.49667)
0.04196+1.5*(0.04196-1.49667)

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
fintemp|> ggplot(aes(TIMESTAMP,ch4_F_o, color = Treatment)) + geom_line() + facet_wrap(~Plot,scales = 'free_y')
# fintemp |> filter(Plot == 'Control') |> ggplot(aes(TIMESTAMP,ch4_F_o, color = Treatment,)) + geom_line() + facet_wrap(~Treatment) + labs(x= 'Date', y = 'Methane Flux') + theme(legend.position = 'none')
# fintemp |> filter(Plot == 'Freshwater') |> ggplot(aes(TIMESTAMP,ch4_F_o, color = Treatment,)) + geom_line() + facet_wrap(~Treatment) + labs(x= 'Date', y = 'Methane Flux') + theme(legend.position = 'none')
# fintemp |> filter(Plot == 'Saltwater') |> ggplot(aes(TIMESTAMP,ch4_F_o, color = Treatment,)) + geom_line() + facet_wrap(~Treatment) + labs(x= 'Date', y = 'Methane Flux') + theme(legend.position = 'none')

# maybe try to group_by dates so that you can look at each individual am/pm session in a unique plot??
# data is just a little to cramped in these plots so it couldn't hurt
