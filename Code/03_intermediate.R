### Adapted from https://github.com/Henrik-Alexander/global_birth_squeezes/

### Load packages ##############################################################

  library(data.table)
  library(ggplot2)


### Load data ##################################################################

  load("data/wpp_pop.Rda")
  load("data/wpp_births.Rda")
  

### Calculate TFR ##############################################################

  # Estimate the wpp TFR for women
  wpp_tfr <- wpp_births[, .(tfr=sum(asfr/1000), births=sum(births)), by=.(region, year, variant, location_code)]
  
  # Save the WPP TFR data
  save(wpp_tfr, file="Data/wpp_tfr.Rda")
  rm(wpp_tfr)
  

### Sex ratio ##################################################################
  
  # Define the age groups
  age_groups_lower <- c(20, 25, 25)
  age_groups_upper <- c(39, 44, 49)
  
  # Filter the adult population
  wpp_pop_adult <- dt_wpp_pop[age%in%20:49, ]
  
  # Create some age groups
  for (i in seq_along(age_groups_lower)) {
    
    # Select the corresponding age gorup
    tmp <- wpp_pop_adult[age %in% age_groups_lower[i]:age_groups_upper[i]]
    
    # Aggregate the data
    tmp <- tmp[, .(asr=sum(pop_male)/sum(pop_female), males=sum(pop_male), females=sum(pop_female)), by=.(region, location_code, variant, year)]
    
    # Create an age_group vector
    tmp[, age_group:=paste(age_groups_lower[i], age_groups_upper[i], sep="_")]
    
    assign(paste("sr", i, sep="_"), tmp)
    
  }
  
  # Merge the data
  wpp_pop_adult <- rbindlist(mget(ls(pattern = "sr_")))
  
  # Reshape the data to wide format
  wpp_pop_adult <- dcast(wpp_pop_adult, formula= "region + location_code + variant + year ~ age_group", value.var = c("asr", "males", "females"))
  
  # Save the data
  save(wpp_pop_adult, file="data/wpp_pop_adult_sr.Rda")