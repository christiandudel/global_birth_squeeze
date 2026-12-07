### Adapted from https://github.com/Henrik-Alexander/global_birth_squeezes/


### Helper function ############################################################

  rmsd <- function(pred, obs) {
    if(length(pred)!=length(obs)) stop("Input vectors must have the same length!")
    
    sqrt(sum((obs-pred)^2) / length(pred))
    
  }

  
### Packages ###################################################################

  library(data.table)
  library(ggplot2)
  library(stringr)
  library(dplyr)
  library(tidyverse)
  library(ggrepel)
  library(writexl) 

  
### Set how figures look #######################################################

  options(scipen=999)
  
  theme_set(theme_test(base_size=12, base_family="serif"))
  theme_update(panel.grid.major=element_line(linewidth=0.2, linetype="dotted", colour="lightgrey"),
               axis.text=element_text(colour="black"),
               strip.background = element_rect(fill="white"),
               strip.text = element_text(face="bold"),
               legend.position="bottom", 
               panel.spacing = unit(0.5, "cm"),
               plot.margin = margin(0.1, 0.5, 0.1, 0.1, "cm"),
               axis.title=element_text(face="bold")
  )

  
### Load WPP data ##############################################################
  
  # Load the adult sex ratios
  load("data/wpp_pop_adult_sr.Rda")
  
  # Load the wpp locations
  load("data/wpp_location.Rda")


### Male fertility data (subnational) ##########################################

  # Create the female, male TFR and adult population sex ratio data
  files_fert_country <- list.files("Download/Male fertility/", pattern="fertility_", full.names = TRUE)
  lapply(files_fert_country, load, envir = .GlobalEnv)
  
  # Bind the country files
  fert_subnational <- rbindlist(mget(ls(pattern="^fert_")), fill=TRUE, idcol="country")
  
  # Clear the country name
  fert_subnational[, country:=str_to_title(str_remove(country, "^fert_"))]
  
  # Re-estimate the TFR ratio
  fert_subnational[, tfr_ratio:=tfr_male/tfr_female]
  
  # Create a data column
  fert_subnational[, data:="Subnational fertility data"]
  
  # Remove very low estimates of male and female TFR
  fert_subnational <- fert_subnational[tfr_female>0.5 & tfr_male>0.5, ]
  
  # Drop excess columns
  fert_subnational[, ':='(entity=NULL, state=NULL, mac_male=NULL, mac_female=NULL, mac_diff=NULL)]

  
### Male fertility (national) ##################################################
  
  # Load the national male TFR
  load("Download/Male fertility/male_national_fertility.Rda")

  # Merge the country TFR with the wpp adult population
  fert_national <- merge(ccd, wpp_pop_adult, by.x=c("country", "year"), by.y=c("region", "year"), all.x=TRUE)
  
  
### Recode country names #######################################################
  
  # Which countries need recoding?
  recode_countries <- unique(fert_national$country[is.na(fert_national$pop_male)])
  for(country in recode_countries) {cat("ccd$country[ccd$county==", paste0("\"", country, "\""), "] <- ", paste0("\"", country, "\""), "\n")}
  
  # U.S.A and West Germany
  ccd$country[ccd$county== "Central African Republic (the)" ] <-  "Central African Republic" 
  ccd$country[ccd$county== "Comoros (the)" ] <-  "Comoros" 
  ccd$country[ccd$county== "Congo (the Democratic Republic of the)" ] <-  "Democratic Republic of the Congo" 
  ccd$country[ccd$county== "Congo (the)" ] <-  "Congo" 
  wpp_pop_adult$country[wpp_pop_adult$county== "CÃ´te d'Ivoire" ] <-  "Côte d'Ivoire" 
  ccd$country[ccd$county== "Dominican Republic (the)" ] <-  "Dominican Republic" 
  ccd$country[ccd$county== "East Germany" ] <-  "East Germany" 
  ccd$country[ccd$county== "England and Wales" ] <-  "United Kingdom" 
  ccd$country[ccd$county== "Gambia (the)" ] <-  "Gambia" 
  ccd$country[ccd$county== "Hong Kong" ] <-  "China, Hong Kong SAR" 
  ccd$country[ccd$county== "Korea (the Republic of)" ] <-  "Republic of Korea" 
  ccd$country[ccd$county== "Lao People's Democratic Republic (the)" ] <-  "Lao People's Democratic Republic" 
  ccd$country[ccd$county== "Macedonia (the former Yugoslav Republic of)" ] <-  "North Macedonia" 
  ccd$country[ccd$county== "Moldova (the Republic of)" ] <-  "Republic of Moldova" 
  ccd$country[ccd$county== "Netherlands (the)" ] <-  "Netherlands" 
  ccd$country[ccd$county== "Niger (the)" ] <-  "Niger" 
  ccd$country[ccd$county== "Palestine, State of" ] <-  "Palestine, State of" 
  ccd$country[ccd$county== "Philippines (the)" ] <-  "Philippines" 
  ccd$country[ccd$county== "Rumania" ] <-  "Romania" 
  ccd$country[ccd$county== "Russian Federation (the)" ] <-  "Russian Federation" 
  ccd$country[ccd$county== "Sudan (the)" ] <-  "Sudan" 
  ccd$country[ccd$county== "Swaziland" ] <-  "Swaziland" 
  ccd$country[ccd$county== "Taiwan" ] <-  "China, Taiwan Province of China" 
  ccd$country[ccd$county== "Tanzania, United Republic of" ] <-  "United Republic of Tanzania" 
  wpp_pop_adult$country[wpp_pop_adult$county== "TÃ¼rkiye"  ] <-  "Turkey"
  ccd$country[ccd$county== "U.S.A" ] <-  "United States of America" 
  ccd$country[ccd$county== "United Kingdom of Great Britain and Northern Ireland (the)" ] <-  "United Kingdom" 
  ccd$country[ccd$county== "United States" ] <-  "United States of America" 
  ccd$country[ccd$county== "United States of America (the)" ] <-  "United States of America" 
  ccd$country[ccd$county== "West Germany" ] <-  "West Germany" 
  ccd$country[ccd$county== "Yugoslavia" ] <-  "Yugoslavia" 
  
  # Merge the country TFR with the wpp adult population
  fert_national <- merge(ccd, wpp_pop_adult, by.x=c("country", "year"), by.y=c("region", "year"))


# Preparations for regression ##################################################

  # Combine the national and the subnaitonal data
  fert_global <- rbindlist(list(fert_subnational, fert_national), fill=TRUE)
  
  # Remove the unncecessary columns
  fert_global[, ':='(country.y=NULL, cntry=NULL, tfr2=NULL, U=NULL, ï..country=NULL)]
  
  # Assign outliers
  fert_global[, outlier:=ifelse(asr_20_39>3|asr_20_39<0.3, TRUE, FALSE)]
  
  # Create the log data
  fert_global[, log_tfr_male:=log(tfr_male)]
  fert_global[, log_tfr_female:=log(tfr_female)]
  fert_global[, log_asr:=log(asr_20_39)]

  
### Run regression #############################################################  
  
  # Estimate the regression model
  model_approximation <- lm(log_tfr_male~log_tfr_female + log_asr, data=fert_global[data != "Human Fertility Collection", ])
  

### Estimate the postponement model ############################################

  # Estimate the postponement model
  fert_global[, log_asr_postponement:=log(asr_25_49)]
  
  # Estimate the regression model
  model_postponement <- lm(log_tfr_male~log_tfr_female + log_asr_postponement, data=fert_global[data != "Human Fertility Collection", ])
  

### Model age gap ##############################################################

  # Estimate the postponement model
  fert_global[, log_asr_agegap:=log(males_25_44/females_20_39)]
  
  # Estimate the regression model
  model_agegap <- lm(log_tfr_male~log_tfr_female + log_asr_agegap, data=fert_global[data != "Human Fertility Collection", ])

  
### Save models ################################################################
  
  # Create a list of the models
  regression_models <- mget(ls(pattern = "^model_"))
  summary_models <- lapply(regression_models, summary)
  
  # Save the model
  save(regression_models, file="results/model_tfr_approximation.Rda")
  

### Predict male TFR ########################################################### 

  # Load the world tfr
  load("data/wpp_tfr.Rda")
  load("data/wpp_pop_adult_sr.Rda")
  
  # Load the regression models
  load("results/model_tfr_approximation.Rda")
  
  # Merge the TFR and the adult sex ratio
  wpp_tfr_pop <- merge(x=wpp_tfr, y=wpp_pop_adult, by=c("region", "location_code", "year"),
                       suffixes = c("_tfr", "_pop"))
  
  # Remove the holy sea
  wpp_tfr_pop <- wpp_tfr_pop[region!="Holy See"]
  
  # Clean the region label
  wpp_tfr_pop[, region_label := str_remove(region, "\\(.+\\)")]
  
  # Rename the TFR variable
  wpp_tfr_pop[, log_tfr_female:=log(tfr)]
  wpp_tfr_pop[, log_asr:=log(asr_20_39)]
  wpp_tfr_pop[, log_asr_agegap:=log(males_25_44/females_20_39)]
  wpp_tfr_pop[, log_asr_postponement:=log(asr_25_44)]
  
  # Predict the data
  tfr_prediction <- lapply(regression_models, predict, newdata = wpp_tfr_pop, se.fit=TRUE, interval="prediction", level=0.9)
  
  # Extract the model fit
  tfr_prediction <- lapply(tfr_prediction, function(fit) as.data.table(exp(fit$fit)))
  
  # Create an index Row
  tfr_prediction <- lapply(tfr_prediction, function(x) x[, .(.I, fit, lwr, upr)])
  
  # Bind the results
  tfr_prediction <- rbindlist(tfr_prediction, idcol = "model")
  
  # Create the wide data
  tfr_prediction <- dcast(tfr_prediction, "I ~ model", value.var =c("fit", "lwr", "upr"), sep = ".")
  
  # Attach the prediction to the original data
  wpp_tfr_pop <- bind_cols(wpp_tfr_pop, tfr_prediction)
  
  # Create long data
  wpp_tfr_pop <- melt(wpp_tfr_pop, id.vars=c("region", "location_code", "year", "variant_tfr", "tfr", "region_label", "log_asr_agegap"), measure.vars= measure(value.name, model, sep = "."), variable.factor = F)
  
  # Estimate the relative difference
  wpp_tfr_pop[, tfr_diff := (fit-tfr)/tfr]  
  wpp_tfr_pop[, tfr_diff_upr := (upr-tfr)/tfr]
  wpp_tfr_pop[, tfr_diff_lwr := (lwr-tfr)/tfr]
  
  # Estimate the cross-overs
  wpp_tfr_pop <- wpp_tfr_pop[order(model, region, variant_tfr,  year), ]
  wpp_tfr_pop[, cross_over:= ifelse(lag(tfr)<lag(fit)&tfr>fit, 1, 0), by=.(model, region)]
  wpp_tfr_pop[cross_over==1 & region %in% c("India", "China", "Republic of Korea")]
  
  # Merge with the location data
  wpp_tfr_pop <- merge(wpp_tfr_pop, unique(wpp_location), by="region", all.x=T, all.y=F, allow.cartesian = T)
  
  # Clean the sdg region label
  wpp_tfr_pop$sdg_region <- str_remove(wpp_tfr_pop$sdg_region, "\\(.+\\)")
  
  # Make the model an ordered factor
  wpp_tfr_pop[, model := factor(model, levels = c("model_approximation", "model_postponement", "model_agegap"))]
  
  # World level decline in male fertility
  wpp_tfr_pop[year %in% c(1950, 2024) & model == "model_agegap" & variant_tfr == "Medium" & region == "World", ]
  
  # Save the data
  save(wpp_tfr_pop, file="data/wpp_male_tfr_prediction.Rda")
  
  # Estimate the share of countries with higher male TRR
  wpp_tfr_pop[year %in% c(1950, 2025, 2100) & location_type=="Country/Area" & variant_tfr=="Medium", .(higher_men=mean(ifelse(tfr_diff>0, 1, 0))), by=.(year, model)]
  
  # Range of the difference
  wpp_tfr_pop[location_type=="Country/Area" & variant_tfr=="Medium", .(range=100*range(tfr_diff)), by=model]
  
  # Select the best model
  wpp_tfr_pop <- wpp_tfr_pop[model == "model_agegap", ]

  
### Simple figures #############################################################  
  
# # Find the maximum and minimum tfr difference
# wpp_tfr_pop[which.min(wpp_tfr_pop$tfr_diff), ]
# wpp_tfr_pop[which.max(wpp_tfr_pop$tfr_diff), ]

  # Estimate the share of higher countries
  wpp_tfr_pop[, male_birth_squeeze:=ifelse(tfr_diff>0, 1, 0)]
  
  wpp_tfr_pop[variant_tfr=="Medium"&location_type=="Country/Area", .(.N) , by=.(year, male_birth_squeeze, model)] |> 
    ggplot(aes(x=year, y=N, fill=factor(male_birth_squeeze))) + 
    geom_col() +
    geom_vline(xintercept = 2024) +
    scale_fill_viridis_d("", option="D", labels=c("Higher female TFR", "Higher male TFR")) +
    scale_x_continuous("Year", breaks = seq(1950, 2100, by=10), expand = c(0, 0)) +
    scale_y_continuous("Number of countries", expand=c(0, 0), n.breaks=10) 
  
  # Plot the cross-overs and the male-female excess
  male_birth_sqeezes <- wpp_tfr_pop[variant_tfr=="Medium"&location_type=="Country/Area", .(.N), by=.(male_birth_squeeze, year, sdg_region)]
  ggplot(data=male_birth_sqeezes, aes(x=year, y=N, fill=factor(male_birth_squeeze))) +
    geom_col() +
    geom_vline(xintercept = 2025, linetype="dashed", colour="grey") +
    facet_wrap(~ sdg_region, scales="free_y", ncol=2) +
    scale_x_continuous("Year", expand=c(0, 0), breaks=seq(1950, 2100, by=25)) +
    scale_y_continuous("Number of countries", expand=c(0, 0), n.breaks=8) +
    scale_fill_viridis_d(labels=c("Higher TFRw", "Higher TFRm"), begin=0.2, end=0.7) +
    theme(legend.title=element_blank(),
          axis.text.x=element_text(angle=45, vjust=1, hjust=1))


### Save simplified ############################################################

  # By region/country
  select1 <- wpp_tfr_pop |> 
              filter(!is.na(sdg_region) & sdg_region!="" & variant_tfr=="Medium") |> 
              group_by(year,sdg_region) |> 
              summarize(TFRm=sum(ifelse(tfr_diff>=0, 1, 0)),
                        TFRw=sum(ifelse(tfr_diff<0, 1, 0)))
  
  # Whole world
  select2 <- wpp_tfr_pop |> 
                filter(!is.na(sdg_region) & sdg_region!="" & variant_tfr=="Medium") |>
                group_by(year) |> 
                summarize(TFRm=sum(ifelse(tfr_diff>=0, 1, 0)),
                          TFRw=sum(ifelse(tfr_diff<0, 1, 0)))

  # Save
  write_xlsx(select1,path="Results/by_region.xlsx")
  write_xlsx(select2,path="Results/global.xlsx")
  
  
### Save TFRs ##################################################################  
  
  # By region/country
  select3 <- wpp_tfr_pop |> 
    filter(region=="World" & variant_tfr=="Medium") |>
    select(region,year,tfr,fit) |> 
    rename("TFRw"="tfr",
           "TFRm"="fit")
  
  # Whole world
  select4 <- wpp_tfr_pop |> 
    filter(location_type=="Country/Area" & variant_tfr=="Medium") |>
    select(region,year,tfr,fit) |> 
    rename("TFRw"="tfr",
           "TFRm"="fit")
  
  # Save
  write_xlsx(select3,path="Results/tfr_by_region.xlsx")
  write_xlsx(select4,path="Results/tfr_global.xlsx")
  