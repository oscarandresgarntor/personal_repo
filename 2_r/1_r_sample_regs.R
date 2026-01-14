#Description: This code uses the FWL theorem to estimate the residuals of outcomes and regressors of interest with respect to controls and FEs
#Author: Oscar Andres Garnica Toro

#HD Regressions in R
#Limpiar ambiente
rm(list = ls())


#Importar paquetes y cargar librerías
require(pacman)
if (!require(pacman)) install.packages('pacman', repos = 'https://cran.rstudio.com')
pacman::p_load(tidyverse, dplyr, stargazer, ggplot2, lfe, fixest, haven, glmnet)

#Globals for directories
data <- "FOLDER"
temporals <- paste0(data, "/7.hourly_panel/2.data")
out <- "FOLDER"

#Load data
df <- read_dta(paste0(temporals, "/Culture_regs_items_3.dta"))

all_vars <- c("fac1_ps", "fac2_ps", "fac3_ps", "fac4_ps", "fac5_ps", "fac6_ps",
              "fac7_ps", "fac8_ps", "fac9_ps", "fac10_ps",
              "item_segundos", "difabs_ExtremeFlex",
              "store_region_hour_weeknum", "partyassociateid", 
              "store_region_monthnum", "date", "cashier_coordinator_id", "formato",
              "local_worker", "local_worker_depto")

df <- df[,names(df)%in%all_vars]

#print(df %>% count(is.na(difabs_ExtremeFlex))) 

df <- df%>%subset(!is.na(difabs_ExtremeFlex))

df <- df %>% mutate(items_min = 60*item_segundos)

#Transform variables
factors <- c("fac1_ps", "fac2_ps", "fac3_ps", "fac4_ps", "fac5_ps", "fac6_ps",
             "fac7_ps", "fac8_ps", "fac9_ps", "fac10_ps")
culture <- c("difabs_ExtremeFlex")
factors_culture <- c(factors, culture)
df <- df %>%
  mutate(across(all_of(factors_culture), ~ scale(.x, center = TRUE, scale = TRUE), .names = "{.col}"))%>% #Scale variables
  mutate(across(all_of(culture), ~ .x - min(.x), .names = "{.col}"))%>% #min to 0 in culture vars
  mutate(across(all_of(factors), ~ .x*difabs_ExtremeFlex, .names = "{.col}_ExFlex")) #Create interaction variables

#Generate residual for the outcome variable:
model <- feols(items_min ~  difabs_ExtremeFlex + fac1_ps + fac2_ps + fac3_ps + 
                 fac4_ps + fac5_ps + fac6_ps +
                 fac7_ps + fac8_ps + fac9_ps + fac10_ps | store_region_hour_weeknum + 
                 partyassociateid +
                 store_region_monthnum + date + cashier_coordinator_id + formato, 
               data = df)
df$resid_items <- residuals(model)

variables <- colnames(df%>%select(ends_with("ExFlex"))) #only interactions to predict residuals
#variables <- c(factors, variables)

#FWL reg. Predict residuals for indices and interactions
cont <- 1 #CREATE COUNTER TO TRACK PROGRES
for (i in variables) {
  model <- feols(as.formula(paste(i, "~ difabs_ExtremeFlex + fac1_ps + fac2_ps + fac3_ps + 
             fac4_ps + fac5_ps + fac6_ps +
             fac7_ps + fac8_ps + fac9_ps + fac10_ps | store_region_hour_weeknum + 
             partyassociateid +
             store_region_monthnum + date + cashier_coordinator_id + formato")),
                 data = df)
  df[paste0("re_", i)] <- residuals(model)
  print(paste("Progress: ", round(cont/length(variables),2)*100,"%"))
  cont <- cont + 1
}

#remove prefix re_ from colnames
df <- df%>%select(resid_items, starts_with("re_"))
colnames(df) <- gsub("^re_", "", colnames(df))

#Only keep relevant variables for regression and save data_set
write_dta(df, paste0(out, "/residuals_items_pooled_sections.dta"))