library(tidyverse)
library(lubridate)
library(dbplyr)
library(RSQLite)
library(survival)
source('../../~lib/Functions.R')

ukb <- dbConnect(SQLite(), dbname = "../!data/UKB.db")
dbListTables(ukb)

dat <- tbl(ukb, 'sociodemo') %>% 
  left_join(tbl(ukb, 'clinical')        , by='eid') %>% 
  left_join(tbl(ukb, 'lifestyle')       , by='eid') %>% 
  left_join(tbl(ukb, 'mental')          , by='eid') %>% 
  left_join(tbl(ukb, 'physical')        , by='eid') %>% 
  left_join(tbl(ukb, 'biochem')         , by='eid') %>% 
  left_join(tbl(ukb, 'out_coded_dthadm'), by='eid') %>% 
  collect()

exc <- read_csv('../!data/w7155_2023-04-25.csv', col_names=F)
dat <- dat %>% filter(!(eid %in% exc$X1))
rm(exc); gc()

dbDisconnect(ukb)
rm(ukb)


# Employment data ---------------------------------------------------------

dat_occu <- haven::read_dta('J:/GPPC/Research/UKBProjects/UKB projects, data and publications/Application 71392 Strawbridge/Data/online_follow-up/work_environment.dta')

