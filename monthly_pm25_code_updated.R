library(ggplot2)
library(dplyr)

library(knitr)
#library(survey)
# library(glmnet)
# library(psych)
# library(ggpubr)
# library(lme4)
# library(lmerTest)
#library(kableExtra)
library(stringr)
#library(MASS)
library(survival)
#library(survminer)
#library(mice)
#require(haven)

# Use the following require() if rendering with html output instead of notebook
require(Hmisc)
#require(rms)

library(tidyverse)
library(magrittr)
library(lubridate)
library(hrbrthemes)


#data ---- https://aqs.epa.gov/aqsweb/airdata/download_files.html#AQI


#88101
daily_2011 <- read_csv("/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PMdata/daily_88101_2011.csv") %>% 
  dplyr::select('State Code', 'County Code', 'Date Local', 'Arithmetic Mean') 
daily_2012 <- read_csv("/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PMdata/daily_88101_2012.csv") %>% 
  dplyr::select('State Code', 'County Code', 'Date Local', 'Arithmetic Mean') 
daily_2013 <- read_csv("/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PMdata/daily_88101_2013.csv") %>% 
  dplyr::select('State Code', 'County Code', 'Date Local', 'Arithmetic Mean') 
daily_2014 <- read_csv("/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PMdata/daily_88101_2014.csv") %>% 
  dplyr::select('State Code', 'County Code', 'Date Local', 'Arithmetic Mean') 
daily_2015 <- read_csv("/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PMdata/daily_88101_2015.csv") %>% 
  dplyr::select('State Code', 'County Code', 'Date Local', 'Arithmetic Mean') 
daily_2016 <- read_csv("/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PMdata/daily_88101_2016.csv") %>% 
  dplyr::select('State Code', 'County Code', 'Date Local', 'Arithmetic Mean') 
daily_2017 <- read_csv("/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PMdata/daily_88101_2017.csv") %>% 
  dplyr::select('State Code', 'County Code', 'Date Local', 'Arithmetic Mean') 
daily_2018 <- read_csv("/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PMdata/daily_88101_2018.csv") %>% 
  dplyr::select('State Code', 'County Code', 'Date Local', 'Arithmetic Mean') 
daily_2019 <- read_csv("/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PMdata/daily_88101_2019.csv") %>% 
  dplyr::select('State Code', 'County Code', 'Date Local', 'Arithmetic Mean') 


##88502
daily_2011_02 <- read_csv("/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PMdata/daily_88502_2011.csv") %>% 
  dplyr::select('State Code', 'County Code', 'Date Local', 'Arithmetic Mean') 
daily_2012_02 <- read_csv("/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PMdata/daily_88502_2012.csv") %>% 
  dplyr::select('State Code', 'County Code', 'Date Local', 'Arithmetic Mean') 
daily_2013_02 <- read_csv("/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PMdata/daily_88502_2013.csv") %>% 
  dplyr::select('State Code', 'County Code', 'Date Local', 'Arithmetic Mean') 
daily_2014_02 <- read_csv("/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PMdata/daily_88502_2014.csv") %>% 
  dplyr::select('State Code', 'County Code', 'Date Local', 'Arithmetic Mean') 
daily_2015_02 <- read_csv("/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PMdata/daily_88502_2015.csv") %>% 
  dplyr::select('State Code', 'County Code', 'Date Local', 'Arithmetic Mean') 
daily_2016_02 <- read_csv("/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PMdata/daily_88502_2016.csv") %>% 
  dplyr::select('State Code', 'County Code', 'Date Local', 'Arithmetic Mean') 
daily_2017_02 <- read_csv("/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PMdata/daily_88502_2017.csv") %>% 
  dplyr::select('State Code', 'County Code', 'Date Local', 'Arithmetic Mean') 
daily_2018_02 <- read_csv("/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PMdata/daily_88502_2018.csv") %>% 
  dplyr::select('State Code', 'County Code', 'Date Local', 'Arithmetic Mean') 
daily_2019_02 <- read_csv("/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PMdata/daily_88502_2019.csv") %>% 
  dplyr::select('State Code', 'County Code', 'Date Local', 'Arithmetic Mean') 


#join EPA data-----
pm_2019_2023 <- rbind(daily_2011, daily_2012) %>% 
  rbind(daily_2013) %>% 
  rbind(daily_2014) %>% 
  rbind(daily_2015) %>%
  rbind(daily_2016) %>%
  rbind(daily_2017) %>%
  rbind(daily_2018) %>%
  rbind(daily_2019) %>%
  mutate(source="88101")%>%bind_rows(rbind(daily_2011_02, daily_2012_02) %>% 
                                       rbind(daily_2013_02) %>% 
                                       rbind(daily_2014_02) %>% 
                                       rbind(daily_2015_02) %>%
                                       rbind(daily_2016_02) %>%
                                       rbind(daily_2017_02) %>%
                                       rbind(daily_2018_02) %>%
                                       rbind(daily_2019_02) %>%
                                       mutate(source="88502"))



#create a county geocode 
pm_2019_2023 %<>% 
  unite("county_geocode", 'State Code':'County Code', remove=FALSE, sep="") %>% 
  distinct()
pm_2019_2023 %<>% dplyr::select( -'County Code')


#fips code of each counties
fips<-openxlsx::read.xlsx("/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/US_FIPS_Codes.xlsx",
                          rows = c(2:3144))

# #VA counties
# VAcounties<-openxlsx::read.xlsx("/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/Copy of VASyntheticPtCountyState.xlsx")
# 
# table(VAcounties$state)
# 
fips$State<-toupper(fips$State)
fips$County.Name<-toupper(fips$County.Name)
# 
# #get CA and NY counties for now
# # CAcounties<-subset(VAcounties,state%in%c("CALIFORNIA","NEW YORK"))%>%
# #             left_join(fips,by=c("state"="State","county"="County.Name"))%>%
# #             unite("county_geocode", 'FIPS.State':'FIPS.County', remove=FALSE, sep="") %>%
# #             dplyr::select(-FIPS.State,-FIPS.County)
# 
# 
# VAcounties%<>%
#   left_join(fips,by=c("state"="State","county"="County.Name"))%>%
#   unite("county_geocode", 'FIPS.State':'FIPS.County', remove=FALSE, sep="") %>%
#   dplyr::select(-FIPS.State,-FIPS.County)


va_pm25_2011_2019 <-pm_2019_2023 %>%
  left_join(fips%>%distinct(FIPS.State,State),by=c("State Code"="FIPS.State"))


#get weekly mean of pm2.5
va_pm25_2011_2019_m1 <- va_pm25_2011_2019 %>% 
  group_by(county_geocode, `Date Local`,source) %>% 
  mutate(pm_mean_day = mean(`Arithmetic Mean`)) %>% 
  distinct(State,county_geocode, `Date Local`, pm_mean_day)%>%
  ungroup()%>%
  group_by(State,county_geocode, `Date Local`) %>% 
  summarise(pm_mean_day=mean(pm_mean_day))%>% 
  group_by( State,ym = paste( year(`Date Local`), "-",month(`Date Local`)),county_geocode)%>%
  summarise(pm_mean_for_month=mean(pm_mean_day),
            Date2=max(`Date Local`))%>%
  arrange(county_geocode,Date2)%>%
  mutate(First_day_of_month=as.Date(paste0( as.character(year(Date2)),"-",month(Date2),"-01")))%>%
  dplyr::select(-Date2)



 save(va_pm25_2011_2019_m1,file="/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PM25monthly_05052025.Rdata")
# 
# 
# CA<-va_2019_2023_m1%>%filter(state=="CALIFORNIA"&First_day_of_month>="2012-12-01"&First_day_of_month<="2013-11-01")
# 
# write.csv(va_2019_2023_m1,file="/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PM25monthly_04032025.csv")
# 
# write.csv(CA,file="/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PM25monthly_CA_2013_04032025.csv")

load("/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PM25monthly_05052025.Rdata")

va25_2011_2019_CA<-va_pm25_2011_2019_m1%>%
  filter(First_day_of_month>="2011-12-01"&First_day_of_month<="2019-11-01")%>%
  mutate(PM25quartile.nation = ntile(pm_mean_for_month, 4))%>%
  group_by(county_geocode)%>%
  mutate(PM25quartile.county = ntile(pm_mean_for_month, 4))%>%
  filter(State=="CALIFORNIA")

write.csv(va25_2011_2019_CA,file="/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PM25monthly_with_quartileCA.csv",row.names = F)

va25_2011_2019_qu<-va_pm25_2011_2019_m1%>%
  filter(First_day_of_month>="2011-12-01"&First_day_of_month<="2019-11-01")%>%
  mutate(PM25quartile.nation = ntile(pm_mean_for_month, 4))%>%
  group_by(county_geocode)%>%
  mutate(PM25quartile.county = ntile(pm_mean_for_month, 4))


write.csv(va25_2011_2019_qu,file="/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PM25monthly_with_quartile_all.csv",row.names = F)


##by quarter
va_pm25_2011_2019_m1 <- va_pm25_2011_2019 %>% 
  group_by(county_geocode, `Date Local`,source) %>% 
  mutate(pm_mean_day = mean(`Arithmetic Mean`)) %>% 
  distinct(State,county_geocode, `Date Local`, pm_mean_day)%>%
  ungroup()%>%
  group_by(State,county_geocode, `Date Local`) %>% 
  summarise(pm_mean_day=mean(pm_mean_day))%>% 
  group_by( State,yq = paste( year(`Date Local`), "-",quarter(`Date Local`)),county_geocode)%>%
  summarise(pm_mean_for_quarter=mean(pm_mean_day),
            Date2=min(`Date Local`))%>%
  arrange(county_geocode,Date2)%>%
  mutate(First_day_of_quarter=as.Date(paste0( as.character(year(Date2)),"-",month(Date2),"-01")))%>%
  dplyr::select(-Date2)


va25_2011_2019_CA<-va_pm25_2011_2019_m1%>%
  filter(First_day_of_quarter>="2011-10-01"&First_day_of_quarter<="2019-10-01")%>%
  mutate(PM25quartile.nation = ntile(pm_mean_for_quarter, 4))%>%
  group_by(county_geocode)%>%
  mutate(PM25quartile.county = ntile(pm_mean_for_quarter, 4))%>%
  filter(State=="CALIFORNIA")

write.csv(va25_2011_2019_CA,file="/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PM25quarterly_with_quartileCA_.csv",row.names = F)


##by year
va_pm25_2011_2019_m1 <- va_pm25_2011_2019 %>% 
  group_by(county_geocode, `Date Local`,source) %>% 
  mutate(pm_mean_day = mean(`Arithmetic Mean`)) %>% 
  distinct(State,county_geocode, `Date Local`, pm_mean_day)%>%
  ungroup()%>%
  group_by(State,county_geocode, `Date Local`) %>% 
  summarise(pm_mean_day=mean(pm_mean_day))%>% 
  ungroup()%>%
  group_by( State,year = year(`Date Local`),county_geocode)%>%
  summarise(pm_mean_for_year=mean(pm_mean_day),
            Date2=min(`Date Local`))%>%
  arrange(county_geocode,Date2)%>%
  mutate(First_day_of_year=as.Date(paste0( as.character(year(Date2)),"-01-01")))%>%
  dplyr::select(-Date2)


va25_2011_2019_CA<-va_pm25_2011_2019_m1%>%
  filter(First_day_of_year>="2011-01-01"&First_day_of_year<="2019-01-01")%>%
  mutate(PM25quartile.nation = ntile(pm_mean_for_year, 4))%>%
  group_by(county_geocode)%>%
  mutate(PM25quartile.county = ntile(pm_mean_for_year, 4))%>%
  filter(State=="CALIFORNIA")

write.csv(va25_2011_2019_CA,file="/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PM25yearly_with_quartileCA_.csv",row.names = F)



#see<-subset(pm_2019_2023,county_geocode=="06003")

load("/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PM25monthly_04032025.Rdata")



va25_2011_2019_NY<-va_pm25_2011_2019_m1%>%
  filter(First_day_of_month>="2011-12-01"&First_day_of_month<="2019-11-01")%>%
  mutate(PM25quartile.nation = ntile(pm_mean_for_month, 4))%>%
  group_by(county_geocode)%>%
  mutate(PM25quartile.county = ntile(pm_mean_for_month, 4))%>%
  filter(State=="NEW YORK")

write.csv(va25_2011_2019_NY,file="/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PM25monthly_with_quartileNY.csv",row.names = F)


