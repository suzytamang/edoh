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


#81102

#table(daily_2011$`Parameter Name`)
daily_2011 <- read_csv("/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PMdata/daily_81102_2011.csv") %>% 
  dplyr::select('State Code', 'County Code', 'Date Local', 'Arithmetic Mean') 
daily_2012 <- read_csv("/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PMdata/daily_81102_2012.csv") %>% 
  dplyr::select('State Code', 'County Code', 'Date Local', 'Arithmetic Mean') 
daily_2013 <- read_csv("/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PMdata/daily_81102_2013.csv") %>% 
  dplyr::select('State Code', 'County Code', 'Date Local', 'Arithmetic Mean') 
daily_2014 <- read_csv("/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PMdata/daily_81102_2014.csv") %>% 
  dplyr::select('State Code', 'County Code', 'Date Local', 'Arithmetic Mean') 
daily_2015 <- read_csv("/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PMdata/daily_81102_2015.csv") %>% 
  dplyr::select('State Code', 'County Code', 'Date Local', 'Arithmetic Mean') 
daily_2016 <- read_csv("/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PMdata/daily_81102_2016.csv") %>% 
  dplyr::select('State Code', 'County Code', 'Date Local', 'Arithmetic Mean') 
daily_2017 <- read_csv("/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PMdata/daily_81102_2017.csv") %>% 
  dplyr::select('State Code', 'County Code', 'Date Local', 'Arithmetic Mean') 
daily_2018 <- read_csv("/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PMdata/daily_81102_2018.csv") %>% 
  dplyr::select('State Code', 'County Code', 'Date Local', 'Arithmetic Mean') 
daily_2019 <- read_csv("/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PMdata/daily_81102_2019.csv") %>% 
  dplyr::select('State Code', 'County Code', 'Date Local', 'Arithmetic Mean') 

table(daily_2018$`State Code`)




#join EPA data-----
pm10_2011_2019 <- rbind(daily_2011, daily_2012) %>% 
  rbind(daily_2013) %>% 
  rbind(daily_2014) %>% 
  rbind(daily_2015) %>%
  rbind(daily_2016) %>%
  rbind(daily_2017) %>%
  rbind(daily_2018) %>%
  rbind(daily_2019) 

pm10_2011_2019 %<>% 
  unite("county_geocode", 'State Code':'County Code', remove=FALSE, sep="") %>% 
  distinct()
pm10_2011_2019 %<>% dplyr::select( -'County Code')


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
# 
# 
# va_pm10_2011_2019 <-pm10_2011_2019 %>%
#   inner_join(VAcounties[,c("state","county_geocode")],by="county_geocode")


va_pm10_2011_2019 <-pm10_2011_2019 %>%
  left_join(fips%>%distinct(FIPS.State,State),by=c("State Code"="FIPS.State"))



#get weekly mean of pm2.5

va10_2011_2019_m1 <- va_pm10_2011_2019 %>% 
  group_by(county_geocode, `Date Local`) %>% 
  mutate(pm_mean_day = mean(`Arithmetic Mean`)) %>% 
  distinct(State,county_geocode, `Date Local`, pm_mean_day)%>%
  ungroup()%>%
  group_by( State,ym = paste( year(`Date Local`), "-",month(`Date Local`)),county_geocode)%>%
  summarise(pm_mean_for_month=mean(pm_mean_day),
            Date2=max(`Date Local`))%>%
  arrange(county_geocode,Date2)%>%
  mutate(First_day_of_month=as.Date(paste0( as.character(year(Date2)),"-",month(Date2),"-01")))%>%
  dplyr::select(-Date2)


va10_2011_2019_CA<-va10_2011_2019_m1%>%
  filter(First_day_of_month>="2011-12-01"&First_day_of_month<="2019-11-01")%>%
  mutate(PM10quartile.nation = ntile(pm_mean_for_month, 4))%>%
  group_by(county_geocode)%>%
  mutate(PM10quartile.county = ntile(pm_mean_for_month, 4))%>%
  filter(State=="CALIFORNIA")


#write.csv(va10_2011_2019_CA,file="/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PM10monthly_with_quartileCA.csv",row.names = F)

#summary(subset(va10_2011_2019_m1,First_day_of_month>="2011-12-01"&First_day_of_month<="2019-11-01")$pm_mean_for_month)


va10_2011_2019_qu<-va10_2011_2019_m1%>%
  filter(First_day_of_month>="2011-12-01"&First_day_of_month<="2019-11-01")%>%
  mutate(PM10quartile.nation = ntile(pm_mean_for_month, 4))%>%
  group_by(county_geocode)%>%
  mutate(PM10quartile.county = ntile(pm_mean_for_month, 4))


write.csv(va10_2011_2019_qu,file="/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PM10monthly_with_quartile_all.csv",row.names = F)



#quarterly

va10_2011_2019_m1 <- va_pm10_2011_2019 %>% 
  group_by(county_geocode, `Date Local`) %>% 
  mutate(pm_mean_day = mean(`Arithmetic Mean`)) %>% 
  distinct(State,county_geocode, `Date Local`, pm_mean_day)%>%
  ungroup()%>%
  group_by( State,yq = paste( year(`Date Local`), "-",quarter(`Date Local`)),county_geocode)%>%
  summarise(pm_mean_for_quarter=mean(pm_mean_day),
            Date2=min(`Date Local`))%>%
  arrange(county_geocode,Date2)%>%
  mutate(First_day_of_quarter=as.Date(paste0( as.character(year(Date2)),"-",month(Date2),"-01")))%>%
  dplyr::select(-Date2)


va10_2011_2019_CA<-va10_2011_2019_m1%>%
  filter(First_day_of_quarter>="2011-10-01"&First_day_of_quarter<="2019-10-01")%>%
  mutate(PM10quartile.nation = ntile(pm_mean_for_quarter, 4))%>%
  group_by(county_geocode)%>%
  mutate(PM10quartile.county = ntile(pm_mean_for_quarter, 4))%>%
  filter(State=="CALIFORNIA")


write.csv(va10_2011_2019_CA,file="/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PM10quarterly_with_quartileCA.csv",row.names = F)


#yearly

va10_2011_2019_m1 <- va_pm10_2011_2019 %>% 
  group_by(county_geocode, `Date Local`) %>% 
  mutate(pm_mean_day = mean(`Arithmetic Mean`)) %>% 
  distinct(State,county_geocode, `Date Local`, pm_mean_day)%>%
  ungroup()%>%
  group_by( State,year =year(`Date Local`),county_geocode)%>%
  summarise(pm_mean_for_year=mean(pm_mean_day),
            Date2=min(`Date Local`))%>%
  arrange(county_geocode,Date2)%>%
  mutate(First_day_of_year=as.Date(paste0( as.character(year(Date2)),"-01-01")))%>%
  dplyr::select(-Date2)


va10_2011_2019_CA<-va10_2011_2019_m1%>%
  filter(First_day_of_year>="2011-01-01"&First_day_of_year<="2019-01-01")%>%
  mutate(PM10quartile.nation = ntile(pm_mean_for_year, 4))%>%
  group_by(county_geocode)%>%
  mutate(PM10quartile.county = ntile(pm_mean_for_year, 4))%>%
  filter(State=="CALIFORNIA")


write.csv(va10_2011_2019_CA,file="/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PM10yearly_with_quartileCA.csv",row.names = F)



va10_2011_2019_NY<-va10_2011_2019_m1%>%
  filter(First_day_of_month>="2011-12-01"&First_day_of_month<="2019-11-01")%>%
  mutate(PM10quartile.nation = ntile(pm_mean_for_month, 4))%>%
  group_by(county_geocode)%>%
  mutate(PM10quartile.county = ntile(pm_mean_for_month, 4))%>%
  filter(State=="NEW YORK")




write.csv(va10_2011_2019_NY,file="/Users/yliu/Library/CloudStorage/Box-Box/Yuhan Liu's Files/projects/PULSAR/PM10monthly_with_quartileNY.csv",row.names = F)

