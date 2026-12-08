library(dplyr)
library(lubridate)
library(tidyr)
library(tidyverse)
library(padr)
library(ggplot2)
library(plotly)

#calls for service disputes
call_data <- read.csv("NYPD_calls_2024.csv")

#event permits for 2024
permit_data <- read.csv("NYC_Permit_Events_2024.csv")

class(call_data$INCIDENT_DATE)
class(permit_data$Start.Date.Time)

#put in ascending order by precinct
call_data_clean <- call_data %>%
  arrange(NYPD_PCT_CD)

#turn the dates into actual dates
call_data_clean$INCIDENT_DATE <- mdy(call_data_clean$INCIDENT_DATE)

#sort by time and seperate multiple precincts
permit_data_clean <- permit_data %>%
  arrange(Start.Date.Time) %>% 
  separate_wider_delim(Police.Precinct, 
                       delim = ",",
                       names_sep = "_",
                       too_few = "align_start") %>%
  separate_wider_delim(Start.Date.Time, 
                       delim = " ",
                       names_sep = "_",
                       too_few = "align_start")

#turn the dates into actual dates
permit_data_clean$Start.Date.Time_1 <- mdy(permit_data_clean$Start.Date.Time_1 )

#frequency table for precincts
precinct_freq_table <- table(call_data_clean$NYPD_PCT_CD)
print(precinct_freq_table)

#create a df for freq
nice_freq_table <- as.data.frame(precinct_freq_table)
colnames(nice_freq_table) <- c("Precinct", "Number of calls for 2024")

#freq table by boro
boro_freq_table <- table(call_data_clean$BORO_NM)
print(boro_freq_table)
nice_boro_freq_table <- as.data.frame(boro_freq_table)
colnames(nice_boro_freq_table) <- c("Boro", "Calls in 2024")

#event frequency by borough
boro_freq_table_permit <- table(permit_data_clean$Event.Borough)
print(boro_freq_table_permit)
nice_permit_boro_freq_table <- as.data.frame(boro_freq_table_permit)
colnames(nice_boro_freq_table) <- c("Boro", "Events in 2024")

#permits by day
Permits_by_day <- permit_data_clean %>%
  select(Start.Date.Time_1, starts_with("Police.Precinct"))%>%
  pivot_longer(
    cols = starts_with("Police.Precinct"),
    values_to = "Precinct"
  ) %>%
  filter(!is.na(Precinct), Precinct !="")
  

#frequency table for precincts
precinct_event_freq_table <- table(Permits_by_day$Precinct)
print(precinct_event_freq_table)

#create a df for freq
nice_freq_table2 <- as.data.frame(precinct_event_freq_table)
colnames(nice_freq_table2) <- c("Precinct", "Number of events for 2024")

#subset data from precinct with the least number of events
Least_events <- subset(Permits_by_day, Precinct == 67)
print(Least_events)
Least_events_table <- as.data.frame(Least_events)
colnames(Least_events) <- c("PLACE_DATE","name", "events_in_2024")

#subset of data from the same precinct about calls made
Calls_least_events <- subset(call_data_clean, NYPD_PCT_CD == 67)
print(Calls_least_events)
Calls_least_events_table <- as.data.frame(Calls_least_events)

#new packages needed
install.packages("xts")
library(TTR)
library(forecast)

min(call_data_clean$INCIDENT_DATE)
min(call_data_clean$INCIDENT_TIME)

#911 calls time series
calls_per_day <- call_data_clean %>%
  count(INCIDENT_DATE)
ts_1 <- ts(data = calls_per_day$n,
         frequency = 365)

autoplot(ts) +
  ggtitle("Family Dispute 911 Calls in 2024")
decomposed <- decompose(ts_1)
autoplot(decomposed)

calls_per_hour <- call_data_clean %>%
  mutate(Incident_DayTime = ymd_hms(paste(INCIDENT_DATE, INCIDENT_TIME)),
         Hour = floor_date(Incident_DayTime, unit = "hour")) %>%
  count(Hour)
ts <- ts(data = calls_per_hour$n,start = c(2024, 1),
         frequency = 24)
autoplot(ts) +
  ggtitle("911 calls by hour")
decomposed <- decompose(ts)
autoplot(decomposed)

#event permit time series
event_calls_per_day <- permit_data_clean %>%
  count(Start.Date.Time_1)
ts_2 <- ts(data = event_calls_per_day$n,
         frequency = 365)

autoplot(ts_2) +
  ggtitle("Events in NYC in 2024")
decomposed_2 <- decompose(ts_2)
autoplot(decomposed_2)

permit_calls_per_hour <- permit_data_clean %>%
  mutate(Incident_DayTime = ymd_hms(paste(Start.Date.Time_1, Start.Date.Time_2)),
         Hour = floor_date(Incident_DayTime, unit = "hour")) %>%
  count(Hour)
ts_3 <- ts(data = calls_per_hour$n, start = c(2024, 1),
         frequency = 24)
autoplot(ts_3) +
  ggtitle("Events by hour")
decomposed_3 <- decompose(ts)
autoplot(decomposed_3)

#trend graph
trend1 <- decomposed$trend
trend2 <- decomposed_3$trend

TREND_PLOT <- ts.plot(trend1, trend2,
        col = c("red", "black"),
        lty = 1:2,
        ylab = "trends",
        main = "Comparison of calls to event trends")

CALLS_TO_EVENTS_PLOT <- ts.plot(ts_1, ts_2,
        col = c("red", "black"),
        lty = 1:2,
        xlab = "2024",
        ylab = "total number of events",
        main = "Comparison of calls to events")


print(Ccf(ts_1, ts_2,
      main = "Calls vs Event Time Series"))

TS_4 <- diff(ts_1, lag = 30)
TS_5 <- diff(ts_2, lag = 30)

#autocorrelation
print(Ccf(TS_4,TS_5))
      
print(Ccf(permit_data_clean$Start.Date.Time_1, call_data_clean$INCIDENT_DATE))

#for smoothing
calls_per_day <- call_data_clean %>%
  count(INCIDENT_DATE)
SMOOTH_TS1 <- ts(data = calls_per_day$n,start(2024,1),
           frequency = 12)

event_calls_per_day <- permit_data_clean %>%
  count(Start.Date.Time_1)
SMOOTH_TS2 <- ts(data = event_calls_per_day$n,start(2024,1),
           frequency = 12)

#holt Winters
HW2 <- HoltWinters(SMOOTH_TS1)
HW1 <- HoltWinters(SMOOTH_TS2)

plot(HW2)
plot (HW1)
