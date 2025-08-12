library(tidyverse)
library(janitor)
library(readxl)
library(skimr)
D_2019_Q1 <- read_excel("C:/Users/showi/OneDrive - Coastal Carolina University/COURSERA DATA ANALYTICS PRactice/Case study/Datasets/Divvy_Trips_2019_Q1.xlsx")#load in data
D_2020_Q1 <- read_excel("C:/Users/showi/OneDrive - Coastal Carolina University/COURSERA DATA ANALYTICS PRactice/Case study/Datasets/Divvy_Trips_2020_Q1.xlsx")
View(D_2019_Q1)
View(D_2020_Q1)
colnames(D_2019_Q1)
colnames(D_2020_Q1)

D_2019_Q1 <- rename(D_2019_Q1 #rename columns to combine later
                    ,ride_id=trip_id
                    ,started_at=start_time
                    ,ended_at=end_time
                    ,start_station_name=from_station_name
                    ,start_station_id=from_station_id
                    ,end_station_name=to_station_name
                    ,end_station_id=to_station_id
                    ,member_casual=user_type)

str(D_2019_Q1)
str(D_2020_Q1) #2020 has it as character so will update to newest version

D_2019_Q1 <-  D_2019_Q1 %>%
  mutate(ride_id =as.character(ride_id))
View(D_2019_Q1)   




all_trips <- bind_rows(D_2019_Q1,D_2020_Q1)
View(all_trips)
#get rid of null columns

all_trips <- all_trips %>%
  select(-rideable_type,-start_lat,-start_lng,-end_lat,-end_lng)#gets rid of uneeded columns that dont match
colnames(D_2019_Q1)
colnames(D_2020_Q1)
all_trips <- all_trips %>%
  select(-gender,-birth_year)#get rids of more of uneeded columns that dont match from year to year
View(all_trips)

skim_without_charts(all_trips) #missing coumns end_station_name, and end_station_id.

all_trips %>%
  distinct(member_casual) #names need to be combined

all_trips <- all_trips %>%
  mutate(member_casual=recode(member_casual,"Subscriber"="member","Customer"="casual"))#renames customer to casual, and subscriber to member.
View(all_trips)

all_trips <- all_trips %>%
  select(-trip_duration) #gets rid of duration. Can make new one.

View(all_trips)  

all_trips <- all_trips %>%
  mutate(trip_duration_secs=(as.numeric(ended_at-started_at)))

View(all_trips) 

all_trips <- all_trips %>%
  mutate(day_week= wday(started_at,label=TRUE,abbr=FALSE))
View(all_trips)

all_trips <- all_trips %>%
  mutate(month =month(started_at,label=TRUE,abbr=FALSE))
View(all_trips)

all_trips <- all_trips %>%
  mutate(year=year(started_at))
View(all_trips)

all_trips %>%
  filter(duplicated(ride_id))

mem_trips <- all_trips %>%
  filter(member_casual=="member")
View(mem_trips)

end_count <- all_trips %>%
  count(end_station_name)
