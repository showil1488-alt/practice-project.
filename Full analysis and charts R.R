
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
  mutate(ride_id =as.character(ride_id))#convert to character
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

skim_without_charts(all_trips) #missing columns end_station_name, and end_station_id.

all_trips %>%
    distinct(member_casual) #names need to be combined

all_trips <- all_trips %>%
  mutate(member_casual=recode(member_casual,"Subscriber"="member","Customer"="casual"))#renames customer to casual, and subscriber to member.
View(all_trips)

all_trips <- all_trips %>%
  select(-trip_duration) #gets rid of duration. Can make new one.

View(all_trips)  

all_trips <- all_trips %>%
  mutate(trip_duration_secs=(as.numeric(ended_at-started_at)))# puts duration in seconds

View(all_trips) 

all_trips <- all_trips %>%
  mutate(day_week= wday(started_at,label=TRUE,abbr=FALSE))#makes weekday column
View(all_trips)

all_trips <- all_trips %>%
  mutate(month =month(started_at,label=TRUE,abbr=FALSE))#makes month column
View(all_trips)

all_trips <- all_trips %>%
  mutate(year=year(started_at))
View(all_trips)

all_trips %>%
  filter(duplicated(ride_id))#make sure no duplicate entries. none found


#START OF ANALYSIS
skim_without_charts(all_trips) # trip duration <0, not pssible

all_trips <- all_trips %>% 
  filter(trip_duration_secs>0)

all_trips %>%
  summarise(mean(trip_duration_secs))#average trip duration

all_trips %>%
  filter(member_casual =="casual") %>%
  summarise(mean(trip_duration_secs)) #average trip duration for casual is 5,090 seconds or 84 minutes

all_trips %>%
  filter(member_casual =="member") %>%
  summarise(mean(trip_duration_secs))#members trip duration, 795 seconds. # should advertise that yearly membership you dont have to worry about gettings moneys worth every trip since you already paid for it!


all_trips %>%
  count(member_casual) # 71,643 casual members

trips_casual <- all_trips %>%
  filter(member_casual=="casual") # makes dataset with just casual

skim_without_charts(trips_casual)
View(trips_casual)
 

trips_casual %>%
  count(ride_id) # ride id is individual trip, not id of a certain rider.

trips_casual %>%
  count(day_week) # trips most popular on sat and sun.

trips_casual %>%
  count(month) # >300% jump in casual memebers in march.
 trips_casual %>%
  count(year)# lots more casual members in 2020 Q1. 4

trips_member <- all_trips %>%
  filter(member_casual =="member")

skim_without_charts(trips_member) #720k entries

trips_member %>%
  count(day_week)

trips_member %>%
  count(month) #Membership slightly higher in march ~ 11% more than in jan
trips_member %>%
  count(year)  #30k 
   


c_month_count <- trips_casual %>%
  count(month)
c_month_count


#Start of Charting/exploring data.



ggplot(data=c_month_count,aes(x = month, y = n))+
  geom_bar(stat="identity",fill="skyblue")+
  labs(title="Causal riders per month Q1",
       y="Count",
       x="Month")+
  theme_bw()+
  annotate("text",x=1,y=13100,label="12,387")+
  annotate("text",x=2,y=16200,label="15,508")+
  annotate("text",x=3,y=44500,label="43,748")
 




# 2019 vs 2019 casual riders per month same?

cas_2019 <- trips_casual %>%
  filter(year==2019) %>%
  count(month)
cas_2019

ggplot(data=cas_2019,aes(x=month,y=n))+
  geom_bar(stat="identity",fill="skyblue")+
  labs(title="Casual Rides Per Month  Q1 2019",
       x="Month",
       y="Count")+
  annotate("text",x=1,y=4900,label="4,602")+
  annotate("text",x=2,y=3000,label="2,638")+
  annotate("text",x=3,y=16300,label="15,923")+
  theme_bw()
  
       

  
cas_2020 <- trips_casual %>%
  filter(year==2020) %>%
  count(month)
cas_2020 

ggplot(data=cas_2020,aes(x=month,y=n))+
  geom_bar(stat="identity",fill="skyblue")+
  labs(title="Casual Rides per month  Q1 2020",
       x="Month",
       y="Count")+
  annotate("text",x=1,y=8300,label="7,785")+
  annotate("text",x=2,y=13400,label="12,870")+
  annotate("text",x=3,y=28400,label="27,825")+
  theme_bw()


cas_2019_j_w <- trips_casual %>%
  filter(year==2019,month=="January")
View(cas_2019_j_w)



#Find most common stations used by casual riders

c_count_stations <- trips_casual %>%
  count(start_station_name) %>%
  arrange(desc(n))
c_count_stations #most bike rides at station for casual.



c_count_stations_2019 <- trips_casual %>% 
  filter(year==2019) %>%
  count(start_station_name) %>%
  arrange(desc(n))

c_count_stations_2019

c_count_stations_2020 <- trips_casual %>% 
  filter(year==2020) %>%
  count(start_station_name) %>%
  arrange(desc(n))
c_count_stations_2020  

c_count_stations_2020 %>%
  filter(n > 450) %>% # stations above 500
  ggplot(aes(x = start_station_name, y = n)) + # selects x and y axis
  geom_bar(stat = "identity", fill = "skyblue") + # makes it so bar chart wont count twice
  labs(x = "Start Station", y = "Number of Trips", title = "Top 10 Start Stations Casual Riders (2020)")+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))



  
         

      





c_count_stations_2019 %>%
  filter(n > 250) %>% # stations above 500
  ggplot(aes(x = start_station_name, y = n)) + # selects x and y axis
  geom_bar(stat = "identity", fill = "skyblue") + # makes it so bar chart wont count twice
  labs(x = "Start Station", y = "Number of Trips", title = "Top 10 Start stations Causal Riders (2019)")+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
  
       


c_count_Estations_2019 <- trips_casual %>% 
  filter(year==2019) %>%
  count(end_station_name) %>%
  arrange(desc(n))

c_count_Estations_2019 %>%
  filter(n > 240) %>% # stations above 500
  ggplot(aes(x=end_station_name, y = n)) + # selects x and y axis
  geom_bar(stat = "identity", fill = "skyblue") + # makes it so bar chart wont count twice
  labs(x = "End Station", y = "Number of Trips", title = "Top 10 End stations Causal Riders (2019)")+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
        
  

c_count_Estations_2020 <- trips_casual %>% 
  filter(year==2020) %>%
  count(end_station_name) %>%
  arrange(desc(n))


c_count_Estations_2020 %>%
  filter(n > 480) %>% # stations above 500
  ggplot(aes(x=end_station_name, y = n)) + # selects x and y axis
  geom_bar(stat = "identity", fill = "skyblue") + # makes it so bar chart wont count twice
  labs(x = "End Station", y = "Number of Trips", title = "Top 10 End stations Causal Riders (2020)")+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))



c_march_station_2020 <- trips_casual %>%
  filter(month=="March") %>%
  filter(year==2020) %>%
  count(start_station_name) %>%
  arrange(desc(n))

c_march_station_2020








c_jan_station_2020 <- trips_casual %>%
  filter(month=="January") %>%
  filter(year==2020) %>%
  count(start_station_name) %>%
  arrange(desc(n))
c_jan_station_2020

c_feb_station_2020 <- trips_casual %>%
  filter(month=="February") %>%
  filter(year==2020) %>%
  count(start_station_name) %>%
  arrange(desc(n))
c_feb_station_2020



c_jan_station_2020 %>%
  filter(n > 73) %>%
  ggplot(aes(x=start_station_name,y=n))+
  geom_bar(stat="identity",fill="skyblue")+
  theme(axis.text.x= element_text(angle=45,hjust=.9))+
  labs(title="Popular Start Stations January 2020",
       y="Count",
       caption="Casual riders")
  

c_feb_station_2020 %>%
  filter(n >135) %>%
  ggplot(aes(x=start_station_name,y=n))+
  geom_bar(stat="identity",fill="skyblue")+
  theme(axis.text.x= element_text(angle=45,hjust=.9))+
  labs(title="Popular Start Stations February 2020",
       y="Count",
       caption="casual riders")


c_march_station_2020
c_march_station_2020 %>%
  filter(n >248) %>%
  ggplot(aes(x=start_station_name,y=n))+
  geom_bar(stat="identity",fill="skyblue")+
  theme(axis.text.x= element_text(angle=45,hjust=.9))+
  labs(title="Popular Start Stations March 2020",
       y="Count",
       caption="casual riders")

c_march_Estation_2020

c_feb_Estation_2020

c_jan_Estation_2020


c_jan_Estation_2020 <- trips_casual %>%
  filter(month=="January") %>%
  filter(year==2020) %>%
  count(end_station_name) %>%
  arrange(desc(n))

c_feb_Estation_2020 <- trips_casual %>%
  filter(month=="February") %>%
  filter(year==2020) %>%
  count(end_station_name) %>%
  arrange(desc(n))

c_march_Estation_2020 <- trips_casual %>%
  filter(month=="March") %>%
  filter(year==2020) %>%
  count(end_station_name) %>%
  arrange(desc(n))

c_jan_Estation_2020 %>%
  filter(n > 63) %>%
  ggplot(aes(x=end_station_name,y=n))+
  geom_bar(stat="identity",fill="skyblue")+
  theme(axis.text.x= element_text(angle=45,hjust=.9))+
  labs(title="Popular End Stations January 2020",
       y="Count",
       caption="Casual riders")

c_feb_Estation_2020 %>%
  filter(n > 147) %>%
  ggplot(aes(x=end_station_name,y=n))+
  geom_bar(stat="identity",fill="skyblue")+
  theme(axis.text.x= element_text(angle=45,hjust=.9))+
  labs(title="Popular End Stations February 2020",
       y="Count",
       caption="Casual riders")

c_march_Estation_2020 %>%
  filter(n > 235) %>%
  ggplot(aes(x=end_station_name,y=n))+
  geom_bar(stat="identity",fill="skyblue")+
  theme(axis.text.x= element_text(angle=45,hjust=.9))+
  labs(title="Popular End Stations March 2020",
       y="Count",
       caption="Casual riders") # lots of HQ QR station trips, is this same for 2019?

c_march_Estation_2019 <- trips_casual %>%
  filter(year==2019) %>%
  filter(month=="March")%>%
  count(end_station_name)%>%
  arrange(desc(n))
c_march_Estation_2019


c_march_Estation_2019 %>%
  filter(n>182)%>%
  ggplot(aes(x=end_station_name,y=n))+
  geom_bar(stat="identity",fill="skyblue")+
  theme(axis.text.x=element_text(angle=45,hjust=.9))+
  labs(title="Popular End Stations March 2019",
       caption="Casual Rides",
       x="End Station",
       y="Count")

 
  a <- trips_casual %>%
    filter(trip_duration_secs >=7351) %>%  # missing closing parenthesis added here
    arrange(desc(trip_duration_secs)) %>%
    group_by(start_station_name) %>%
    summarise(n = n()) %>%
    arrange(desc(n))
   


skim_without_charts(trips_casual) # why is trip duration< 0? not possible.
View(a)

test <- trips_casual %>%
  filter(trip_duration_secs<0)

View(test)
trips_casual %>%
  summarise(avg_duration= median(trip_duration_secs,na.rm=TRUE))

trips_casual <- trips_casual %>%
  filter(trip_duration_secs >-.00000001)
View(trips_casual)

id_type_cas <- trips_casual %>%
  group_by(bike_id) %>%
  tally() %>% 
  arrange(desc(n)) # lots of "NA" for bike_id if its known if NA means a default, then should advertise the default bike to get new customers.
View(id_type_cas)
View(all_trips)
  
id_type_mem <- all_trips %>%
  group_by(bike_id) %>%
  filter(member_casual== "member") %>%
  tally() %>%
  arrange(desc(n))

View(id_type_mem) #same thing for members, lots of "NA" for bike_id.

trips_casual %>%
  filter(n > 73) %>%
  ggplot(aes(x=start_station_name,y=n))+
  geom_bar(stat="identity",fill="skyblue")+
  theme(axis.text.x= element_text(angle=45,hjust=.9))+
  labs(title="Popular stations January 2020",
       y="Count",
       caption="Casual riders")

pop_cas_end <- trips_casual %>%
  group_by(end_station_name) %>%
  count(end_station_name) %>%
  arrange(desc(n))# most popular stations 2019 and 2020 for casual riders

pop_cas_end %>%
  filter(n>744) %>%
  ggplot(aes(x=end_station_name,y=n))+
  geom_bar(stat="identity",fill="skyblue")+
  theme(axis.text.x=element_text(angle=45,hjust=.9))+
  labs(title="Popular End stations 2019 and 2020 Jan-Mar",
       y="count",
       x="End Station name",
       caption="Casual riders")

pop_cas_start <- trips_casual %>%
  group_by(start_station_name) %>%
  count(start_station_name) %>%
  arrange(desc(n))# most popularstart  stations 2019 and 2020 for casual riders


pop_cas_start %>%
  filter(n>794) %>%
  ggplot(aes(x=start_station_name,y=n))+
  geom_bar(stat="identity",fill="skyblue")+
  theme(axis.text.x=element_text(angle=45,hjust=.9))+
  labs(title="Popular Start Stations 2019 and 2020 Jan-Mar",
       y="Count",
       x="Start Station Name",
       caption="Casual riders")

  
#idea: find % of people who goto certain stations, target certain stations that make up collective: ex: 80% go to certain stations target these
#can also see if theres correlation in stations popular in month 2 to to month 3, use the month 2 data to predict month 3.




trips_casual <- trips_casual %>%
  mutate("trip_duration_mins"=trip_duration_secs/60)
View(trips_casual)  
skim_without_charts(trips_casual) # for some reason mins in one trip is 177,200....

test_c <- trips_casual %>%
  filter(trip_duration_mins>2880) #trips more than 2 days aren't likely and will be treated as outliers from now on.
View(test_c)

trips_casual <- trips_casual %>%
  filter(trip_duration_mins<=2880)
view(trips_casual)

#finding avg time vs normal user time.

trips_casual %>%
  summarise(mean(trip_duration_mins))

trips_member %>%
  summarise(mean(trip_duration_mins))



trips_casual %>%
  filter(trip_duration_mins <= 225) %>%
  ggplot(aes(x = trip_duration_mins)) +
  geom_histogram(aes(fill = after_stat(count)), binwidth = 2, alpha = 0.8) +
  labs(title = "Distribution of Trip Duration Casual Riders", x = "Trip duration (minutes)", y = "Count") +
  scale_fill_gradient2(low = "lightblue", mid = "blue", high = "darkblue", midpoint = 50) +
  scale_x_continuous(breaks = c(0, 20, 40, 60, 80, 100, 120, 140, 160, 180, 200))  

View(trips_member)

trips_member <- trips_member %>%
  mutate(trips_duration_mins=(trip_duration_secs/60))
skim_without_charts(trips_member)

trips_member <- trips_member %>%
  filter(trips_duration_mins<=2800)



trips_member %>%
  filter(trips_duration_mins <= 225) %>%
  ggplot(aes(x = trips_duration_mins)) +
  geom_histogram(aes(fill = after_stat(count)), binwidth = 2, alpha = 0.8) +
  labs(title = "Distribution of Trip Duration Member Riders", x = "Trip duration (minutes)", y = "Count") +
  scale_fill_gradient2(low = "lightblue", mid = "blue", high = "darkblue", midpoint = 50) +
  scale_x_continuous(breaks = c(0, 20, 40, 60, 80, 100, 120, 140, 160, 180, 200)) 

trips_member %>%
  group_by(day_week) %>%
  count(day_week)

trips_member %>%
  ggplot(aes(x=day_week))+
  geom_bar(fill="skyblue")+
  scale_y_continuous(breaks=c(0,20000,40000,60000,80000,100000,120000))+
  labs(title="Member Trips On Each Week Day",caption="2019-2020",x="Day Of Week",y="Count")+theme_bw()
  
  



           
trips_casual %>%
  group_by(day_week) %>%
  count(day_week)

trips_casual %>%
  ggplot(aes(x=day_week))+
  geom_bar(fill="skyblue")+
  scale_y_continuous(breaks=c(0,3000,6000,9000,12000,15000,18000))+
  labs(title="Casual Trips On Each Week Day",caption="2019-2020",x="Day Of Week",y="Count")+theme_bw() #shows most common week day riders go on rides






  







  

