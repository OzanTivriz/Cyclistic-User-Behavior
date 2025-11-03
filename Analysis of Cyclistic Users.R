library(tidyverse)
library(conflicted)
library(scales)
library(rmarkdown)
# its to manage colfictions

conflict_prefer("filter","dplyr")
conflict_prefer("lag","dplyr")

# lets collect the data

q1_2019 <- read.csv("Cyclistic/Divvy_Trips_2019_Q1.csv")
q1_2020 <- read.csv("Cyclistic/Divvy_Trips_2020_Q1.csv")

colnames(q1_2019)
colnames(q1_2020)

# we see that column names does not match

# we make sure it matches with 2020 data
q1_2019 <- rename(q1_2019
                   ,ride_id = trip_id
                   ,rideable_type = bikeid
                   ,started_at = start_time
                   ,ended_at = end_time
                   ,start_station_name = from_station_name
                   ,start_station_id = from_station_id
                   ,end_station_name = to_station_name
                   ,end_station_id = to_station_id
                   ,member_casual = usertype)

str(q1_2019)
str(q1_2020)

# to merge two df, we need to match ride_id and rideable_type to same data type

q1_2019 <- mutate(q1_2019, ride_id = as.character(ride_id)
                  ,rideable_type = as.character(rideable_type))

all_trips <- bind_rows(q1_2019, q1_2020)

# we drop the unnecessary columns

all_trips <- all_trips %>%
  select(-c(start_lat, start_lng, end_lat, end_lng, birthyear, gender, "tripduration"))

# now we have merge the data, lets clean it up

colnames(all_trips)
# we can include seperated month and year into the data to future analyze
# also we dropped the tripduration column because q1_2020 did not have one
# we will also calcute and include it into the data
nrow(all_trips)
dim(all_trips)
head(all_trips)
str(all_trips)
# we see that started_at and ended_at has data type "chr"

summary(all_trips)
n_distinct(all_trips$member_casual)
# also we see there is 4 types of membership instead of 2

table(all_trips$member_casual)
# we confirm that member_casual is seperated by this

all_trips <- all_trips %>%
  mutate(member_casual = recode(member_casual
                                ,"Subscriber" = "member"
                                ,"Customer" = "casual")) %>% 
  mutate(member_casual = recode(member_casual,
                                "member" = "Member",
                                "casual" = "Casual"))

table(all_trips$member_casual)
# checking if it is fixed

# converting the date columns from chr to date type
all_trips$started_at <- ymd_hms(all_trips$started_at, tz = "UTC")
all_trips$ended_at <- ymd_hms(all_trips$ended_at, tz = "UTC")


all_trips$month <- format(as.Date(all_trips$started_at), "%m")
all_trips$day <- format(as.Date(all_trips$started_at), "%d")
all_trips$year <- format(as.Date(all_trips$started_at), "%Y")
all_trips$time <- as.POSIXct(format(all_trips$started_at, "%H:%M"), format="%H:%M")
all_trips$day_of_week <- format(as.Date(all_trips$started_at), "%A")

# for the order of the day_of_week, we also create a vector

days <- c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday")
all_trips$day_of_week <- factor(all_trips$day_of_week, levels = days)

all_trips$trip_duration_min <- round(as.numeric(difftime(
  all_trips$ended_at,
  all_trips$started_at,
  units = "mins")), 2)
# checking the trip time
max(all_trips$trip_duration_min)
median(all_trips$trip_duration_min)
min(all_trips$trip_duration_min)
# a trip duration can not be negative so we remove all the rows that ---
# has negative trip duration for new data frame

all_trips_v2 <- all_trips[!(all_trips$start_station_name == "HQ QR" | all_trips$trip_duration_min<0),]

### starting analyzing
summary(all_trips_v2$trip_duration_min)

mean_trip_group <- all_trips_v2 %>%
  group_by(member_casual) %>%
  summarise(
    mean_duration = mean(trip_duration_min),
    median_duration = median(trip_duration_min)
  )


ggplot(mean_trip_group, aes(x = member_casual, y = mean_duration, fill = member_casual)) +
  geom_bar(stat = "identity", alpha = 0.6) +           # bar = mean
  geom_point(aes(y = median_duration), size = 4, color = "red") +  # median nokta
  geom_text(aes(y = median_duration, label = round(median_duration,1)), 
            vjust = -0.5, color = "red") +           # median yazısı
  labs(title = "Average and Median Trip Duration by Group",
       x = "User Type",
       y = "Duration (min)",
       fill = "User Type") +
  theme_minimal()


ggplot(all_trips_v2, aes(x=day_of_week, fill=day_of_week)) +
  geom_bar() +
  labs(x="Day of Week", y="Number of Trips", fill="Day") +
  scale_y_continuous(labels = comma) +
  theme_minimal()+
  labs(title = "Total Usage by Day of Week")
# Presenting usage-week day

ggplot(all_trips_v2, aes(x=day_of_week, fill=day_of_week)) +
  geom_bar() +
  labs(x="Day of Week", y="Number of Trips", fill="Day") +
  facet_wrap(~member_casual) +
  theme_minimal() +
  labs(title = "Total Usage by Day of Week", subtitle = "Seperated by User Type")
# Also seperated between user types

trips_count <- all_trips_v2 %>%
  group_by(day_of_week, member_casual, time) %>%
  summarise(n = n(), .groups="drop") %>%
  arrange(day_of_week, member_casual, time)
# creating a new df for time analysis


ggplot(trips_count, aes(x=time, y=n)) +
  geom_line() +
  scale_x_datetime(date_labels = "%H:%M",
                   date_breaks = "2 hours") +
  theme_minimal() +
  labs(x="Time", y="Trip Count")


ggplot(trips_count, aes(x = time, y = n)) +
  geom_smooth(se = FALSE, color = "steelblue", span = 0.3) +  # smooth curve
  geom_point(alpha = 0.2, size = 0.5) +  # opsiyonel: noktaları göster
  scale_x_datetime(date_labels = "%H:%M", date_breaks = "1 hour") +
  theme_minimal() +
  labs(x = "Time of Day",
       y = "Number of Trips",
       title = "Bike Rentals by Time of the Day")


ggplot(trips_count, aes(x=time, y=n)) +
  geom_line(color="steelblue", alpha=0.5) +  # orijinal çizgi hafif görünür
  geom_smooth(method="loess", span=0.2, se=FALSE, color="blue") +  # yumuşak eğri
  scale_x_datetime(date_labels="%H:%M") +
  theme_minimal() +
  labs(x="Time",
       y="Trip Count",
       title = "Bike Rentals by Tİme of the Day")

ggplot(trips_count, aes(x=time, y=n, color=day_of_week)) +
  geom_line() +
  geom_smooth(method="loess", span=0.2, se=FALSE) +
  scale_x_datetime(date_labels="%H:%M") +
  theme_minimal() +
  labs(x="Time", y="Trip Count", color="Day")
# seperated by weekdays

ggplot(trips_count, aes(x=time, y=n, color=day_of_week)) +
  geom_line() +
  geom_smooth(method="loess", span=0.2, se=FALSE) +
  scale_x_datetime(date_labels="%H:%M") +
  theme_minimal() +
  labs(x="Time", y="Trip Count", color="Day")+
  facet_wrap(~day_of_week)

ggplot(trips_count, aes(x=time, y=n, color=member_casual)) +
  geom_line() +
  geom_smooth(method="loess", span=0.2, se=FALSE) +
  scale_x_datetime(date_labels="%H:%M") +
  facet_wrap(~day_of_week) +
  theme_minimal() +
  labs(x="Time",
       y="Trip Count",
       color="User Type",
       title = "Bike Rentals by Time of the Day",
       subtitle = "Seperated by Day of Week and User Type")
# comparison between user types seperated by weekdays
