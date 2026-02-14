# In class demo ----
# install.packages(c("dplyr","lubridate"))
library(dplyr)
library(lubridate)

streamH <- read.csv("/cloud/project/activtiy02/stream_gauge.csv")
siteInfo <- read.csv("/cloud/project/activtiy02/site_info.csv")

streamH$dateF <- ymd_hm(streamH$datetime)
streamH$year <- year(streamH$dateF)


peaceH <- streamH %>% 
  filter(siteID == 2295637)

plot(peaceH$dateF, peaceH$gheight.ft, type="b", pch=19, xlab="Date", ylab="Height (ft)")

floods <- full_join(streamH, siteInfo, by="siteID")


height.ave <- floods %>% 
  group_by(names) %>%
  summarise(mean.height = mean(gheight.ft))

floods$doy <-yday(floods$dateF)

height.day <- floods%>%
  group_by(names, doy) %>%
  summarise(mean.height = mean(gheight.ft))


max.cat <- floods %>%
  group_by(names) %>%
  filter(gheight.ft >= major.ft) %>%
  summarise(n.major = n())

# In class Prompts ----
# Prompt 1
# floods <- full_join(streamH, siteInfo, by="siteID")


# Prompt 2
#streamH$dateF <- ymd_hm(streamH$datetime)


# Prompt 3
flood_cat <- floods %>%
  filter(gheight.ft >= flood.ft) %>%
  group_by(names) %>%
  summarise (min_date = min(dateF))

# Withlacoochee river 2017/9/11 doy 254
# Fisheating creek 2017/9/11 doy 254
# Peace river 2017/9/08 doy 251
# Santa Fe River does not reach 

# Homework Prompts ----
# Question 1
# Plot for Peace River
peaceH <- streamH %>% 
  filter(siteID == 2295637)

plot(peaceH$dateF, peaceH$gheight.ft, type="b", pch=19, xlab="Date", ylab="Height (ft)")

# Plot for Fish River
fishH <- streamH %>%
  filter(siteID == 2256500)

plot(fishH$dateF, fishH$gheight.ft, type="b", pch=19, xlab="Date", ylab="Height (ft)")

# Plot for Santa Fe River
santaH <- streamH %>%
  filter(siteID == 2322500)

plot(santaH$dateF, santaH$gheight.ft, type="b", pch=19, xlab="Date", ylab="Height (ft)")

# Plot for Withlacoocee River
withlaH <- streamH %>%
  filter(siteID == 2312000)

plot(withlaH$dateF, withlaH$gheight.ft, type="b", pch=19, xlab="Date", ylab="Height (ft)")

# Question 2
# Flood
flood_cat1 = floods %>%
  filter(gheight.ft >= flood.ft) %>%
  group_by(names) %>%
  summarise(min_date = min(dateF))
# Moderate
flood_cat2 = floods %>%
  filter(gheight.ft >= moderate.ft) %>%
  group_by(names) %>%
  summarise(min_date = min(dateF))
# Major
flood_cat3 = floods %>%
  filter(gheight.ft >= major.ft) %>%
  group_by(names) %>%
  summarise(min_date = min(dateF))

# Question 3
highestsstage = floods %>%
  group_by(names) %>%
  summarize(max_diff = max(gheight.ft - major.ft))

# Question 4
# Answer on word doc

# Question 5