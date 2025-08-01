# Load necessary libraries
library(ggplot2)
library(tidyverse)
library(ggtext)
library(here)
library(patchwork)

# rye plot ----------------------------------------------------------------

# Read data from CSV file
final_df <- read_csv(here("weather", "Rye_DailyDaymetData.csv"))

# Convert date column to Date type
final_df$date <- as.Date(final_df$date)

#separate the year from the site name
final_df <- final_df %>% mutate(site_name_2 = substr(site_name, 1, nchar(site_name) - 5))
final_df$site_name_2 

#rename sites for join
final_df <-final_df %>% 
            mutate (
              site_name_2= case_match(site_name_2, 
                       "Georgetown DE"~'DE',
                       "Queenstown MD"~ 'WYE', 
                       "Beltsville MD"~'BARC',
                       "Amherst MA"~'MA', 
                       "State College PA"~'PA', 
                       "Ithaca NY"~'NY')) %>%
  group_by(site_name) %>%
  mutate(running_sum_GDD=cumsum(GDD),
          running_sum_prcp=cumsum(prcp))

#make a factor for rye year (spring rye was terminated) and yday correction
final_df <- final_df %>%
  group_by(site_name) %>%
  mutate(year_spring = max(year),
         yday_wrapped = ifelse(yday > 200, yday, yday + 365))

#read in management dates
rye_mgmt<- read_csv(here("rye_mgmt_info.csv"))

#join management dates to weather data
final_df<-left_join(final_df, rye_mgmt)

#rename sites for plotting
final_df <-final_df %>% 
  mutate (
    site_name_3= case_match(site_name_2, 
                            "WYE"~ 'MD-WYE', 
                            "BARC"~'MD-BARC',
                            "DE"~'DE',
                            "MA"~'MA', 
                            "PA"~'PA', 
                            "NY"~'NY')
  )
  

#read in management operations as dates
# Convert date column to Date type
final_df$plant_date <- as.Date(final_df$plant_date)
final_df$early_term <- as.Date(final_df$early_term)
final_df$int_term <- as.Date(final_df$int_term)
final_df$late_term <- as.Date(final_df$late_term)


#summarize the CGDD at each of those dates for the plot
plant_summary<-  final_df %>% 
  group_by(site_name_3, year) %>%
  filter(date==plant_date)

early_term_summary<-  final_df %>% 
  group_by(site_name_3, year) %>%
  filter(date==early_term)

int_term_summary<-  final_df %>% 
  group_by(site_name_3, year) %>%
  filter(date==int_term)

late_term_summary<-  final_df %>% 
  group_by(site_name_3, year) %>%
  filter(date==late_term)

plant_summary


# Plot

weather_plot <- 
ggplot(final_df, aes()) +
  geom_line(aes(x = yday_wrapped + as.Date("2017-12-31"), y = running_sum_GDD, color = as.factor(year_spring), linetype = "CGDD"), size = 1) +
  geom_line(aes(x = yday_wrapped + as.Date("2017-12-31"), y = running_sum_prcp, color = as.factor(year_spring), linetype = "precipitation"), size = 1) +
  ylab(expression(paste("cumulative GDD (", degree, "C) or precipitation (mm)"))) +
  theme_bw() +
  xlab('') +
  scale_color_discrete(name = "year") +
  scale_linetype_manual(values = c("CGDD" = "solid", "precipitation" = "dotted")) +
  labs(linetype = "variable") +  # Legend title
  scale_x_date(date_labels = "%b")+
  #scale_color_manual(values = c("dodgerblue", "sienna1", "sienna4"))+
  theme_bw(base_size = 16) + # Increased base font size
  theme(legend.position="bottom")+
  facet_wrap(~site_name_3)

weather_plot

fig1<-weather_plot+ 
  geom_point(data = plant_summary, aes(x=yday(plant_summary$plant_date)+as.Date("2017-12-31"), y=plant_summary$running_sum_GDD, 
             color = as.factor(year_spring)), size=2, shape=4, stroke=1.5)+ 
   geom_point(data =early_term_summary,aes(x=yday(early_term_summary$early_term) + 365 +as.Date("2017-12-31"),y = early_term_summary$running_sum_GDD, 
              color = as.factor(year_spring)), size=2, shape=4,stroke=1.5)+ 
   geom_point(data =int_term_summary,aes(x=yday(int_term_summary$int_term) + 365 +as.Date("2017-12-31"),y = int_term_summary$running_sum_GDD, 
              color = as.factor(year_spring)), size=2, shape=4,stroke=1.5)+ 
   geom_point(data =late_term_summary,aes(x=yday(late_term_summary$late_term) + 365 +as.Date("2017-12-31"),y = late_term_summary$running_sum_GDD, 
              color = as.factor(year_spring)), size=2, shape=4,stroke=1.5)
  

  

fig1

ggsave(here('figs',"rye_weather_fig.png"), plot = fig1, 
       width = 10, height = 6, dpi=300)

# corn plot ---------------------------------------------------------------



# Read data from CSV file
final_df_corn <- read_csv(here('weather',"Corn_DailyDaymetData.csv"))

# Convert date column to Date type
final_df_corn$date <- as.Date(final_df_corn$date)

#separate the year from the site name
final_df_corn <- final_df_corn %>% mutate(site_name_2 = substr(site_name, 1, nchar(site_name) - 5))
final_df_corn$site_name_2 

#rename sites for join
final_df_corn <-final_df_corn %>% 
  mutate (
    site_name_2= case_match(site_name_2, 
                            "Georgetown DE"~'DE',
                            "Queenstown MD"~ 'WYE', 
                            "Beltsville MD"~'BARC',
                            "Amherst MA"~'MA', 
                            "State College PA"~'PA', 
                            "Ithaca NY"~'NY')
  )%>%
  group_by(site_name) %>%
  mutate(running_sum_GDD=cumsum(GDD),
         running_sum_prcp=cumsum(prcp))

#make a factor for rye year (spring rye was terminated) and yday correction
final_df_corn <- final_df_corn %>%
  group_by(site_name) %>%
  mutate(year_spring = max(year),
         yday_wrapped = ifelse(yday > 200, yday, yday + 365))

#read in management dates
corn_mgmt<- read_csv(here("corn_mgmt_info.csv"))

#join management dates to weather data
final_df_corn<-left_join(final_df_corn, corn_mgmt)

#rename sites for plotting
final_df_corn <-final_df_corn %>% 
  mutate (
    site_name_3= case_match(site_name_2, 
                            "WYE"~ 'MD-WYE', 
                            "BARC"~'MD-BARC',
                            "DE"~'DE',
                            "MA"~'MA', 
                            "PA"~'PA', 
                            "NY"~'NY')
  )


#read in management operations as dates
# Convert date column to Date type
final_df_corn$plant_date <- as.Date(final_df_corn$plant_date)
final_df_corn$sidedress_date <- as.Date(final_df_corn$sidedress_date)
final_df_corn$harvest_date <- as.Date(final_df_corn$harvest_date)


#summarize the CGDD at each of those dates for the plot
plant_summary<-  final_df_corn %>% 
  group_by(site_name_3, year) %>%
  filter(date==plant_date)

sidedress_summary<-  final_df_corn %>% 
  group_by(site_name_3, year) %>%
  filter(date==sidedress_date)

harvest_summary<-  final_df_corn %>% 
  group_by(site_name_3, year) %>%
  filter(date==harvest_date)


# Plot

weather_plot <- 
  ggplot(final_df_corn, aes()) +
  geom_line(aes(x = yday + as.Date("2017-12-31"), y = running_sum_GDD, color = as.factor(year_spring), linetype = "CGDD"), size = 1) +
  geom_line(aes(x = yday + as.Date("2017-12-31"), y = running_sum_prcp, color = as.factor(year_spring), linetype = "precipitation"), size = 1) +
  ylab(expression(paste("cumulative GDD (", degree, "C) or precipitation (mm)"))) +
  #theme()+
  xlab('') +
  scale_color_discrete(name = "year") +
  scale_linetype_manual(values = c("CGDD" = "solid", "precipitation" = "dotted")) +
  labs(linetype = "variable") +  # Legend title
  theme_bw(base_size = 16) + # Increased base font size
  theme(legend.position="bottom")+
  facet_wrap(~site_name_3)

weather_plot

fig2<-weather_plot+ 
  geom_point(data = plant_summary, aes(x=yday(plant_summary$plant_date)+as.Date("2017-12-31"), y=plant_summary$running_sum_GDD, 
                                       color = as.factor(year_spring)), size=2, shape=4, stroke=1.5)+ 
  geom_point(data =sidedress_summary,aes(x=yday(sidedress_summary$sidedress_date) +as.Date("2017-12-31"),y = sidedress_summary$running_sum_GDD, 
                                         color = as.factor(year_spring)), size=2, shape=4,stroke=1.5)+ 
  geom_point(data =harvest_summary,aes(x=yday(harvest_summary$harvest_date) +as.Date("2017-12-31"),y = harvest_summary$running_sum_GDD, 
                                       color = as.factor(year_spring)), size=2, shape=4,stroke=1.5)

fig2

ggsave(here('figs',"corn_weather_fig.png"), plot = fig2, 
       width = 10, height = 6, dpi=300)

