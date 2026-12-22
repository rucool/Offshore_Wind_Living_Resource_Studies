# ----------------- #
# load packages
# ----------------- #
require(ggplot2)
require(lubridate)
require(readr)
require(cmocean)
require(ggpubr)
require(dplyr)
# ----------------- #

# ----------------- #
# load data
# ----------------- #
# mission 1: ru34-20261029T1349
# mission 2: ru33-20261120T1543 
# mission 3: 
# mission 4: 
# mission 5: 

# mission 1: ru34-20261029T1349
m1 = read_csv("~/Downloads/ru34-20261029T1349-profile-sci-delayed_168a_61d8_d8bf.csv")   
m1 = m1[-1,]
m1$date_time <- as.POSIXct(gsub("T", "", m1$time), tz="UTC") # define as UTC
m1 = unique(m1) # remove dups

# # mission 2: ru33-20261120T1543
# m2 = read_csv("~/Downloads/.csv")   
# m2 = m2[-1,]
# m2$date_time <- as.POSIXct(gsub("T", "", m2$time), tz="UTC") # define as UTC
# m2 = unique(m2) # remove dups

# # mission 3: 
# m3 = read_csv("~/Downloads/.csv")   
# m3 = m3[-1,]
# m3$date_time <- as.POSIXct(gsub("T", "", m3$time), tz="UTC") # define as UTC
# m3 = unique(m3) # remove dups
# 
# # mission 4: 
# m4 = read_csv("~/Downloads/.csv") 
# m4$date_time <- as.POSIXct(gsub("T", "", m4$time), tz="UTC") # define as UTC
# m4 = unique(m4) # remove dups

#library(gtools)
#do.call(smartbind,l)
whole_mission = bind_rows(
  (m1 %>% dplyr::select(date_time, latitude, longitude, 
                        depth, temperature, salinity,
                        chlorophyll_a, oxygen_concentration_shifted_mgL)),
  (m2 %>% dplyr::select(date_time, latitude, longitude, 
                        depth, temperature, salinity,
                        chlorophyll_a, oxygen_concentration_shifted_mgL)),
  (m3 %>% dplyr::select(date_time, latitude, longitude, 
                        depth, temperature, salinity,
                        chlorophyll_a, oxygen_concentration_shifted_mgL)),
  (m4 %>% dplyr::select(date_time, latitude, longitude, 
                        depth, temperature, salinity,
                        chlorophyll_a, oxygen_concentration_shifted_mgL))
  ) %>% 
  mutate(temperature = as.numeric(temperature),
         salinity = as.numeric(salinity),
         depth = as.numeric(depth),
         chlorophyll_a = as.numeric(chlorophyll_a), 
         oxygen_concentration_shifted_mgL = as.numeric(oxygen_concentration_shifted_mgL))

min(whole_mission$temperature, na.rm=T)
max(whole_mission$temperature, na.rm=T)
mean(whole_mission$temperature, na.rm=T)
sd(whole_mission$temperature, na.rm=T)

min(whole_mission$salinity, na.rm=T)
max(whole_mission$salinity, na.rm=T)
mean(whole_mission$salinity, na.rm=T)
sd(whole_mission$salinity, na.rm=T)

min(as.numeric(whole_mission$chlorophyll_a), na.rm=T)
max(as.numeric(whole_mission$chlorophyll_a), na.rm=T)
mean(as.numeric(whole_mission$chlorophyll_a), na.rm=T)
sd(as.numeric(whole_mission$chlorophyll_a), na.rm=T)

min(as.numeric(whole_mission$oxygen_concentration_shifted_mgL), na.rm=T)
max(as.numeric(whole_mission$oxygen_concentration_shifted_mgL), na.rm=T)
mean(as.numeric(whole_mission$oxygen_concentration_shifted_mgL), na.rm=T)
sd(as.numeric(whole_mission$oxygen_concentration_shifted_mgL), na.rm=T)

# ----------------- #

# ----------------- #
# plots
# ----------------- #
# TEMP
all_temp = ggplot() + 
  geom_point(data = whole_mission %>% filter(!is.na(temperature)), 
             aes(x = date_time, y = -depth, col = temperature)) + 
  scale_colour_cmocean(name = "thermal")+
  labs(x = "Date", y = "Depth (m)", col = "Temp. (C)", title = "Temperature") + 
  guides(colour=guide_colourbar(barwidth=30, barheight=1)) +
  theme_bw() + 
  theme(text = element_text(size= 20), legend.position = "bottom") +
  guides(col = guide_colorbar(barwidth = 20, barheight = 0.5)) +
  xlim(ymd("2026-10-29"), ymd("2027-04-01"))

# SAL
all_sal = ggplot() + 
  geom_point(data = whole_mission %>% filter(!is.na(salinity)), 
             aes(x = date_time, y = -depth, col = salinity)) + 
  scale_colour_cmocean(name = "haline")+
  labs(x = "Date", y = "Depth (m)", col = "Salinity (ppt)", title = "Salinity") + 
  guides(colour=guide_colourbar(barwidth=30, barheight=1)) +
  theme_bw() + theme(text = element_text(size= 20), legend.position = "bottom") +
  guides(col = guide_colorbar(barwidth = 20, barheight = 0.5)) +
  xlim(ymd("2026-10-29"), ymd("2027-04-01"))

all_oxy = ggplot() + 
  geom_point(data = whole_mission %>% 
                filter(!is.na(as.numeric(oxygen_concentration_shifted_mgL))) %>%
                mutate(depth=as.numeric(depth), 
                       oxygen_concentration_shifted_mgL=as.numeric(oxygen_concentration_shifted_mgL)), 
              aes(x = date_time, y = -depth, col = oxygen_concentration_shifted_mgL)) + 
  scale_colour_cmocean(name = "deep") + 
  guides(colour=guide_colourbar(barwidth=30, barheight=1)) +
  labs(x = "Date", y = "Depth (m)", col = "Oxygen (mg/L)", title = "Oxygen")+ 
  theme_bw() + 
  theme(text = element_text(size= 20), legend.position="bottom") +
  xlim(ymd("2026-10-29"), ymd("2027-04-01"))


all_chl = ggplot() + 
  geom_point(data = whole_mission %>% filter(!is.na(as.numeric(chlorophyll_a))) %>% 
               mutate(depth=as.numeric(depth), 
                      chlorophyll_a=as.numeric(chlorophyll_a)), 
             aes(x = date_time, y = -depth, col = chlorophyll_a)) + 
  scale_colour_cmocean(name = "algae")+
  guides(colour=guide_colourbar(barwidth=30, barheight=1)) +
  labs(x = "Date", y = "Depth (m)", col = "Chlorophyll", title = "Chlorophyll a")+ 
  theme_bw() +
  theme(text = element_text(size= 20), legend.position="bottom")  +
  xlim(ymd("2026-10-29"), ymd("2027-04-01"))

# combo plots
ggarrange(all_temp, all_sal, all_oxy, all_chl,
          labels = c("A.", "B.","C.","D."),
          ncol = 1, nrow = 4) %>%
  ggexport(width = 1000, height = 1200, 
           filename = "cod2627_oceanography.tiff")
# -------------- #
