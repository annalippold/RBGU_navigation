#***********************************************************************************************
#* CHAPTER 3 PhD Anna Lippold ******************************************************************
#***********************************************************************************************

# Data: Navigation task. 1 location per 2 secs (one bird 5 secs).

#* Navigation track measures *******************************************************************

# Aim of this script: 
# 1) measure total trip distance
# 2) measure trip duration
# 3) homing tortuosity
# 4) initial bearing
# 5) total bearing

#* Required packages ***************************************************************************

library(dplyr)
library(lubridate)
library(ggmap) # for mapping
devtools::install_github("allisonglider/seabiRds", build_vignettes = F)
library(seabiRds) # for getColDist(), getDT()
library(circular)
library(geosphere)
library(paletteer)


options(scipen = 9999) # Turn off scientific notation

#***********************************************************************************************
#* DATA IMPORT
#***********************************************************************************************

# This dataset was prepared in R project "Chapter 3_Navigation_data prep". The raw data was cut
# to when the bird was released until it returned to the colony, and locations with poor 
# precision were removed. This dataset also contains bio data from the first capture 

df_nav <- read.csv("data_in/nav_cleaned_GPS_bio.csv", header = T, sep = ",")

df_bio_capt1 <- read.csv("data_in/bio_capture1_2023_2024_clean.csv")

#***********************************************************************************************
#* 1. Path duration and trip distance
#***********************************************************************************************

df_nav$date_time_EST_posix <- as.POSIXct(
  df_nav$date_time_EST,
  format = "%Y-%m-%d %H:%M:%S",
  tz = "America/New_York"
)



data_out <- data.frame(
  bird_loggerID = unique(df_nav$bird_loggerID),
  nav_duration_min = NA_real_,
  nav_duration_h = NA_real_,
  tot_trip_dist_km = NA_real_,
  nav_tortuosity = NA_real_,
  mean_bearing_360 = NA_real_,
  sd_bearing_360 = NA_real_,
  mean_dev_88deg = NA_real_,
  sd_dev_88deg = NA_real_
)

for (i in seq_along(data_out$bird_loggerID)) {
  
  ind_bird <- df_nav[df_nav$bird_loggerID == data_out$bird_loggerID[i], ]
  
  # trip duration (seconds)
  dt_sec <- as.numeric(
    difftime(
      tail(ind_bird$date_time_EST, 1),
      ind_bird$date_time_release[1],
      units = "secs"
    )
  )
  
  data_out$nav_duration_min[i] <- dt_sec / 60
  data_out$nav_duration_h[i]   <- dt_sec / 3600
  
  data_out$tot_trip_dist_km[i] <- sum(
    getDist(ind_bird$location.lon, ind_bird$location.lat),
    na.rm = TRUE
  )
  
  data_out$nav_tortuosity[i] <- 83 / data_out$tot_trip_dist_km[i]
  
  data_out$mean_bearing_360[i] <- mean(ind_bird$bearing_360scale) # run paragraph 4 first to get these numbers
  
  data_out$sd_bearing_360[i] <- sd(ind_bird$bearing_360scale)
  
  data_out$mean_dev_88deg[i] <-  mean(ind_bird$dev_from_88)
  
  data_out$sd_dev_88deg[i] <-  sd(ind_bird$dev_from_88)
  
  
}

df_nav_measures <- data_out

remove(ind_bird, i, data_out)

df_nav_measures$birdID <- substr(df_nav_measures$bird_loggerID, 0, 6)

write.csv(df_nav_measures, "data_out/navigation track measures_2023_2024.csv", row.names = F)


df_nav_measures <- left_join(df_nav_measures, df_bio_capt1, by = "birdID")



#***********************************************************************************************
#* 2. Time spent circeling before picking direction
#***********************************************************************************************

# Measure distance of each point to colony

deg2rad <- function(deg) deg * pi/180

haversine_km <- function(lon1, lat1, lon2, lat2) {
  R <- 6371 # Earth radius in km
  delta_lon <- deg2rad(lon2 - lon1)
  delta_lat <- deg2rad(lat2 - lat1)
  a <- sin(delta_lat/2)^2 + cos(deg2rad(lat1)) * cos(deg2rad(lat2)) * sin(delta_lon/2)^2
  c <- 2 * atan2(sqrt(a), sqrt(1 - a))
  R * c
}

df_nav$dist_to_nest_km <- haversine_km(
  df_nav$location.lon, df_nav$location.lat,
  df_nav$nest_lon, df_nav$nest_lat
)


# Store plots in folder time_spent_spiraling


for (i in seq_along(unique(df_nav$bird_loggerID))) {
  
  ind_bird <- df_nav[df_nav$bird_loggerID == unique(df_nav$bird_loggerID)[i], ]
  
  print(unique(df_nav$bird_loggerID)[i])
  
  trip_date <- as.Date(ind_bird$date_time_EST_posix[1])
  
  png(filename = paste0("plots/time_spent_spiraling/", 
                        unique(df_nav$bird_loggerID)[i], "_dist_to_nest.png"),
      width = 800, height = 600)
  
  # speed color
  breaks <- c(-Inf, 5, 20, 40, 60, Inf)
  colors <- c("green", "yellow", "orange", "red", "darkred")
  speed_col <- colors[cut(ind_bird$speed, breaks = breaks, right = TRUE)]
  
  # plot points
  plot(ind_bird$date_time_EST_posix, ind_bird$dist_to_nest_km,
       type = "p", pch = 20, col = speed_col,
       xlab = "Time", ylab = "Distance to nest (km)",
       main = unique(ind_bird$bird_loggerID))
  
  # define morning civil twilight end and evening start
  civil_end_morning <- as.POSIXct(paste(trip_date, "04:56:00"), tz = "America/New_York")
  civil_start_evening <- as.POSIXct(paste(trip_date, "20:11:00"), tz = "America/New_York")
  
  # shade **morning night** (midnight → civil twilight start)
  rect(xleft = as.POSIXct(paste(trip_date, "00:00:00"), tz="America/New_York"),
       ybottom = par("usr")[3],
       xright = civil_end_morning,
       ytop = par("usr")[4],
       col = rgb(0.5,0.5,0.5,0.3), border = NA)
  
  # shade **evening night** (civil twilight end → 23:59)
  rect(xleft = civil_start_evening,
       ybottom = par("usr")[3],
       xright = as.POSIXct(paste(trip_date, "23:59:59"), tz="America/New_York"),
       ytop = par("usr")[4],
       col = rgb(0.5,0.5,0.5,0.3), border = NA)
  
  dev.off()
}


df_nav$time_since_release_min <- as.numeric(
  df_nav$date_time_EST_posix - ave(df_nav$date_time_EST_posix, df_nav$birdID, FUN = min),
  units = "mins"
)


# Plot distance to colony over time all birds in one plot

# generate colors for birds
cols <- paletteer_c("ggthemes::Sunset-Sunrise Diverging", length(unique(df_nav$birdID)))[
  as.numeric(factor(df_nav$birdID))]

plot(df_nav$time_since_release_min, df_nav$dist_to_nest_km,
     type = "p", pch = 20, cex = .1, col = cols,
     xlab = "Time since release [min]", ylab = "Distance to nest [km]")
abline(h = 83, lty = 2) 

# ggplot
ggplot(df_nav, aes(x = time_since_release_min, y = dist_to_nest_km)) +
  geom_point(size = .4, col = paletteer_c("ggthemes::Sunset-Sunrise Diverging", length(unique(df_nav$birdID)))[
    as.numeric(factor(df_nav$birdID))]) +
  geom_hline(yintercept = 83, linetype = "dashed", color = "grey8", size = .7) +
  labs(x = "Time since release [min]", y = "Distance to nest [km]",
       title = "Distance to colony over time ") +
  theme_classic()




#***********************************************************************************************
#* 3. VISUALIZE TRIPS WITH MEASURES
#***********************************************************************************************

# Change "ground.speed" to make legend more clear

colnames(df_nav)[colnames(df_nav) == 'ground.speed'] <- 'speed'

# store bounding box coordinates for area of interest
map_montreal <- c(left = -73.8,
                  bottom = 45.38,
                  right = -72.221,
                  top = 46.15)

# Import the map defined by coordinates in map_montreal from http://maps.stamen.com/
montreal_stamen <- get_stamenmap(bbox = map_montreal, zoom = 12)

for (i in seq(unique(df_nav$bird_loggerID))) {
  # Subset the dataset based on bird_loggerID
  myTracks <- subset(df_nav, unique(bird_loggerID)[i] == bird_loggerID)
  # Make sure it worked
  print(paste(i, " ", unique(myTracks$bird_loggerID[i]), " ", length(myTracks$bird_loggerID)))
  
  ggmap(montreal_stamen) +
    geom_point(data = myTracks, aes(x=location.lon, y=location.lat, 
                                    colour = speed), 
               size = 0.5, alpha = 0.5) +
    scale_colour_gradientn(colours = c("darkred", "red", "orange", "yellow","green"),
                           values = c(1.0, 0.7, 0.5, 0.4, 0.2, 0)) +
    #geom_path(data = myTracks, aes(x=location.lon, y=location.lat), colour = "darkred",
     #         alpha = 0.9) +
    geom_point(aes(x=-73.44026721860084, y=45.71247139102999), 
               colour  = "black", fill = "gold", shape = 23) +
    geom_point(aes(x = -72.369216, y = 45.701570), colour  = "black", fill = "gold", 
               shape = 24) +
    theme(legend.position = c(0.82, 0.1), 
          legend.key.height= unit(0.5, 'cm'),
          legend.key.width= unit(0.5, 'cm'),
          legend.direction="horizontal") +
    ggtitle(paste(myTracks$bird_loggerID, 
                  "\nDuration: ", round(data_out$nav_duration_h[i], digits = 1), " h,",
                  "\nDistance: ", round(data_out$tot_trip_dist_km[i], digits = 1), " km")) 
  # Save plots as tiff files
  ggsave(path = "plots/nav_dur_dist", filename = paste("nav_", 
                                                       unique(myTracks$bird_loggerID), 
                                                       ".tiff", sep=""), 
         device = "tiff", width = 5.5, height = 5.5) # Size is in inches, not pixels
  
} 


#, labs(fill='Speed [km/h]')


# All homing trips on one map

ggmap(montreal_stamen) +
  geom_point(data = df_nav, 
             aes(x = location.lon, y = location.lat, colour = birdID), 
             size = 0.3, alpha = 0.2) +
  geom_segment(aes(x = -73.44026721860084, y = 45.71247139102999,
                   xend = -72.369216, yend = 45.701570),
               colour = "black", linetype = "dashed", size = 0.8) +
  geom_point(aes(x = -73.44026721860084, y = 45.71247139102999), 
             colour  = "black", fill = "cyan", shape = 23) +
  geom_point(aes(x = -72.369216, y = 45.701570), 
             colour  = "black", fill = "cyan", shape = 24) +
  scale_colour_manual(values = paletteer_c("ggthemes::Sunset-Sunrise Diverging", length(unique(df_nav$birdID)))) + # or another palette
  theme_void() +  # optional, for a clean map
  theme(legend.position = "none")  # remove legend


# for methods: all free-ranging foraging trips on one map (to show that release site is good choice)

df_GPS_foraging <- read.csv("data_in/allbirds_GPS_redis_nocol.csv")

ggmap(montreal_stamen) +
  geom_point(data = df_GPS_foraging, 
             aes(x = x, y = y, colour = birdID), 
             size = 0.3, alpha = 0.2) +
  geom_path(data = df_GPS_foraging, aes(x=x, y=y, colour = birdID),
                     alpha = 0.6) +
  geom_segment(aes(x = -73.44026721860084, y = 45.71247139102999,
                   xend = -72.369216, yend = 45.701570),
               colour = "black", linetype = "dashed", size = 0.8) +
  geom_point(aes(x = -73.44026721860084, y = 45.71247139102999), 
             colour  = "black", fill = "cyan", shape = 23) +
  geom_point(aes(x = -72.369216, y = 45.701570), 
             colour  = "black", fill = "cyan", shape = 24) +
  scale_colour_manual(values = paletteer_c("ggthemes::Sunset-Sunrise Diverging", 
                                           length(unique(df_GPS_foraging$birdID)))) +
  theme_void() +  # optional, for a clean map
  theme(legend.position = "none")  # remove legend




#**************************************************************************************************
#* 4. Bearing
#**************************************************************************************************


# ensure release time is POSIXct
# df_nav$date_time_release_posix <- as.POSIXct(df_nav$date_time_release,
#                                             tz = "America/New_York")



# add bearing for each location
df_nav$bearing <- mapply(function(lon, lat, nest_lon, nest_lat) {
  bearing(c(lon, lat), c(nest_lon, nest_lat))
},
df_nav$location.lon,
df_nav$location.lat,
df_nav$nest_lon,
df_nav$nest_lat
)

# convert barings into 360 degrees scale
df_nav$bearing_360scale <- abs((df_nav$bearing + 180) %% 360 -180)

# deviation from 88 degrees (nest direction)

df_nav$dev_from_88 <- df_nav$bearing_360scale - 88


# individual bearings entire trip
for (i in seq(unique(df_nav$bird_loggerID))) {
  # Subset the dataset based on bird_loggerID
  myTracks <- subset(df_nav, unique(bird_loggerID)[i] == bird_loggerID)
  # Make sure it worked
  print(paste(i, " ", unique(myTracks$bird_loggerID[i]), " ", length(myTracks$bird_loggerID)))
  
  ggplot(myTracks, aes(x = bearing_360scale)) +
    geom_histogram(binwidth = 2.5, fill = "orange", color = "black") +
    geom_vline(xintercept = 88, linetype = "dashed", color = "grey8", size = .7) +
    labs(x = "Deviation from nest (°)", y = "Number of GPS fixes",
         title = paste0("Deviation from nest direction ", unique(myTracks$birdID[i]))) +
    theme_classic()
  
  # Save plots as tiff files
  ggsave(path = "plots/bearings", filename = paste("bearing_", 
                                                       unique(myTracks$bird_loggerID), 
                                                       ".tiff", sep=""), 
         device = "tiff", width = 5.5, height = 4) # Size is in inches, not pixels
  
} 


# Visualize north - south deviation from idea path
ggplot(df_nav_measures, aes(x = mean_dev_88deg)) +
  geom_histogram(binwidth = 2.5, fill = "#E56946", color = "black") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey8", size = .7) +
  labs(x = "Average Deviation from nest direction (°)", y = "Number of birds",
       title = "Average North - South deviation from nest direction ") +
  theme_classic()



range(df_nav_measures$mean_dev_88deg) #  -32.68098  43.03458

sum(df_nav_measures$mean_dev_88deg > 0) # 28 north of ideal path

sum(df_nav_measures$mean_dev_88deg < 0) # 10 south of ideal path

sum(df_nav_measures$mean_dev_88deg > -10 &
      df_nav_measures$mean_dev_88deg < 10) # 9

sum(df_nav_measures$mean_dev_88deg > -5 &
      df_nav_measures$mean_dev_88deg < 5) # 5

sum(df_nav_measures$mean_dev_88deg > -2 &
      df_nav_measures$mean_dev_88deg < 2) # 1


# Visualise average bearing of the first 10 min

df_nav_first30min <- df_nav[df_nav$time_since_release_min <= 30, ]

# get averages
mean_bearing_per_bird_10min <- aggregate(bearing ~ birdID,
                               data = df_nav_first10min,
                               FUN = mean,
                               na.rm = TRUE)
names(mean_dev88_per_bird_10min)[2] <- "mean_devfrom88_first10min"

names(mean_bearing_per_bird_10min)[2] <- "mean_bearing_first10min"


# 30 min
mean_bearing_per_bird_30min <- aggregate(bearing ~ birdID,
                                         data = df_nav_first30min,
                                         FUN = mean,
                                         na.rm = TRUE)
names(mean_bearing_per_bird_30min)[2] <- "mean_bearing_first30min"



df_nav_first60min <- df_nav[df_nav$time_since_release_min <= 60, ]
mean_bearing_per_bird_60min <- aggregate(bearing ~ birdID,
                                         data = df_nav_first60min,
                                         FUN = mean,
                                         na.rm = TRUE)
names(mean_bearing_per_bird_60min)[2] <- "mean_bearing_first60min"



# Visualize north - south deviation from idea path during first 10 min
ggplot(mean_bearing_per_bird_60min, aes(x = mean_bearing_first60min)) +
  geom_histogram(binwidth = 2.5, fill = "#E56946", color = "black") +
  geom_vline(xintercept = -88, linetype = "dashed", color = "grey8", size = .7) +
  labs(x = "Average bearing (°) within first h", y = "Number of birds",
       title = "Average bearing (°) within first h ") +
  theme_classic()


#**************************************************************************************************
#* 3. SUMMARY STATISTICS
#**************************************************************************************************

# Remove bird with low GPS precision
#df_nav_measures <- filter(data_out, !bird_loggerID %in% c("23LD02_123"))

# Release time navigational task
min(df_nav$time_release); max(df_nav$time_release) # 12:22, 16:57

# Time measures of navigation trips
max(df_nav_measures$nav_duration_h); median(df_nav_measures$nav_duration_h); 
mean(df_nav_measures$nav_duration_h); min(df_nav_measures$nav_duration_h)
# Max: 26.145 h; Median: 6.224583 h ; Mean: 9.77549; Min: 2.669167
sd(df_nav_measures$nav_duration_h) # 6.752979

# Distance measures of tracks
max(df_nav_measures$tot_trip_dist_km); median(df_nav_measures$tot_trip_dist_km); 
mean(df_nav_measures$tot_trip_dist_km); min(df_nav_measures$tot_trip_dist_km)
# Max:633.7212, median: 195.0164, mean:  207.9308, min: 106.3778 km
sd(df_nav_measures$tot_trip_dist_km)  #93.67544


max(df_nav_measures$nav_tortuosity); median(df_nav_measures$nav_tortuosity)
mean(df_nav_measures$nav_tortuosity); min(df_nav_measures$nav_tortuosity)
sd(df_nav_measures$nav_tortuosity)
# Max: 0.7802382
# median 0.4256231
# mean 0.4511705
# min 0.1309724
# sd: 0.1409163







# Correlation between distance and duration

plot(df_nav_measures$nav_duration_h, df_nav_measures$tot_trip_dist_km,
     ylab = "Trip distance [km]",
     xlab = "Trip duration [h]",
     pch = 16)
abline(lm(df_nav_measures$tot_trip_dist_km~df_nav_measures$nav_duration_h), 
       col = "red")

df_nav_measures$time_release_min <- 
  as.numeric(strptime(df_nav_measures$time_release, "%H:%M")) / 60

library(betareg)
summary(betareg(nav_tortuosity ~ time_release_min, data = df_nav_measures))

betareg(formula = nav_tortuosity ~ time_release_min, data = df_nav_measures)

# Quantile residuals:
#   Min      1Q  Median      3Q     Max 
# -2.5582 -0.5767 -0.0874  0.5581  2.5880 
# 
# Coefficients (mean model with logit link):
#   Estimate   Std. Error z value Pr(>|z|)
# (Intercept)      29935.976021 41615.557936   0.719    0.472
# time_release_min    -0.001015     0.001411  -0.719    0.472
# 
# Phi coefficients (precision model with identity link):
#   Estimate Std. Error z value   Pr(>|z|)    
# (phi)   11.821      2.606   4.536 0.00000572 ***
#   ---
#   Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1 
# 
# Type of estimator: ML (maximum likelihood)
# Log-likelihood: 21.35 on 3 Df
# Pseudo R-squared: 0.01312
# Number of iterations: 18 (BFGS) + 44 (Fisher scoring) 







