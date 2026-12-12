library(amt) 
library(lubridate)
library(move)
library(suncalc)
library(dplyr)
library(ggplot2)
library(tidyverse)
library(viridis)
library(RColorBrewer)
library(sf)
library(viridis) 


## Set directory
setwd("C:/Working folder/UMD/Conference/Analysis")


# Input CSV file
deer <- read.csv("Deer_DCdata_filtered.csv")

# Inspect the data
head(deer)
str(deer)

##make a new column
#deer$ts <- as.POSIXct(lubridate::mdy_hm(deer$datetime_local))
deer$ts <- as.POSIXct(lubridate::mdy(deer$lmt_date) + lubridate::hms(deer$lmt_time))


# How should i write time zone for new york for POSIXct?
deer$ts <- as.POSIXct(deer$ts, format="%Y-%m-%d %H:%M:%0S", tz = "America/New_York")




#' ### Data cleaning
#' Delete observations where missing lat or long or a timestamp.  There are no missing
#' observations in this data set, but it is still good practice to check.
ind <- complete.cases(deer[, c("longitude", "latitude", "ts")]) # x= longitude(UTM E)/ y= latitude (UTM N)


# The number of relocation with missing coordinates or timestamp (if any).
# Check how many are complete
table(ind)

# Keep only complete cases
deer <- deer %>% filter(ind)


#' Check for duplicated observations (ones with same lat, long, timestamp,
#'  and individual identifier). There are no duplicate
#' observations in this data set, but it is still good practice to check.
ind2 <- deer %>% 
  select(ts, longitude, latitude, id) %>%
  duplicated
sum(ind2) # no duplicates

# Remove duplicates if any
deer <- deer %>% filter(!ind2)

# Ensure id is a factor
deer$id <- as.factor(deer$id)


# Using `ggplot2` to plot the data
ggplot(deer, aes(x = longitude, y = latitude, color = id, group = id)) +
  geom_point(size = 1.5, alpha = 0.8) +
  coord_equal() +
  scale_color_viridis_d(option = "turbo") +  # vivid 30-color palette
  theme_minimal() +
  theme(legend.position = "",
        legend.text = element_text(size = 6),
        legend.title = element_text(size = 8)) +
  guides(color = guide_legend(nrow = 3, byrow = TRUE))  # to reduce legend clutter


## Creating a track in amt
# Before we can use the `amt` package to calculate step lengths, turn angles and oher movement menterics
# we need to add a class (track) to the data. Then, we can summarize the data by individual, month, etc.
#If we have a data set with  projected coordinates (UTM), we can use:
#trk <- make_track(deer, .x=utm.easting, .y=utm.northing, .t=timestamp, id = individual_local.identifier) 

# When using lat and lon
trk <- make_track(deer, 
                  .x = longitude, 
                  .y = latitude, 
                  lmt_date = lmt_date,
                  lmt_time = lmt_time,
                  .t = ts, 
                  id = id, 
                  crs = 4326)  # WGS 84 Lat/Lon

# Transform to Projected Coordinated System UTM Zone 18N (EPSG: 32618)
trk <- transform_coords(trk, 32618)

# Now  calculate day/night from the movement track
trk <- trk %>% time_of_day(include.crepuscule = TRUE) 


#calculate time difference
trk1 <- trk %>%
  arrange(id, t_) %>%
  group_by(id) %>%
  mutate(
    time_diff_min = round(as.numeric(difftime(t_, lag(t_), units = "mins"))),
    time_diff_hr  = round(as.numeric(difftime(t_, lag(t_), units = "hours")))
  ) %>%
  ungroup()



#' ## Movement Metrics
#' - dir_rel will calculate turning angles (relative angles)
#' - step_lengths will calculate distances between points
#' - nsd = Net Squared Displacement (distance from first point)

#' #' Note:  we have to calculate these characteristics separately for each 
#' individual (to avoid calculating a distance between say the last observation
#' of the first individual and the first observation of the second individual)

#' #'To do this, we could loop through individuals, calculate these
#' characteristics for each individual, then rbind the data 
#' back together. Or, use nested data frames and the map function
#' in the `purrr` package to do this with very little code. 
 
 
#' #' To see how nesting works, we can create a nested object by individual
nesttrk<-trk %>% nest(-id) 
nesttrk


#' Each row contains data from an individual.  For example, we can access data
#' from the first individual using:
nesttrk$data[[1]]

#' We could calculate movement characteristics by individual using:
data.steplength <-step_lengths(nesttrk$data[[1]])
head(data.steplength)

# Or we can add a columns to each nested column of data using `purrr::map`
trk1 <-trk %>% nest(-id) %>% 
  mutate(dir_abs = map(data, direction_abs,full_circle=TRUE, zero="N"), 
         dir_rel = map(data, direction_rel), 
         sl = map(data, step_lengths),
         nsd =map(data, nsd))%>%unnest()

###
class(trk1) <- trk.class
trk1

#calculate time difference
trk1 <- trk1 %>%
  arrange(id, t_) %>%
  group_by(id) %>%
  mutate(
    time_diff_min = round(as.numeric(difftime(t_, lag(t_), units = "mins"))),
    time_diff_hr  = round(as.numeric(difftime(t_, lag(t_), units = "hours")), 2)
  ) %>%
  ungroup()

##
trk1 <- trk1 %>%
  mutate(
    sl_per_hour = case_when(
      !is.na(time_diff_hr) & time_diff_hr < 1 ~ sl * (1 / time_diff_hr),
      !is.na(time_diff_hr) & time_diff_hr == 1 ~ sl,
      !is.na(time_diff_hr) & time_diff_hr > 1 ~ sl / time_diff_hr,
      TRUE ~ NA_real_
    )
  )



#' Now, calculate month, year, hour, week of each observation and add these to the dataset.
#' Unlike the movement characteristics, these calculations can be done all at once, 
#' since they do not utilize successive observations (like step lengths and turn angles do).
trk1 <- trk1 %>% 
  mutate(
    week = week(t_),
    month = month(t_, label=TRUE), 
    year = year(t_),
    hour = hour(t_))


###save 
write.csv(trk1,"movement_metrics_deer.csv", row.names = FALSE)

###Exploring more movement metrics (https://cran.r-project.org/web/packages/amt/amt.pdf)
#tot_dist()
#cum_dist()
#straightness()
#msd()
#intensity_use()



### Net-squared displacement
ggplot(trk1, aes(x = t_, y = nsd, color = id, group = id)) + 
  geom_path(size = 1) + 
  facet_wrap(~id, scales = "free") +
  labs(
    title = "Net-Squared Displacement",
    x = "Date",
    y = "Net-Squared Displacement (m2)",
    color = "Individual ID"
  ) +
  theme_minimal(base_size = 10) +
  theme(
    strip.text = element_text(size = 12),
    plot.title = element_text(hjust = 0.5),
    legend.position = "bottom"
  ) +
  guides(color = guide_legend(nrow = 1, byrow = TRUE))



#####
library(ggplot2)
library(gghalves)
library(dplyr)
library(ggthemes)

# Prepare data
trk1 <- trk1 %>%
  filter(!is.na(tod_), sl > 0) %>%
  mutate(
    tod_ = trimws(as.character(tod_)),
    tod_ = factor(tod_, levels = c("dawn", "day", "dusk", "night"))
  )

# Nudge value
n <- 0.02

# Plot
# Plot
# Plot
ggplot(trk1, aes(x = tod_, y = log(sl_per_hour), fill = tod_)) +
  geom_half_boxplot(center = TRUE, errorbar.draw = TRUE, width = 0.5,
                    nudge = n, color = "gray30", alpha = 0.8, outlier.shape = NA) +  # no outliers
  geom_half_violin(side = "r", nudge = n, alpha = 0.6, color = NA) +
  scale_fill_manual(values = c(
    "dawn" = "#9b59b6",
    "day"  = "#FFC300",
    "dusk" = "#FF5733",
    "night"= "#1F77B4"
  )) +
  scale_y_continuous(
    name = "Step Length per Hour (m/h)",
    labels = function(x) round(exp(x), 1),                         # show natural scale
    breaks = pretty(log(c(1, max(trk1$sl_per_hour, na.rm = TRUE))))
  ) +
  coord_cartesian(ylim = c(log(0.5), log(quantile(trk1$sl_per_hour, 0.99, na.rm = TRUE)))) +  # tighten y-axis
  xlab("Time of Day (hours)") +
  ggtitle("Movement Metrics") +
  theme_hc(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.position = "none",
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  )


# Save the plot
ggsave("step_length_by_time_of_day.png", width = 8, height = 6, dpi = 300)


# what can we plot more from the data
ggplot(trk1, aes(x = dir_rel, y = ..density.., fill = ..density..)) + 
  geom_histogram(breaks = seq(-pi, pi, length = 20), color = "black", alpha = 0.8) + 
  coord_polar(start = 0) + 
  theme_minimal() +
  scale_fill_gradient(low = "skyblue", high = "darkblue") +  # Gradient fill for better visualization
  ylab("Density") + 
  ggtitle("Turn Angle Distribution") + 
  scale_x_continuous(
    limits = c(-pi, pi), 
    breaks = c(-pi, -pi/2, 0, pi/2, pi), 
    labels = c("-π", "-π/2", "0", "π/2", "π")
  ) +
  facet_wrap(~id, ncol = 2) +  # Facet by id for individual distributions
  theme(
    panel.grid.major = element_line(color = "gray90"),
    axis.title.x = element_blank(),
    axis.title.y = element_text(size = 14, face = "bold"),
    plot.title = element_text(size = 16, face = "bold", hjust = 0.5),
    strip.text = element_text(size = 12, face = "bold")
  )

#####
ggplot(trk1, aes(x = dir_rel, y = ..density.., fill = ..density..)) + 
  geom_histogram(breaks = seq(-pi, pi, length = 20), color = "black", alpha = 0.8) + 
  coord_polar(start = 0) + 
  theme_minimal() +
  scale_fill_gradient(low = "skyblue", high = "darkblue") +
  ylab("Density") + 
  ggtitle("Turn Angle Distribution (All Individuals)") + 
  scale_x_continuous(
    limits = c(-pi, pi), 
    breaks = c(-pi, -pi/2, 0, pi/2, pi), 
    labels = c("-π", "-π/2", "0", "π/2", "π")
  ) +
  theme(
    panel.grid.major = element_line(color = "gray90"),
    axis.title.x = element_blank(),
    axis.title.y = element_text(size = 14, face = "bold"),
    plot.title = element_text(size = 16, face = "bold", hjust = 0.5)
  )


###
# If `month` is labeled (e.g., factor(month(t_), label = TRUE))
trk1 <- trk1 %>%
  mutate(season = case_when(
    month %in% c("Dec", "Jan", "Feb")  ~ "Winter",
    month %in% c("Mar", "Apr", "May")  ~ "Spring",
    month %in% c("Jun", "Jul", "Aug")  ~ "Summer",
    month %in% c("Sep", "Oct", "Nov")  ~ "Autumn",
    TRUE ~ NA_character_
  ))

###
ggplot(trk1, aes(x = season, y = sl_per_hour, fill = season)) +
  geom_boxplot(outlier.shape = NA, alpha = 0.7) +
  scale_y_continuous(
    limits = c(0, 100),                      # fixed scale
    breaks = seq(0, 100, by = 20),           # manual ticks every 50 units
    name = "Step Length per Hour (m/h)"
  ) +
  xlab("Season") +
  ggtitle("Seasonal movement metrics") +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.position = "none"
  )

# Save the plot
ggsave("step_length_by_season.png", width = 8, height = 6, dpi = 300)





