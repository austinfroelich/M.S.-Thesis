# setwd("~/Downloads/M.S. Thesis")
setwd("~/Downloads")
library(dplyr)
library(mosaic)
library(MASS)
library(ordinal)
library(nnet)
library(maps)

hotels = read.csv("Hotel_Reviews.csv")
hotels = na.omit(hotels)

colors = c("red", "green", "blue", "orange", "lightblue", "hotpink")

hotels$country = NA

# Partitions ----

# England

hotels$country = ifelse(
  hotels$lng < 2.5 & hotels$lat > 50,
  "UK",
  hotels$country
)

# Austria

hotels$country = ifelse(
  hotels$lng > 15,
  "Austria",
  hotels$country
)

# Spain

hotels$country = ifelse(
  hotels$lat < 42.4,
  "Spain",
  hotels$country
)

# Netherlands

hotels$country = ifelse(
  hotels$lng > 2.5 & hotels$lat > 50,
  "Netherlands",
  hotels$country
)

# France

hotels$country = ifelse(
  hotels$lng > 0 & hotels$lng < 5 & hotels$lat < 50 & hotels$lat > 45,
  "France",
  hotels$country
)

# Italy

hotels$country = ifelse(
  hotels$lng > 5 & hotels$lng < 15 & hotels$lat > 42.2 & hotels$lat < 47,
  "Italy",
  hotels$country
)


uk_hotels = subset(hotels, hotels$country == "UK")
italy_hotels = subset(hotels, hotels$country == "Italy")
france_hotels = subset(hotels, hotels$country == "France")
spain_hotels = subset(hotels, hotels$country == "Spain")
netherlands_hotels = subset(hotels, hotels$country == "Netherlands")
austria_hotels = subset(hotels, hotels$country == "Austria")

# histogram of review scores

histogram(hotels$Reviewer_Score)


# Plot of unique hotels ----

uniqs = tapply(hotels$Hotel_Name, hotels$country,
               function(x) length(unique(x)))

barplot(uniqs,
        ylim = c(0, 500),
        ylab = "Count of Unique Hotels",
        col = colors)

# Map Plot ----

hotels_pts = unique(hotels[, c("Hotel_Name", "lat", "lng")])

plot(NA,
     xlim = c(-5, 20),
     ylim = c(40, 55),
     asp = NA,
     xlab = "Longitude",
     ylab = "Latitude")

usr = par("usr")
rect(usr[1], usr[3], usr[2], usr[4],
     col = "lightblue", border = NA)

map("world",
    add = TRUE,
    fill = TRUE,
    col = "gray95")

points(hotels_pts$lng, hotels_pts$lat,
       col = "red",
       pch = 19)

# Histogram of country averages ----

score_country = barplot(mean(hotels$Reviewer_Score ~ hotels$country) - 5,
        ylim = c(5, 11),
        offset = 5)

arrows(
  x0 = score_country,
  y0 = mean(hotels$Reviewer_Score ~ hotels$country) - sd(hotels$Reviewer_Score ~ hotels$country),
  x1 = score_country,
  y1 = mean(hotels$Reviewer_Score ~ hotels$country) + sd(hotels$Reviewer_Score ~ hotels$country),
  angle = 90,
  code = 3,
  length = 0.02
)










