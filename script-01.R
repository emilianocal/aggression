## Emiliano Calvo Alcaniz, Anna Dornhaus
## (c) 2026
## What is the role of aggression in determining contest success? 

# Setup ------------------------------------
## Packages -------------------------
library("tidyverse")
library("googledrive")
library('lubridate') # I believe this is native with tidyverse but just confirming

## Connect to google drive -------------------------
# Run this code, then log into google drive in order to access the data sheet
drive_auth()

## Import datasheets -------------------------
### Download aggr info datasheet, contains individual and colony info
drive_download("aggr-ant-individuals", type = "csv", overwrite = TRUE)
### Download behavior datasheet, contains video behavior analysis
drive_download("aggr-dyadic-contests", type = "csv", overwrite = TRUE)

## Rename datasheets -------------------------
indivdf <- read.csv("aggr-ant-individuals.csv")
behaviordf <- read.csv("aggr-dyadic-contests.csv")

# Data wrangling -------------------------
## Data wrangling for indivdf -------------------------

## Change the data types to all be much more usable for analysis
### Switching to logical data type
### Set yes/nos to True/False
indivdf$SITE_SAME <- if_else(indivdf$SITE_SAME == "no", FALSE, TRUE)
indivdf$oa <- if_else(indivdf$oa == "no", FALSE, TRUE)

### Remove unnecessary columns and the first row which I straight up won't use
indivdf <- select(indivdf, -c(colony_worker_number, colony_brood_number, color))
indivdf <- indivdf[-1,]

### Turn grams to milligrams
indivdf <- indivdf |>
  rename(weight_mg = weight_grams) |>
  mutate(weight_mg = weight_mg * 1000)
  

## Data wrangling for behaviordf -------------------------
### Making the dfs clearly usable -------------------------
### Remove NA-NA dish lifted points (not getting used), and escape
behaviordf <- filter(behaviordf, colony_id != "NA")
behaviordf <- filter(behaviordf, behavior != "died")
behaviordf <- filter(behaviordf, behavior != "escape")
behaviordf <- filter(behaviordf, behavior != "off_camera")


### Set factor data types
behaviordf$behavior <- as.factor(behaviordf$behavior)
### Colors being factors will make things easier in a bit
behaviordf$focal_individual <- as.factor(behaviordf$focal_individual)

### Parsing the times so they're manipulate-able as time points
behaviordf$time_start <- ms(behaviordf$time_start)
behaviordf$time_end <- ms(behaviordf$time_end)

### Getting the duration for each behavior
behaviordf$duration <- (behaviordf$time_end - behaviordf$time_start) + 1
      

### Collapse multiple instances of same behavior per contest
behaviordf <- behaviordf |>
  # Group by the united columns
  group_by(contest_id, colony_id, focal_individual, behavior) |>
  # Take the sum of the united columns, make the duration numeric so it doesn't glitch
  summarise(duration = sum(as.numeric(duration))) |>
  ungroup()



### Add in every behavior for every individual
  # Also turn the NAs into 0s
behaviordf <- behaviordf |>
  group_by(contest_id, colony_id, focal_individual) |>
  complete(behavior) |>
  mutate(duration = ifelse(is.na(duration), 0, duration)) |>
  ungroup()


### add the "both" behavior durations to the individuals in each contest
  # then ungroup and remove the column that allowed us to do the adding
behaviordf <- behaviordf |>
  group_by(contest_id, behavior) |>
  mutate(
    both = sum(duration[focal_individual == "both"]),
    duration = if_else(focal_individual != both, duration + both, duration)
  ) |>
  ungroup() |>
  select(-both)


### Remove "both" columns which are redundant now
behaviordf <- filter(behaviordf, colony_id != "both")
behaviordf <- filter(behaviordf, focal_individual != "both")

### Log-ify
# behaviordf$logduration <- log1p(behaviordf$duration)

## Summary table for figures -------------------------
### merge the tables
mergedf <- full_join(
  indivdf
  , behaviordf 
  , by = join_by(contest_id, colony_id, ant_color_code == focal_individual))


oadf <- mergedf |>
  group_by(contest_id) |>
  dplyr::filter(!all(oa == FALSE)) |>
  dplyr::filter(behavior != "contact") |>
  ungroup()


# Figures -------------------------

## COLORS -------------------------
### Scaling colors
sc_colors <- c("pink1", "blue3", "yellow4")

### OA colors
  # 'lightsalmon' is false (no OA), 'tomato' is true (yes OA)
oa_colors <- c('lightblue', 'tomato')

# BLANK

## Individual morphology -------------------------
### Thorax Length to Weight
plot(indivdf$thorax_length_mm ~ indivdf$weight_mg
  , main = "Weight vs Thorax length"
  , xlab = "Indidvidual weight (mg)"
  , ylab = "Thorax length (mm)"
  , pch = 19
)

### Head width to Weight
plot(indivdf$head_width_mm ~ indivdf$weight_mg
  , main = "Weight vs Head width"
  , xlab = "Indidvidual weight (mg)"
  , ylab = "Head width (mm)"
  , pch = 19
)

### Femur length to Weight
plot(indivdf$femur_length_mm ~ indivdf$weight_mg
     , main = "Weight vs Femur length"
     , xlab = "Indidvidual weight (mg)"
     , ylab = "Femur length (mm)"
     , pch = 19
)



## Behavior figures -------------------------


### Boxplot of duration of behaviors including all of the zeros -------------------------
boxplot(duration ~ behavior
        , data = mergedf
        , range = 0
        , main = "Time spent exhibiting different behaviors"
        , xlab = "Behaviors"
        , ylab = "Duration of behavior (sec)")


stripchart(duration ~ behavior
        , data = mergedf
        , method = "jitter"
        , jitter = 0.1
        , pch = 20
        , cex = 0.4
        , add = TRUE
        , vertical = TRUE
        , col = adjustcolor("gray", alpha.f = 0.3)
)


### Boxplot of behaviors grouped by OA -------------------------
positions <- c(1,2, 3.1, 3.15, 4,5, 7,8)


boxplot(duration ~ oa * behavior
        , data = oadf
        , range = 0
        , at = positions
        , xaxt = "n" # hides the default x axis labels
        , main = "Time spent exhibiting different behaviors"
        , xlab = "Behaviors"
        , las = 2
        , cex.axis = 0.5
        , ylab = "Duration of behavior (sec)"
        , col = oa_colors
)

legend("topleft"
      , legend = c("Control", "OA")
      , fill =  oa_colors
      )

axis(1, at = c(1.5, 4.5, 7.5)
     , labels = c("Carrying opponent", "Hold brood", "Touch brood"))

stripchart(duration ~ oa * behavior
           , data = oadf
           , method = "jitter"
           , jitter = 0.1
           , at = positions
           , pch = 20
           , cex = 0.4
           , add = TRUE
           , vertical = TRUE
           , col = adjustcolor("gray1", alpha.f = 0.5)
)



### Boxplot of contact between groups -------------------------

### contact between oa pairs and non-oa pairs
contactdf <- mergedf
contactdf <- filter(contactdf, behavior != "hold_brood")
contactdf <- filter(contactdf, behavior != "touch_brood")
contactdf <- filter(contactdf, behavior != "carry_opponent")



boxplot(duration ~ oa * behavior
        , data = mergedf
        , range = 0
#        , at = positions
#        , xaxt = "n" # hides the default x axis labels
        , main = "Time spent exhibiting different behaviors"
        , xlab = "Behaviors"
        , las = 2
        , cex.axis = 0.5
        , ylab = "Duration of behavior (sec)"
        , col = oa_colors
)





# BLANK

qqnorm(zeromergedf$logduration)
abline(a = 1)


# Stat analysis -------------------------
####










