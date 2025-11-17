library(data.table)
library(dplyr)
library(ggplot2)
library(tidyr)
#install.packages("tabulapdf")
library(tabulapdf)
library(readxl)
#install.packages("writexl")
library(writexl)
library(stringr)
library(lubridate)
library(sf)


# START OF CODE

#download  05_Results by Class GR Cup Race 2 Official compare "BEST_LAP_NUM","BEST_LAP_TIME","BEST_LAP_KPH" 
#with 05_Provisional Results by Class_Race 2
#remove Henry Drury, Liam Harrison,Ramon Llano, Michael Edwards

convert_to_seconds <- function(time_str){
  if(is.na(time_str)) {
    return(NA_real_)
  }
  parts <- strsplit(time_str,":")[[1]]
  minutes <- as.numeric(parts[1])
  seconds <- as.numeric(parts[2])
  
  if (is.na(minutes)|| is.na(seconds)){
    return(NA_real_)
  }
  total_seconds <- minutes * 60 + seconds
  return(total_seconds)
}

results <- list.files(path = "FILEPATH/results/Final_Official/",full.names = T)
tracks <- read_xlsx("FILEPATH/results/Tracks.xlsx")

acum <- data.frame()

for (i in c(1,2,10)){
  data <- fread(results[i])
  
  data <- data%>%
    select("NUMBER","DRIVER", "POS","LAPS","ELAPSED","GAP_FIRST","GAP_PREVIOUS","BEST_LAP_NUM","BEST_LAP_TIME","BEST_LAP_KPH")%>%
    mutate(DRIVER = str_remove_all(DRIVER, "\\*"))%>%
    mutate(points = case_when(POS == 1 ~25,
                              POS == 2 ~18,
                              POS == 3 ~15,
                              POS == 4 ~12,
                              POS == 5 ~10,
                              POS == 6 ~8,
                              POS == 7 ~6,
                              POS == 8 ~4,
                              POS == 9 ~2,
                              POS == 10 ~1),
           NUMBER = case_when(DRIVER == "Karl Forman" ~ "03",
                              DRIVER == "Michael Edwards" ~"021",
                              .default = as.character(NUMBER)))%>%
    mutate(RACE_N = tracks$RACE_N[i],
           Track = tracks$TRACK[i])
  acum <- rbind(acum,data)
  
}


for (i in c(3,4,5,6,7,8,9,11,12,13,14)){
  data <- fread(results[14])
  
  data <- data%>%
    mutate(DRIVER = paste(DRIVER_FIRSTNAME,DRIVER_SECONDNAME, sep = " "),
           POS = POSITION,
           ELAPSED = TOTAL_TIME,
           BEST_LAP_NUM = FL_LAPNUM,
           BEST_LAP_TIME = FL_TIME,
           BEST_LAP_KPH = FL_KPH)%>%
    select("NUMBER","DRIVER", "POS","LAPS","ELAPSED","GAP_FIRST","GAP_PREVIOUS","BEST_LAP_NUM","BEST_LAP_TIME","BEST_LAP_KPH")%>%
    mutate(DRIVER = str_remove_all(DRIVER, "\\*"))%>%
    mutate(points = case_when(POS == 1 ~25,
                              POS == 2 ~18,
                              POS == 3 ~15,
                              POS == 4 ~12,
                              POS == 5 ~10,
                              POS == 6 ~8,
                              POS == 7 ~6,
                              POS == 8 ~4,
                              POS == 9 ~2,
                              POS == 10 ~1),
           NUMBER = case_when(DRIVER == "Karl Forman" ~ "03",
                              DRIVER == "Michael Edwards" ~"021",
                              .default = as.character(NUMBER)))%>%
    mutate(RACE_N = tracks$RACE_N[i],
           Track = tracks$TRACK[i])
  acum <- rbind(acum,data)
  
}

sectors <- list.files(path = "FILEPATH/results/Sector/",full.names = T)

sector <- data.frame()

for (i in seq_len(length(sectors))){
  data <- fread(sectors[i])
  
  data <- data%>%
    select("NUMBER","DRIVER_NAME", "LAP_NUMBER","LAP_TIME","LAP_IMPROVEMENT",
           "S1","S2","S3", 
           "S1_SECONDS","S2_SECONDS","S3_SECONDS",
           "S1_IMPROVEMENT","S2_IMPROVEMENT","S3_IMPROVEMENT",
           "KPH")%>%
    mutate(DRIVER_NAME = str_remove_all(DRIVER_NAME, "\\*"))%>%
    mutate(NUMBER = case_when(DRIVER_NAME == "Karl Forman" ~ "03",
                              DRIVER_NAME == "Michael Edwards" ~"021",
                              .default = as.character(NUMBER)))%>%
    mutate(RACE_N = tracks$RACE_N[i],
           Track = tracks$TRACK[i],
           LAP_TIME_S = sapply(LAP_TIME, convert_to_seconds))
  
  sector <- rbind(sector,data)
  
}

sector[sector == ''] <- NA

sector <- sector%>%
  group_by(NUMBER,RACE_N)%>%
  mutate(S1_IDL_DR = min(S1_SECONDS,na.rm = T),
         S2_IDL_DR = min(S2_SECONDS,na.rm = T),
         S3_IDL_DR = min(S3_SECONDS,na.rm = T))%>%
  ungroup()%>%
  group_by(NUMBER,RACE_N)%>%
  rowwise()%>%
  mutate(IDL_LP_DR = sum(S1_IDL_DR,S2_IDL_DR,S3_IDL_DR,na.rm=T))%>%
  ungroup()%>%
  mutate(IDL_LP_DR = sprintf("%d:%06.3f",floor(IDL_LP_DR/60),IDL_LP_DR%%60))%>%
  group_by(RACE_N,LAP_NUMBER)%>%
  mutate(S1_IDL_LP = min(S1_SECONDS,na.rm = T),
         S2_IDL_LP = min(S2_SECONDS,na.rm = T),
         S3_IDL_LP = min(S3_SECONDS,na.rm = T),
         FL_LPN = min(LAP_TIME_S,na.rm = T))%>% # need to convert to seconds before doing min
  ungroup()%>%
  group_by(NUMBER,RACE_N)%>%
  rowwise()%>%
  mutate(IDL_LP_LP = sum(S1_IDL_LP,S2_IDL_LP,S3_IDL_LP,na.rm=T))%>%
  ungroup()%>%
  group_by(RACE_N)%>%
  mutate(S1_IDL = min(S1_SECONDS,na.rm = T),
         S2_IDL = min(S2_SECONDS,na.rm = T),
         S3_IDL = min(S3_SECONDS,na.rm = T))%>%
  ungroup()%>%
  group_by(RACE_N)%>%
  rowwise()%>%
  mutate(IDL_LP = sum(S1_IDL,S2_IDL,S3_IDL,na.rm=T))%>%
  ungroup()
  
sector <- sector%>%
  mutate(across(where(is.numeric), ~replace(., is.infinite(.), NA)))  # need to convert to seconds before doing min

sector <- sector%>%
  mutate(IDL_LP_LP = sprintf("%d:%06.3f",floor(IDL_LP_LP/60),IDL_LP_LP%%60),
         FL_LPN = sprintf("%d:%06.3f",floor(FL_LPN/60),FL_LPN%%60),
         IDL_LP = sprintf("%d:%06.3f",floor(IDL_LP/60),IDL_LP%%60),)
            
#L1 : IDEAL LAP ALL DR |IDEAL LAP DR| IDEAL LAP of LAP|FASTERST LAP|BEST LAP|Lap Time| 

#Join lap chart data to sectors, need to transform to plot position over the course of the race

# difference between ideal lap and lap time in excel
#write_xlsx(sector,"FILEPATH/results/Sectors.xlsx")
    

grids <- list.files(path = "FILEPATH/results/Laps/",full.names = T)

grid <- data.frame()
race <- data.frame()

for (i in seq_len(length(grids))){
  data <- read_xlsx(grids[i])
  
  data_1 <- data%>%
    select("NR","POS","0")%>%
    mutate(RACE_N = tracks$RACE_N[i],
           Track = tracks$TRACK[i])
  
  grid <- rbind(grid,data_1)
  
  data_2 <- data%>%
    pivot_longer(cols = -c(NR,POS),
                 names_to = "LAP_NUMBER",
                 values_to = "NUMBER")%>%
    mutate(RACE_N = tracks$RACE_N[i],
           Track = tracks$TRACK[i])%>%
    mutate(NUMBER = as.character(str_replace_all(NUMBER, "['\"]", "")),
           LAP_NUMBER = as.character(str_replace_all(LAP_NUMBER, "['\"]", "")),)%>%
    mutate(LAP_NUMBER = as.integer(LAP_NUMBER))%>%
    select(-c(NR))
  
  race <- rbind(race,data_2)
  
}

grid <- grid%>%
  mutate(NUMBER = as.character(str_replace_all(NR, "['\"]", "")),
         GRID = as.character(str_replace_all(`0`, "['\"]", "")),)%>%
  select(NUMBER,POS,GRID,RACE_N,Track)

summary <- left_join(acum,grid, by = c("RACE_N","Track","NUMBER"))%>%
  mutate(FPOS = POS.x,
         GPOS = POS.y)%>%
  select(-c(GRID,POS.x,POS.y))

summary[summary == ''] <- NA

summary <- summary%>%
  group_by(RACE_N)%>%
  mutate(FL = min(BEST_LAP_TIME,na.rm = T),
         R_Laps = max(LAPS,na.rm = T))%>%
  ungroup()%>%
  group_by(RACE_N,NUMBER)%>%
  mutate(FL_W = case_when(BEST_LAP_TIME == FL~1,
                          .default = 0))%>%
  ungroup()%>%
  rowwise()%>%
  mutate(Gain = GPOS - FPOS,
         Min = min(GPOS,FPOS),
         Max = max(GPOS,FPOS),
         Range = Max-Min)%>%
  ungroup()

lap_times <- sector%>%
  group_by(NUMBER, RACE_N)%>%
  select(NUMBER, RACE_N, Track,IDL_LP_DR,IDL_LP)%>%
  ungroup()

summary <- left_join(summary,lap_times)

summary <- summary %>%
  distinct()

sector <- sector%>%
  left_join(summary%>%select(c(NUMBER, RACE_N, Track,BEST_LAP_NUM,BEST_LAP_TIME,BEST_LAP_KPH,FL)))

lap_analysis <- sector%>%
  select(NUMBER, RACE_N,LAP_NUMBER, Track,LAP_TIME,IDL_LP_LP,FL_LPN,IDL_LP_DR,BEST_LAP_TIME,IDL_LP,FL,KPH)

sector_analysis <- sector%>%
  select(NUMBER, RACE_N,LAP_NUMBER, Track,S1_SECONDS,S2_SECONDS,S3_SECONDS,S1_IDL,S2_IDL,S3_IDL,S1_IDL_LP,S2_IDL_LP,S3_IDL_LP,S1_IDL_DR,S2_IDL_DR,S3_IDL_DR)%>%
  mutate(S1_R = S1_IDL_LP -S1_SECONDS,
         S2_R = S2_IDL_LP - S2_SECONDS ,
         S3_R = S3_IDL_LP - S3_SECONDS,
         S1_RDR = S1_IDL_DR -S1_SECONDS,
         S2_RDR = S2_IDL_DR - S2_SECONDS ,
         S3_RDR = S3_IDL_DR - S3_SECONDS)%>%
  pivot_longer(
    cols = starts_with("S"),
    names_to = c("Sector"),
    values_to = "Time"
  )%>%
  separate(col = Sector, 
           into = c("S", "Var"), 
           sep = "_", 
           extra = "merge")%>%
  pivot_wider(names_from = Var, values_from = Time)%>%
  rename(IDL_SLP = IDL_LP)

range <- sector_analysis %>%
  filter(Var == "R") %>%
  pivot_wider(
    names_from = "Var",
    values_from = "Time"
  )

seconds <- sector_analysis %>%
  filter(Var == "SECONDS") %>%
  pivot_wider(
    names_from = "Var",
    values_from = "Time")%>%
  rename(SecTime = "SECONDS")

range_DR <- sector_analysis %>%
  filter(Var == "RDR") %>%
  pivot_wider(
    names_from = "Var",
    values_from = "Time")
  
sector_analysis <- sector_analysis%>%
  filter(Var != "R")%>%
  filter(Var != "RDR")

sector_analysis <- left_join(sector_analysis,range)
sector_analysis <- left_join(sector_analysis,range_DR)
sector_analysis <- left_join(sector_analysis,seconds)

sector_analysis <- left_join(sector_analysis,lap_analysis)

sector_analysis <- sector_analysis%>%
  mutate(LAP_TIME = sapply(LAP_TIME, convert_to_seconds),
         IDL_LP_LP= sapply(IDL_LP_LP, convert_to_seconds),
         FL_LPN= sapply(FL_LPN, convert_to_seconds),
         IDL_LP_DR= sapply(IDL_LP_DR, convert_to_seconds),
         BEST_LAP_TIME= sapply(BEST_LAP_TIME, convert_to_seconds),
         IDL_LP= sapply(IDL_LP, convert_to_seconds),
         FL= sapply(FL, convert_to_seconds))

lap_analysis <- left_join(lap_analysis,race)

write_xlsx(lap_analysis,"FILEPATH/results/lap_analysis.xlsx")

write_xlsx(sector_analysis,"FILEPATH/results/sector_analysis.xlsx")

#Group by race and driver

Driver_Summary <- summary%>%
  group_by(NUMBER,DRIVER)%>%
  summarise(total_points = sum(points,na.rm = T),
            Win_Count = sum(FPOS == 1,na.rm = T),
            POL_Count = sum(GPOS == 1,na.rm = T),
            Pod_Count = sum(FPOS <= 3,na.rm = T),
            T10_Count = sum(FPOS <= 10,na.rm = T),
            Best = min(FPOS,na.rm = T),
            Worst = max(FPOS,na.rm = T),
            FL_Count = sum(FL_W,na.rm = T),
            TOTAL_LAPS = sum(LAPS,na.rm = T),
            Perc_Laps = round((TOTAL_LAPS/291)*100,1),
            Med_GRD = median(GPOS,na.rm = T),
            Med_FP = median(FPOS,na.rm = T),
            AVG_FP = mean(FPOS,na.rm = T),
            AVG_GP = mean(GPOS,na.rm = T),
            AVG_GN = mean(Gain,na.rm = T)
           )
            

season <- summary%>%
  select(NUMBER,DRIVER,points,RACE_N)%>%
  pivot_wider(names_from = RACE_N, values_from = points)%>%
  rowwise()%>%
  mutate(R1 = `1`,
         R2 = sum(`1`,`2`,na.rm = T),
         R3 = sum(R2, `3`,na.rm = T),
         R4 = sum(R3, `4`,na.rm = T),
         R5 = sum(R4, `5`,na.rm = T),
         R6 = sum(R5, `6`,na.rm = T),
         R7 = sum(R6, `7`,na.rm = T),
         R8 = sum(R7, `8`,na.rm = T),
         R9 = sum(R8, `9`,na.rm = T),
         R10 = sum(R9, `10`,na.rm = T),
         R11 = sum(R10, `11`,na.rm = T),
         R12 = sum(R11, `12`,na.rm = T),
         R13 = sum(R12, `13`,na.rm = T),
         R14 = sum(R13, `14`,na.rm = T),)%>%
  ungroup()%>%
  select(NUMBER,DRIVER,starts_with("R"))%>%
  pivot_longer(cols = starts_with("R"),
               names_to = "RACE",
               values_to = "Points")%>%
  mutate(RACE = str_remove(RACE, "R"))

write_xlsx(season,"FILEPATH/results/season.xlsx")

p <- as.data.frame(table(season$DRIVER,season$NUMBER))

p <- filter(p,Freq > 0)


x <- fread("FILEPATH/results/Final/14_Results by Class_Race 2_INDY.csv")

#redo for other race and tracks
telem <- read.csv("FILEPATH/barber-motorsports-park (1)/barber/R1_barber_telemetry_data.csv")
telem <- read.csv("FILEPATH/barber-motorsports-park (1)/barber/R2_barber_telemetry_data.csv")

GR86002000_1 <- telem%>%
  select("vehicle_id","lap","timestamp","telemetry_name","telemetry_value")%>%
  group_by(vehicle_id) %>%
  arrange(timestamp, .by_group = TRUE)%>%
  mutate(flag = as.numeric(as.factor(timestamp)))%>%
  ungroup()%>%
  distinct(vehicle_id,lap,timestamp,telemetry_name, .keep_all = TRUE)%>%
  pivot_wider(names_from = telemetry_name,values_from = telemetry_value)%>%
  filter(vehicle_id %nin% c("GR86-004-78","GR86-013-80"))

GR86002000_1[ GR86002000_1 == "NULL"] <- NA
GR86002000_1 <- GR86002000_1 %>% 
  drop_na(VBOX_Long_Minutes)%>%
  distinct(vehicle_id,lap,VBOX_Long_Minutes,.keep_all = TRUE)#%>%
  #st_as_sf(coords = c("VBOX_Long_Minutes","VBOX_Lat_Min"), crs = 4326)%>%
  #st_transform(6345)

GR86002000_2 <- GR86002000_2 %>% 
  filter(vehicle_id %nin% c("GR86-004-78","GR86-013-80"))

write.csv(GR86002000_2,"FILEPATH/results/Maps/Barber_Race2_Telem.csv")

#install.packages("zoo")
library(zoo)

tele_clean <- GR86002000_1%>%
  select(-timestamp)%>%
  group_by(vehicle_id,lap)%>%
  mutate(speed_fill = speed)%>%
  mutate(nmot_fill = nmot)%>%
  mutate(speed_fill = na.approx(speed_fill, na.rm = FALSE,rule = 2))%>%
  mutate(nmot_fill = na.approx(nmot_fill, na.rm = FALSE,rule = 2))%>%
  ungroup()

library(units)

`%nin%` = Negate(`%in%`)

tele_clean <- GR86002000_1%>%
  select(vehicle_id,lap,timestamp,VBOX_Long_Minutes,VBOX_Lat_Min)%>%
  mutate(id = paste(vehicle_id,lap,sep="_"))%>%
  group_by(id)%>%
  mutate(n = n(),
         point_ID = row_number())%>%
  ungroup()%>%
  #filter( n > 200)%>%
  filter(lap > 3)%>%
  filter(lap < 28)%>%
  filter(vehicle_id %nin% c("GR86-033-46","GR86-036-98"))#%>%
  #filter(id != "GR86-049-88_14")%>%
  #filter(id != "GR86-033-46_10")%>%
  




# Convert to an sf object (points)
points_sf <- st_as_sf(tele_clean, coords = c("VBOX_Long_Minutes","VBOX_Lat_Min"), crs = 4326)%>%
  st_transform(6345)# Use an appropriate CRS

telem_distance <- data.frame()

for (VL in unique(points_sf$id)){
  print( VL)
  data <- points_sf%>%
    filter(id == VL)
  
  # 2. Create a LINESTRING from the points
  # Extract coordinates from the sf points object
  line_coords <- st_coordinates(data)
  
  # Create an sfg LINESTRING object
  line_sfg <- st_linestring(line_coords)
  
  # Convert to an sf object (line)
  line_sf <- st_sf(geometry = st_sfc(line_sfg, crs = 6345))
  
  # 3. Calculate distance along the line to each point
  # Initialize a vector to store distances
  distances_along_line <- numeric(nrow(data))
  
  # The first point has a distance of 0
  distances_along_line[1] <- 0
  
  # Loop through the remaining points to calculate cumulative distance
  for (i in 2:nrow(data)) {
    # Create a sub-linestring from the first point to the current point
    sub_line_coords <- line_coords[1:i, ]
    sub_line_sfg <- st_linestring(sub_line_coords)
    
    # Calculate the length of this sub-linestring
    distances_along_line[i] <- st_length(st_sfc(sub_line_sfg, crs = 6345))
  }
  
  points_with_distance_sf <- data %>%
    mutate(distance_along_line = distances_along_line)
  
  telem_distance <- rbind(telem_distance,points_with_distance_sf)
}



# 2. Create a LINESTRING from the points
# Extract coordinates from the sf points object
line_coords <- st_coordinates(points_sf)

# Create an sfg LINESTRING object
line_sfg <- st_linestring(line_coords)

# Convert to an sf object (line)
line_sf <- st_sf(geometry = st_sfc(line_sfg, crs = 6345))

# 3. Calculate distance along the line to each point
# Initialize a vector to store distances
distances_along_line <- numeric(nrow(points_sf))

# The first point has a distance of 0
distances_along_line[1] <- 0

# Loop through the remaining points to calculate cumulative distance
for (i in 2:nrow(points_sf)) {
  # Create a sub-linestring from the first point to the current point
  sub_line_coords <- line_coords[1:i, ]
  sub_line_sfg <- st_linestring(sub_line_coords)
  
  # Calculate the length of this sub-linestring
  distances_along_line[i] <- st_length(st_sfc(sub_line_sfg, crs = 6345))
}

points_with_distance_sf <- points_sf %>%
  mutate(distance_along_line = distances_along_line)


write.csv(tele_clean,"FILEPATH/results/Maps/barber_telem_clean2_google.csv")


write_xlsx(tele_clean,"FILEPATH/results/Maps/barber_telem_clean2.xlsx")

st_write(tele_clean,"FILEPATH/results/Maps/barber_telem_clean2.geojson")

GR86002000_1 <- GR86002000_1%>%
  filter(speed > 0)

#filter lap  > 3  lap <= 27 then assign ID based on vehicle ID and lap # then reset lap 3 to 1 and go from there
# join with start time also filtered to 3 and 27 
# calculate elapsed time since first time stamp of lap 3 then create new field with elapsed time added to start time
# reproject points to utm zone 16, join by nearest for distance along track and sector
# 

GR86002000_1 <- GR86002000_1%>%
  #filter(speed > 0)%>%
  #filter(vehicle_id == "GR86-002-000")%>%
  st_as_sf(coords = c("VBOX_Long_Minutes","VBOX_Lat_Min"), crs = 4326)

GR86002000_2 <- telem%>%
  select("vehicle_id","lap","timestamp","telemetry_name","telemetry_value")%>%
  filter(telemetry_name %in% c("nmot"))%>%
  group_by(vehicle_id) %>%
  arrange(timestamp, .by_group = TRUE)%>%
  ungroup()%>%
  group_by(timestamp) %>%
  #filter(n() > 1)%>% 
  #mutate(group_id2 = consecutive_id(timestamp))
  mutate(group_id = cur_group_id()) %>%
  ungroup()%>%
  #mutate(group_id = rep(seq(4, by = 4, length.out = ceiling(n() / 2)), each = 2)[seq_along(telemetry_name)])%>%
  pivot_wider(names_from = telemetry_name,values_from = telemetry_value)%>%
  filter(nmot > 0)
  select(-group_id)

GR86002000_3 <- telem%>%
  select("vehicle_id","lap","timestamp","telemetry_name","telemetry_value")%>%
  filter(telemetry_name %in% c("speed"))%>%
  group_by(vehicle_id) %>%
  arrange(timestamp, .by_group = TRUE)%>%
  #mutate(id = row_number())%>%
  ungroup()%>%
  mutate(group_id = rep(seq(5, by = 5, length.out = ceiling(n() / 1)), each = 1)[seq_along(telemetry_name)])%>%
  #mutate(group_id2 = consecutive_id(timestamp))
  pivot_wider(names_from = telemetry_name,values_from = telemetry_value)

GR86002000 <- left_join(GR86002000_1,GR86002000_2,by = join_by(vehicle_id, timestamp))
GR86002000 <- left_join(GR86002000,GR86002000_3,by = join_by(vehicle_id, lap, group_id))



GR86002000 <- GR86002000%>%
  filter(speed > 0)

GR86004078 <- telem2[[2]]%>%
  filter(telemetry_name %in% c("accx_can","accy_can","pbrake_r","pbrake_f","gear","aps","VBOX_Long_Minutes","VBOX_Lat_Min"))%>%
  mutate(group_id = ceiling(row_number() / 8))%>%
  pivot_wider(names_from = telemetry_name,values_from = telemetry_value)

location <- telem%>%
  select("vehicle_id","lap","meta_time","telemetry_name","telemetry_value")%>%
  filter(telemetry_name %in% c("VBOX_Long_Minutes","VBOX_Lat_Min","speed"))

LAT <- location%>%
  filter(telemetry_name == "VBOX_Lat_Min")%>%
  mutate(ID = row_number())%>%
  pivot_wider(names_from = telemetry_name,values_from = telemetry_value)%>%
  rename(Lat = VBOX_Lat_Min)

LON <- location%>%
  filter(telemetry_name == "VBOX_Long_Minutes")%>%
  mutate(ID = row_number())%>%
  pivot_wider(names_from = telemetry_name,values_from = telemetry_value)%>%
  rename(Lon = VBOX_Long_Minutes)%>%
  select(ID,Lon)

gear <- telem%>%
  filter(telemetry_name == "gear")%>%
  mutate(ID = row_number())%>%
  pivot_wider(names_from = telemetry_name,values_from = telemetry_value)%>%
  select(ID,gear)

dist <- telem%>%
  filter(telemetry_name == "Laptrigger_lapdist_dls")%>%
  mutate(ID = row_number())%>%
  pivot_wider(names_from = telemetry_name,values_from = telemetry_value)%>%
  select(ID,Laptrigger_lapdist_dls)

pbrake_f <- telem%>%
  filter(telemetry_name == "pbrake_f")%>%
  mutate(ID = row_number())%>%
  pivot_wider(names_from = telemetry_name,values_from = telemetry_value)%>%
  select(ID,pbrake_f)

pbrake_r <- telem%>%
  filter(telemetry_name == "pbrake_r")%>%
  mutate(ID = row_number())%>%
  pivot_wider(names_from = telemetry_name,values_from = telemetry_value)%>%
  select(ID,pbrake_r)

pedal <- telem%>%
  filter(telemetry_name == "aps")%>%
  mutate(ID = row_number())%>%
  pivot_wider(names_from = telemetry_name,values_from = telemetry_value)%>%
  select(ID,aps)

acc_y <- telem%>%
  filter(telemetry_name == "accy_can")%>%
  mutate(ID = row_number())%>%
  pivot_wider(names_from = telemetry_name,values_from = telemetry_value)%>%
  select(ID,accy_can)

acc_x <- telem%>%
  filter(telemetry_name == "accx_can")%>%
  mutate(ID = row_number())%>%
  pivot_wider(names_from = telemetry_name,values_from = telemetry_value)%>%
  select(ID,accx_can)

Speed <- location%>%
  filter(telemetry_name == "speed")%>%
  mutate(ID = row_number())%>%
  pivot_wider(names_from = telemetry_name,values_from = telemetry_value)%>%
  select(ID,speed)

rpm <- telem%>%
  filter(telemetry_name == "nmot")%>%
  mutate(ID = row_number())%>%
  pivot_wider(names_from = telemetry_name,values_from = telemetry_value)%>%
  select(ID,nmot)


car1_lap_10 <- left_join(LAT,LON)
car1_lap_10 <- left_join(car1_lap_10,pedal)

car1_lap_10 <- car1_lap_10[seq(1, nrow(car1_lap_10), 5), ]

car1_lap_10 <- car1_lap_10%>%
  mutate(ID = row_number())

car1_lap_10 <- head(car1_lap_10,-1)

car1_lap_10 <- left_join(car1_lap_10,Speed)

car1_lap_10 <- car1_lap_10%>%
  filter(speed > 0)%>%
  #filter(vehicle_id == "GR86-002-000")%>%
  st_as_sf(coords = c("Lon","Lat"), crs = 4326)%>%
  #select(lap,speed)%>%
  #filter(lap == 8)%>%
  group_by(vehicle_id,ID) %>%
  summarize(do_union = FALSE) %>% # do_union=FALSE is important here
  st_cast("LINESTRING") 

lines_list <- lapply(1:(nrow(car1_lap_10)-1), function(i){
  pt1 = car1_lap_10[i,]
  pt2 = car1_lap_10[i+ 1,]
  line_geom = st_sfc(st_linestring(rbind(st_coordinates(pt1),st_coordinates(pt2))),crs = st_crs(car1_lap_10))
  avg_speed = mean(c(pt1$speed,pt2$speed))
  vehicle_id = pt2$vehicle_id
  lap = pt2$lap
  st_sf(avg_speed = avg_speed, geometry = line_geom)
})

lines_sf <- do.call(rbind,lines_list)

v_distance_along <- function(points, line, dist_unit = "km") {
  # packages
  require(sf)
  require(sfnetworks)
  require(dplyr)
  require(units)
  # check inputs
  if (!inherits(points, "sf") && !inherits(points, "sfc")) {
    stop("'points' must be an sf or sfc object containing POINT or MULTIPOINT geometries.")
  }
  if (!inherits(line, "sf") && !inherits(line, "sfc")) {
    stop("'line' must be an sf or sfc object containing a LINESTRING or MULTILINESTRING geometry.")
  }
  if (!all(st_geometry_type(points) %in% c("POINT", "MULTIPOINT"))) {
    stop("The second argument must be POINT or MULTIPOINT geometries.")
  }
  if (!st_geometry_type(line) %in% c("LINESTRING", "MULTILINESTRING")) {
    stop("The first argument must be a LINESTRING or MULTILINESTRING.")
  }
  if (is.na(sf::st_crs(points)) | is.na(sf::st_crs(line))) {
    stop("Both 'points' and 'line' must have a defined coordinate reference system (see ?st_crs).")
  }
  if (sf::st_is_longlat(points) | sf::st_is_longlat(line)) {
    stop("")
  }
  if (sf::st_crs(points) != sf::st_crs(line)) {
    stop("'points' and 'line' must have the same coordinate reference system (see ?st_crs).")
  }
  if (!units::ud_are_convertible(dist_unit, "meter")) {
    stop("'dist_unit' must be a valid unit of length.")
  }
  line <- sf::st_cast(line, "LINESTRING")  # ensure single LINESTRING
  path <- sfnetworks::as_sfnetwork(sf::st_as_sf(sf::st_sfc(line$geometry)),
                                   directed = FALSE)
  near <- sf::st_nearest_points(points, line)
  snap <- suppressWarnings(sf::st_sfc(lapply(near, function(l) sf::st_cast(l, "POINT")),
                                      crs = sf::st_crs(line)))
  pathx <- sfnetworks::st_network_blend(path, snap)  # add snapped points to network
  dist <- pathx |>
    sfnetworks::activate("edges") |>
    sf::st_as_sf() |>
    dplyr::mutate(length = sf::st_length(x)) |>
    sf::st_drop_geometry() |>
    dplyr::mutate(dist = round(cumsum(units::set_units(length - length[1], dist_unit,
                                                       mode = "standard")), 1),
                  from = dplyr::case_when(  # re-order vertices, moving line end to last position
                    from == 1L ~ 1L,
                    from == 2L ~ max(from),
                    from >= 3L ~ from - 1L,
                  )) |>
    dplyr::select(from, dist)
  return(dist)
}

car1_lap_10 <- left_join(car1_lap_10,Speed)

car1_lap_10 <- car1_lap_10%>%
  filter(row_number() %% 5 != 0)

#split into drivers upload to AGOL 
colors <- c("#999999", "#E69F00", "#56B4E9")
colors <- colors[as.numeric(car1_lap_10$lap)]

mycolors <- c('royalblue1', 'darkcyan', 'oldlace')
data$color <- mycolors[ as.numeric(car1_lap_10$lap) ]


install.packages("scatterplot3d") # Install
library("scatterplot3d") 
library(rgl)

plot3d( 
  x=car1_lap_10$Lon, y=car1_lap_10$Lat, z=car1_lap_10$speed, 
  col = data$color, 
  type = 's', 
  radius = .1,
  xlab="Lat", ylab="Lon", zlab="Speed")

scatterplot3d(car1_lap_10[,5:7])


#get turn locations for each track, create polygon around turn, intersect with points, plot vars vs drivers 
st_write(car1_lap_10,"FILEPATH/results/Maps/barber_GR86-002-000.geojson")
st_write(GR86002000_1,"FILEPATH/results/Maps/GR86002000_1.shp")


plot(car1_lap_10)


telem <- data.table::fread("FILEPATH/barber-motorsports-park/barber/R1_barber_telemetry_data.csv")

Speed <- telem%>%
  filter(telemetry_name == "speed")%>%
  filter(telemetry_value > 0)%>%
  mutate(ID = row_number())%>%
  pivot_wider(names_from = telemetry_name,values_from = telemetry_value)%>%
  select(ID,speed)


df <- extract_tables("FILEPATH/results/02_Starting Grid by Number_ Race 2_SONOMA.PDF")[[1]]
write.csv(df,"FILEPATH/results/12_Lap Chart_Race 2_SONOMA.csv")

lapchart <- read.csv("FILEPATH/cota/LapChart.csv",check.names = F)
lapchart <- read_excel("FILEPATH/results/12_Lap Chart_Race 2_SEBRING.xlsx")
#keep leading zeros
LC_Long <- lapchart%>%
  mutate(NUMBER = case_when(NUMBER == 3 ~ "03",
                            .default = as.character(NUMBER)))%>%
  select(-NR)%>%
  pivot_longer(cols = !c("POS"),
               names_to = "LAP_NUMBER",
               values_to = "NUMBER")%>%
  mutate(LAP_NUMBER = as.integer(LAP_NUMBER),
         NUMBER = as.character(str_replace_all(NUMBER, "['\"]", "")))

Grd <- LC_Long%>%
  filter(LAP_NUMBER == 0)%>%
  mutate(Grid = POS)%>%
  select(-c("POS","LAP_NUMBER"))

LC <- LC_Long%>%
  filter(LAP_NUMBER > 0)

sections <- fread("FILEPATH/results/Sector/23_AnalysisEnduranceWithSections_Race 2_SEBRING.csv")
#keep leading zeros
sections <- sections%>%
  mutate(DRIVER_NAME = str_replace_all(DRIVER_NAME, "\\\\*", ""))%>%
  mutate(NUMBER = case_when(DRIVER_NAME == "Karl Forman" ~ "03",
                            DRIVER_NAME == "Michael Edwards" ~"021",
                            .default = as.character(NUMBER)))%>%
  select("NUMBER","DRIVER_NAME", "LAP_NUMBER","LAP_TIME","LAP_IMPROVEMENT",
         "S1","S2","S3", 
         "S1_SECONDS","S2_SECONDS","S3_SECONDS",
         "S1_IMPROVEMENT","S2_IMPROVEMENT","S3_IMPROVEMENT",
         "KPH","FL_time")

sections_laps <- left_join(sections,LC, by = c("LAP_NUMBER","NUMBER"))

#rbind results and sessions and use driver name to update encoding of NUMBER make sure you add a race and location field as well

results <- fread("FILEPATH/results/Final/13_Results by Class_Race 1_INDY.csv")
results <- results%>%
  select("NUMBER","DRIVER", "POS","LAPS","ELAPSED","GAP_FIRST","GAP_PREVIOUS","BEST_LAP_NUM","BEST_LAP_TIME","BEST_LAP_KPH")%>%
  mutate(points = case_when(POS == 1 ~25,
                            POS == 2 ~18,
                            POS == 3 ~15,
                            POS == 4 ~12,
                            POS == 5 ~10,
                            POS == 6 ~8,
                            POS == 7 ~6,
                            POS == 8 ~4,
                            POS == 9 ~2,
                            POS == 10 ~1),
         NUMBER = case_when(DRIVER == "Karl Forman" ~ "03",
                            DRIVER == "Michael Edwards" ~"021",
                            .default = as.character(NUMBER)))

results <- left_join(results,Grd, by = c("NUMBER"))

loli <- results%>%
  pivot_longer(cols = c("POS","Grid"),
               names_to = "Var",
               values_to = "Value")%>%
  select(NUMBER,Var,Value)
#min
#max
#range

write_xlsx(loli, path = "FILEPATH/cota/Grid_Finish_Race2_Cota.xlsx")



start <- fread("FILEPATH/circuit-of-the-americas/COTA/Race 1/COTA_lap_start_time_R1.csv")
end <- fread("FILEPATH/circuit-of-the-americas/COTA/Race 1/COTA_lap_end_time_R1.csv")
provision <- fread("FILEPATH/circuit-of-the-americas/COTA/Race 1/05_Provisional Results by Class_Race 1_Anonymized.CSV")
weather <- fread("FILEPATH/circuit-of-the-americas/COTA/Race 1/26_Weather_Race 1_Anonymized.CSV")
laptime <- fread("FILEPATH/circuit-of-the-americas/COTA/Race 1/COTA_lap_time_R1.csv")
results <- fread("FILEPATH/circuit-of-the-americas/COTA/Race 1/00_Results GR Cup Race 1 Official_Anonymized.CSV")

colnames(telem)

speed <- telem%>%
  filter(telemetry_name == "speed")%>%
  filter(lap >= 3)%>%
  filter(vehicle_number == 3 | vehicle_number == 8 | vehicle_number == 13) 
  #filter(telemetry_value == 0)%>%
  #filter(vehicle_number == 2)%>%
  select( "vehicle_number","lap", "meta_time" ,"telemetry_value", "timestamp")%>%
  #arrange(timestamp)%>%
  #mutate(time_diff = difftime(meta_time, lag(meta_time), units = "secs"), 
  #       dspl = telemetry_value * as.numeric(time_diff))%>%
  #mutate(dspl = replace_na(dspl, 0),
  #       tot_dsp = cumsum(dspl))

ggplot(speed, aes(x = timestamp, y = telemetry_value, color = vehicle_number)) +
  geom_line() +
  labs(
    title = "Variable Over Time by Group",
    x = "Time",
    y = "Value"
  ) +
  facet_wrap(~ lap)+
  theme_minimal()

counts <- telem%>%
  filter(telemetry_name == "speed")%>%
  group_by(lap,vehicle_number)%>%
  summarise(count = n())%>%
  ungroup()


T1 <- st_read("FILEPATH/results/Maps/Sonoma.geojson")%>%
  mutate(Track = "SONOMA RACEWAY",
         RACE_N = 1)
T1b <- st_read("FILEPATH/results/Maps/Sonoma.geojson")%>%
  mutate(Track = "SONOMA RACEWAY",
         RACE_N = 2)
T2 <- st_read("FILEPATH/results/Maps/COTA.geojson")%>%
  mutate(Track = "CIRCUIT OF THE AMERICAS",
         RACE_N = 3)
T2b <- st_read("FILEPATH/results/Maps/COTA.geojson")%>%
  mutate(Track = "CIRCUIT OF THE AMERICAS",
         RACE_N = 4)
T3 <- st_read("FILEPATH/results/Maps/sebring.geojson")%>%
  mutate(Track = "SEBRING INTERNATIONAL RACEWAY",
         RACE_N = 5)
T3b <- st_read("FILEPATH/results/Maps/sebring.geojson")%>%
  mutate(Track = "SEBRING INTERNATIONAL RACEWAY",
         RACE_N = 6)
T4 <- st_read("FILEPATH/results/Maps/VIRG.geojson")%>%
  mutate(Track = "VIRGINIA INTERNATIONAL RACEWAY",
         RACE_N = 7)
T4b <- st_read("FILEPATH/results/Maps/VIRG.geojson")%>%
  mutate(Track = "VIRGINIA INTERNATIONAL RACEWAY",
         RACE_N = 8)
T5 <- st_read("FILEPATH/results/Maps/RoadAmerica.geojson")%>%
  mutate(Track = "ROAD AMERICA",
         RACE_N = 9)
T5b <- st_read("FILEPATH/results/Maps/RoadAmerica.geojson")%>%
  mutate(Track = "ROAD AMERICA",
         RACE_N = 10)
T6 <- st_read("FILEPATH/results/Maps/Barber.geojson")%>%
  mutate(Track = "BARBER MOTORSPORTS PARK",
         RACE_N = 11)
T6b <- st_read("FILEPATH/results/Maps/Barber.geojson")%>%
  mutate(Track = "BARBER MOTORSPORTS PARK",
         RACE_N = 12)
T7 <- st_read("FILEPATH/results/Maps/Barber.geojson")%>%
  mutate(Track = "INDIANAPOLIS MOTOR SPEEDWAY",
         RACE_N = 13)
T7b <- st_read("FILEPATH/results/Maps/Barber.geojson")%>%
  mutate(Track = "INDIANAPOLIS MOTOR SPEEDWAY",
         RACE_N = 14)

Tracks_sp <- rbind(T1,T2,T3,T4,T5,T6,T7,T1b,T2b,T3b,T4b,T5b,T6b,T7b)%>%
  mutate(S = paste0("S",S),
         RACE_N = as.character(RACE_N))

st_write(Tracks_sp,"FILEPATH/results/Maps/All_Tracks.geojson")

library(purrr)

tele_clean <- data.frame(
  VBOX_Long_Minutes = c(-79.5, -79.4, -79.3, -79.2, -79.1,
                        -79.5, -79.4, -79.3, -79.2, -79.1,
                        -79.5, -79.4, -79.3, -79.2, -79.1),
  VBOX_Lat_Min = c(43.7, 43.8, 43.9, 43.8, 43.7,
                   43.7, 43.8, 43.9, 43.8, 43.7,
                   43.7, 43.8, 43.9, 43.8, 43.7),
  vehicle_ID = c(rep("car_A", 5), rep("car_B", 5), rep("car_A", 5)),
  lap = c(rep(1, 5), rep(1, 5), rep(2, 5))
) %>%
  # Ensure the data is sorted to create the correct line
  arrange(vehicle_ID, lap, VBOX_Long_Minutes)

points_sf <- st_as_sf(tele_clean,
                      coords = c("VBOX_Long_Minutes", "VBOX_Lat_Min"),
                      crs = 4326) %>%
  st_transform(6345) # Use an appropriate projected CRS for accurate distance


# 3. Create lines and calculate cumulative distance by group
points_with_distance_sf <- points_sf %>%
  filter(lap > 2)%>%
  filter(lap < 27)%>%
  # Group data by vehicle and lap number
  group_by(vehicle_id, lap) %>%
  # First, extract the coordinates for the current group
  mutate(coords = list(st_coordinates(.)),
         # Then, use map2 to correctly apply st_linestring
         # .x is the current point index, .y is the coordinates for the group
         line_segment = map2(1:n(), coords, ~st_linestring(.y[1:.x, ])),
         # Calculate the length of each line segment
         distance_along_line = st_length(line_segment)) %>%
  # Remove the temporary 'line_segment' and 'coords' columns
  select(-line_segment, -coords) %>%
  ungroup()

# View the result
print(points_with_distance_sf)

# 4. Optional: Create the final line layers for each lap and car
lines_sf <- points_sf %>%
  group_by(vehicle_id, lap) %>%
  summarise(do_union = FALSE, .groups = 'drop') %>%
  st_cast("LINESTRING")

# View the final lines
print(lines_sf)
