install.packages("dplyr")
install.packages("tidyverse")
install.packages("reshape2")
install.packages("sf")
install.packages("geojsonf")
install.packages("tmap")
install.packages("ggplot2")
install.packages("ggplot")
install.packages("cartogram")
install.packages("pals")
install.packages("corrplot")
install.packages("geojsonsf")
install.packages("geojson2")
install.packages("tmap")
install.packages("intersects")
install.packages("cartogram")
install.packages("join")
install.packages("arrange")
install.packages("dcast")
install.packages(c("sf", "dplyr", "ggplot2", "tigris", "viridis", "tidygeocoder"))


library(dplyr)
library(tidyverse)
library(reshape2)
library(sf)
library(geojsonsf)
library(geojson2)
library(tmap)
library(ggplot2)
library(ggplot)
library(viridis)
library(cartogram)
library(pals)
library(corrplot)
library(tmap)
library(intersects)
library(sf)
library(cartogram_cont)
library(arrange)
library(dcast)
library(readxl)

getwd()
setwd(choose.dir())

#input data
co_crash_2010 <- st_read("data/cocrash2010.xlsx")
co_crash_2020 <- st_read("data/cocrash2020.xlsx")
sf_co_tract <- st_read("data/cb_2023_08_CO_tract_500k/cb_2023_08_tract_500k.shp")

#contingency table for urban vs rural
co_crash_2010_urban_rural <- table(co_crash_2010$RUCODE)
head(co_crash_2010_urban_rural)
co_crash_2020_urban_rural <- table(co_crash_2020$RUCODE)
head(co_crash_2020_urban_rural)

#plot: contingency table
barplot(co_crash_2010_urban_rural, main="Colorado Crashes in 2010", las=2, cex.names = 0.5, col = "skyblue", ylim = c(0, 70000))
barplot(co_crash_2020_urban_rural, main="Colorado Crashes in 2020", las=2, cex.names = 0.5, col = "skyblue", ylim = c(0, 70000))


co_crash_2010['DRIVER_1']
co_crash_2010['DRIVER_2']
co_crash_2010['DRIVER_3']
co_crash_2010$DRIVER_1
co_crash_2010$DRIVER_2
co_crash_2010$DRIVER_3
co_crash_2010['DRIVER_1','FACTOR_1']


co_crash_2020['DRIVER_1']
co_crash_2020['DRIVER_2']
co_crash_2020['DRIVER_3']
co_crash_2020$DRIVER_1
co_crash_2020$DRIVER_2
co_crash_2020$DRIVER_3
co_crash_2020['DRIVER_1','FACTOR_1']

#attempt at pie chart
ggplot(co_crash_2010, aes(x="", y=DRIVER_1, fill=DRIVER_1)) +
  geom_bar(stat="identity", width=1) +
  coord_polar("y", start=0)

driver1_co_crash_2010 <- ggplot(co_crash_2010, aes(x="", y=DRIVER_1, fill=DRIVER_1)) +
  geom_bar(stat="identity", width=1) +
  coord_polar("y", start=0) +
  theme_minimal() +
  theme(axis.title.x = element_blank(),
        axis.title.y = element_blank()) +
  scale_fill_brewer(palette="Set2") +
  ggtitle("Percentage of Impaired Drivers")



##TEST - WORKED!! JOINED DRIVERS 1,2,&3 for 2010 & 2020
combined_all <- rbind(combined_df_2010, combined_df_2020_1)

library(dplyr)

combined_filtered <- combined_all %>%
  filter(DRIVER != "NO IMPAIRMENT SUSPECTED")
combined_summary <- combined_filtered %>%
  group_by(Year, DRIVER) %>%
  summarise(Count = n()) %>%
  ungroup()
combined_summary <- combined_filtered %>%
  group_by(Year, DRIVER) %>%
  summarise(Count = n()) %>%
  ungroup()

library(ggplot2)

ggplot(combined_summary, aes(x = reorder(DRIVER, Count), y = Count, fill = Year)) +
  geom_col(position = position_dodge()) +
  coord_flip() +
  theme_minimal() +
  labs(title = "Driver Impairment Comparison (Excluding No Impairment): 2010 vs 2020",
       x = "Impairment Type",
       y = "Number of People") +
  scale_fill_brewer(palette = "Blues")

pdf("driver_impairment_comparison_1.pdf", width = 8, height = 6)  # Open PDF device, set file name and size

ggplot(combined_summary, aes(x = reorder(DRIVER, Count), y = Count, fill = Year)) +
  geom_col(position = position_dodge()) +
  coord_flip() +
  theme_minimal() +
  labs(title = "Driver Impairment Comparison (Excluding No Impairment): 2010 vs 2020",
       x = "Impairment Type",
       y = "Number of People") +
  scale_fill_brewer(palette = "Blues")

dev.off()  # Close PDF device









# Remove "no impairment suspected" from 2010
combined_df_2010 <- combined_df_2010[combined_df_2010$DRIVER != "NO IMPAIRMENT SUSPECTED", ]

# Remove "no impairment suspected" from 2020
combined_df_2020_1 <- combined_df_2020_1[combined_df_2020_1$DRIVER != "NO IMPAIRMENT SUSPECTED", ]

class(combined_df_2020_1)



combined_df_2020 <- table(combined_df_2020$DRIVER)

combined_drivers_2020_1 <- c(co_crash_2020$DRIVER_1,
                           co_crash_2020$DRIVER_2,
                           co_crash_2020$DRIVER_3)
combined_drivers_2020_1 <- c(co_crash_2020$DRIVER_1,
                           co_crash_2020$DRIVER_2,
                           co_crash_2020$DRIVER_3)

combined_df_2020 <- data.frame(DRIVER = combined_drivers_2020)

combined_df_2020 <- combined_df_2020[combined_df_2020$DRIVER != "NO IMPAIRMENT SUSPECTED", ]

table(combined_df_2020$DRIVER)


# Step 1: Combine drivers from all 3 driver columns
combined_drivers_2020 <- c(co_crash_2020$DRIVER_1,
                           co_crash_2020$DRIVER_2,
                           co_crash_2020$DRIVER_3)

# Step 2: Convert to data frame
combined_df_2020 <- data.frame(DRIVER = combined_drivers_2020)

# Step 3: Remove "NO IMPAIRMENT SUSPECTED"
combined_df_2020 <- combined_df_2020 %>%
  filter(DRIVER != "NO IMPAIRMENT SUSPECTED")

# Step 4: Summarize counts
combined_df_2020_summary <- combined_df_2020 %>%
  group_by(DRIVER) %>%
  summarise(Count = n()) %>%
  ungroup()

# Step 5: Optional - add percentages (if you want)
combined_df_2020_summary <- combined_df_2020_summary %>%
  mutate(Percentage = round(100 * Count / sum(Count), 2))









# Step 1: Combine drivers from all 3 driver columns
combined_drivers_2010 <- c(co_crash_2010$DRIVER_1,
                           co_crash_2010$DRIVER_2,
                           co_crash_2010$DRIVER_3)

# Step 2: Convert to data frame
combined_df_2010 <- data.frame(DRIVER = combined_drivers_2020)

# Step 3: Remove "NO IMPAIRMENT SUSPECTED"
combined_df_2010 <- combined_df_2010 %>%
  filter(DRIVER != "NO IMPAIRMENT SUSPECTED")

# Step 4: Summarize counts
combined_df_2010_summary <- combined_df_2010 %>%
  group_by(DRIVER) %>%
  summarise(Count = n()) %>%
  ungroup()

# Step 5: Optional - add percentages (if you want)
combined_df_2010_summary <- combined_df_2010_summary %>%
  mutate(Percentage = round(100 * Count / sum(Count), 2))



pdf("plot/combined_df_2020_summary.pdf")
print(combined_df_2020_summary)
dev.off()

##PIE CHART FOR 2020
ggplot(combined_df_2020_summary, aes(x = "", y = Count, fill = DRIVER)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y") +
  theme_minimal() +
  theme(axis.title.x = element_blank(),
        axis.title.y = element_blank()) +
  scale_fill_brewer(palette = "Set6") +
  ggtitle("2020 Impairment")

ggplot(combined_df_2010_summary, aes(x = "", y = Count, fill = DRIVER)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y") +
  theme_minimal() +
  theme(axis.title.x = element_blank(),
        axis.title.y = element_blank()) +
  scale_fill_brewer(palette = "Set6") +
  ggtitle("2010 Impairment")



ggplot(combined_df_2010_summary, aes(x = reorder(DRIVER, Count), y = Count, fill = DRIVER)) +
  geom_col() +
  coord_flip() +
  theme_minimal() +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "2010 Impairment (Bar Chart)", x = "Impairment Type", y = "Number of People")

ggplot(combined_df_2010_summary, aes(x = reorder(DRIVER, Count), y = Count, fill = DRIVER)) +
  geom_col() +
  coord_flip() +
  theme_minimal() +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "2010 Impairment", x = "Impairment Type", y = "Number of People") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1)))

ggplot(combined_df_2020_summary, aes(x = reorder(DRIVER, Count), y = Count, fill = DRIVER)) +
  geom_col() +
  coord_flip() +
  theme_minimal() +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "2020 Impairment", x = "Impairment Type", y = "Number of People") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1)))


pdf("combined_df_summary_2010.pdf", width = 8, height = 6)  # open PDF device with size in inches

ggplot(combined_df_2010_summary, aes(x = reorder(DRIVER, Count), y = Count, fill = DRIVER)) +
  geom_col() +
  coord_flip() +
  theme_minimal() +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "2010 Impairment", x = "Impairment Type", y = "Number of People") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1)))

dev.off()  # close PDF device

pdf("combined_df_summary_2020.pdf", width = 8, height = 6)  # open PDF device with size in inches

ggplot(combined_df_2020_summary, aes(x = reorder(DRIVER, Count), y = Count, fill = DRIVER)) +
  geom_col() +
  coord_flip() +
  theme_minimal() +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "2020 Impairment", x = "Impairment Type", y = "Number of People") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1)))

dev.off()  # close PDF device


View(combined_df_2010)
View(combined_df_2020_1)

##attempt a line chart
ggplot(data = combined_df_2010, aes(x = impairment_types, y = combined_drivers_2010,)) + 
  geom_line(size = 1) + 
  geom_point(size = 2) +
  scale_x_discrete(
    breaks = c("Alcohol Involved", "Rx/Medication/Drugs", "Alcohol/Drugs", "No Impairment Suspected"),
    labels = c("Alcohol Involved", "Rx/Medication/Drugs", "Alcohol/Drugs", "No Impairment Suspected")
  ) + 
  ggtitle("Driver Impairment in 2010") + 
  xlab("Impairment Type") + 
  ylab("Number of People") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

##summarize counts of impairment types
library(dplyr)

# Count occurrences of each impairment type in combined drivers for 2010
impairment_counts_2010 <- combined_df_2010 %>%
  filter(DRIVER %in% c("Alcohol Involved", "Rx/Medication/Drugs", "Alcohol/Drugs", "No Impairment Suspected")) %>%
  group_by(DRIVER) %>%
  summarise(count = n()) %>%
  ungroup()



##map attempt - testing
class(co_crash_2010)
class(co_crash_2020)


co_crash_sf_2010 <- st_as_sf(co_crash_2010,
                             coords = c("LONGITUDE", "LATITUDE"),
                             crs = 4326,  # WGS84 (standard GPS)
                             remove = FALSE)

co_crash_sf_2020 <- st_as_sf(co_crash_2020,
                             coords = c("LONGITUDE", "LATITUDE"),
                             crs = 4326,
                             remove = FALSE)

class(co_crash_sf_2010)
class(co_crash_sf_2020)


##add combined driver impairment
co_crash_sf_2010_long <- co_crash_2010 %>%
  select(DRIVER_1, DRIVER_2, DRIVER_3, LONGITUDE, LATITUDE) %>%  # keep only needed columns for now
  pivot_longer(cols = starts_with("DRIVER"), names_to = "driver_position", values_to = "DRIVER") %>%
  filter(!is.na(DRIVER))

co_crash_sf_2020_long <- co_crash_2020 %>%
  select(DRIVER_1, DRIVER_2, DRIVER_3, LONGITUDE, LATITUDE) %>%  # keep only needed columns for now
  pivot_longer(cols = starts_with("DRIVER"), names_to = "driver_position", values_to = "DRIVER") %>%
  filter(!is.na(DRIVER))

library(tidyr)      # For pivot_longer
library(dplyr)


co_crash_sf_2010_long <- st_as_sf(co_crash_sf_2010_long,
                                  coords = c("LONGITUDE", "LATITUDE"),
                                  crs = 4326,
                                  remove = FALSE)

co_crash_sf_2020_long <- st_as_sf(co_crash_sf_2020_long,
                                  coords = c("LONGITUDE", "LATITUDE"),
                                  crs = 4326,
                                  remove = FALSE)

impairment_types <- c("Alcohol Involved", "Rx/Medication/Drugs", "Alcohol/Drugs", "No Impairment Suspected")

crash_map_2010 <- co_crash_sf_2010_long %>%
  filter(DRIVER %in% impairment_types)
crash_map_2020 <- co_crash_sf_2020_long %>%
  filter(DRIVER %in% impairment_types)

library(tmap)
tmap_mode("view")

tm_shape(crash_map_2010) +
  tm_dots(col = "DRIVER", palette = "Set2", title = "Driver Impairment (2010)")


st_geometry(crash_map_2010)
summary(co_crash_2010$LONGITUDE)
summary(co_crash_2010$LATITUDE)

co_crash_sf_2010_long <- st_as_sf(co_crash_sf_2010_long,
                                  coords = c("LONGITUDE", "LATITUDE"),
                                  crs = 4326,
                                  remove = FALSE)

co_crash_sf_2020_long <- st_as_sf(co_crash_sf_2020_long,
                                  coords = c("LONGITUDE", "LATITUDE"),
                                  crs = 4326,
                                  remove = FALSE)

class(co_crash_sf_2010_long)
st_geometry(co_crash_sf_2010_long)
class(co_crash_sf_2020_long)
st_geometry(co_crash_sf_2020_long)

summary(co_crash_2020$LONGITUDE)  # or the actual longitude column name
summary(co_crash_2020$LATITUDE)   # or the actual latitude column name


st_crs(co_crash_sf_2020_long)
plot(co_crash_2020$LONGITUDE, co_crash_2020$LATITUDE)

##MAP???
library(tmap)

# Set tmap to view mode (interactive map)
tmap_mode("view")

# Map for 2010
map_2010 <- tm_shape(crash_map_2010) +
  tm_dots(col = "DRIVER", palette = "Set2", title = "Impairment Type (2010)")

# Map for 2020
map_2020 <- tm_shape(crash_map_2020) +
  tm_dots(col = "DRIVER", palette = "Set2", title = "Impairment Type (2020)")

# View maps
map_2010
map_2020

##DIEIEIEIE)EEVOSKJFODSKJ
st_geometry(crash_map_2010)



nrow(co_crash_sf_2010_long)
nrow(co_crash_sf_2010_long %>% filter(DRIVER %in% impairment_types))
unique(co_crash_sf_2010_long$DRIVER)


impairment_types <- c("Alcohol Involved", "Rx/Medication/Drugs", "Alcohol/Drugs", "No Impairment Suspected")
filtered_data <- co_crash_sf_2010_long %>%
  filter(DRIVER %in% impairment_types)

unique(co_crash_sf_2010_long$DRIVER)


library(stringr)
install.packages("stringr")
library(stringr)
filtered_data <- co_crash_sf_2010_long %>%
  filter(str_detect(tolower(DRIVER), "alcohol") | 
           str_detect(tolower(DRIVER), "rx") |
           str_detect(tolower(DRIVER), "drugs") |
           str_detect(tolower(DRIVER), "no impairment"))


###trying to plot the map again
library(tmap)
tmap_mode("view")

map_2010 <- tm_shape(crash_map_2010) +
  tm_dots(col = "DRIVER", palette = "Set2", title = "Impairment Type (2010)")

map_2020 <- tm_shape(crash_map_2020) +
  tm_dots(col = "DRIVER", palette = "Set2", title = "Impairment Type (2020)")

map_2010
map_2020


#10/15/2025
#calcuate percentage
combined_df_2010['Percentage'] <- 100 * combined_df_2010$Count / sum(combined_df_2010$Count)
combined_df_2010['Percentage'] <- round(combined_df_2010['Percentage'], 2)

ggplot(combined_df_2010, aes(x="", y=Percentage, fill=DRIVER)) +
  geom_bar(stat="identity", width=1)

ggplot(combined_df_2010, aes(x="", y=Count, fill=DRIVER)) +
  geom_bar(stat="identity", width=1) +
  coord_polar("y", start=0)

summary(combined_df_2010$Percentage)


#test
combined_df_2010 <- data.frame(
  DRIVER = c("ALCOHOL INVOLVED", "NO IMPAIRMENT SUSPECTED", "RX/MEDICATION/DRUGS", "ALCOHOL/DRUGS"),
  Count = c(5080, 291560, 525, 630)
)


sum(combined_df_2010$DRIVER == "ALCOHOL INVOLVED")
sum(combined_df_2010$DRIVER == "NO IMPAIRMENT SUSPECTED")
sum(combined_df_2010$DRIVER == "RX/MEDICATION/DRUGS")
sum(combined_df_2010$DRIVER == "ALCOHOL/DRUGS")


plot_impairment <- ggplot(combined_df_2010, aes(x="", y=Count, fill=DRIVER)) +
  geom_bar(stat="identity", width=1) +
  coord_polar("y", start=0) + 
  theme_minimal() + 
  theme(axis.title.x = element_blank(),
        axis.title.y = element_blank())  +
  scale_fill_brewer(palette="Set2") +
  ggtitle("2010 Impairment")

pdf("plot/plot_impairment.pdf")
print(plot_impairment)
dev.off()

ggplot(data = combined_df_2010, 
       aes(x=DRIVER, y=percentage, group=impairment, color=city)) + 
  geom_line()

ggplot(data = combined_df_2020, 
       aes(x=DRIVER, y=percentage, group=impairment, color=city)) + 
  geom_line()


crash_data$TOTAL_INJURIES <- rowSums(crash_data[, c("INJURY 00", "INJURY 01", "INJURY 02", "INJURY 03", "INJURY 04")], na.rm = TRUE)

library(readxl)

library(readxl)

crash_data <- read_excel("G:/GES3030_Fall2024_ONLINE/Meghan Boniecki/GeoViz/posterproject/data/cocrash2010.xlsx")
names(crash_data)

library(ggplot2)

ggplot(crash_data, aes(x = LONGITUDE, y = LATITUDE, color = TOTAL_INJURIES)) +
  geom_point(alpha = 0.6, size = 2) +
  scale_color_viridis_c(option = "plasma") +
  theme_minimal() +
  labs(title = "Crash Injuries Map (2010)",
       color = "Total Injuries")

library(ggplot2)
library(viridis)  # for nice color scales

ggplot(crash_data, aes(x = Longitude, y = Latitude)) +
  geom_point(aes(color = TOTAL_INJURIES, size = TOTAL_INJURIES), alpha = 0.7) +
  scale_color_viridis(option = "magma", direction = -1, name = "Total Injuries") +
  scale_size_continuous(range = c(1, 6), guide = "none") +  # size varies but no legend for size
  coord_fixed(ratio = 1.3) +  # keep map aspect ratio natural (longitude/latitude)
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "right",
    panel.grid.major = element_line(color = "gray90"),
    panel.grid.minor = element_blank()
  ) +
  labs(
    title = "Crash Injuries in 2010",
    x = "LONGITUDE",
    y = "LATITUDE"
  )

summary(crash_data$LONGITUDE)
summary(crash_data$LATITUDE)

####scatter plot
ggplot(crash_data, aes(x = LONGITUDE, y = LATITUDE)) +
  geom_point(aes(color = TOTAL_INJURIES, size = TOTAL_INJURIES), alpha = 0.7) +
  scale_color_viridis(option = "magma", direction = -1, name = "Total Injuries") +
  scale_size(range = c(1, 6), guide = "none") +
  coord_fixed() +
  theme_minimal() +
  labs(title = "Crash Injuries in 2010", x = "LONGITUDE", y = "LATITUDE")

ggplot(crash_data, aes(x = LONGITUDE, y = LATITUDE)) +
  geom_point(alpha = 0.5) +
  coord_fixed() +
  labs(title = "Raw Crash Locations")

sum(is.na(crash_data$LONGITUDE))
sum(is.na(crash_data$LATITUDE))


summary(co_crash_2010$LONGITUDE)
summary(co_crash_2010$LATITUDE)
summary(co_crash_2020$LATITUDE)
summary(co_crash_2020$LONGITUDE)

names(co_crash_2010)

install.packages("tigris")
library(tigris)
options(tigris_use_cache = TRUE)

counties_sf <- counties(cb = TRUE, resolution = "20m", year = 2020, class = "sf")


library(sf)

crash_points <- st_as_sf(crash_data, coords = c("LONGITUDE", "LATITUDE"), crs = 4326, remove = FALSE)
crash_with_county <- st_join(crash_points, counties_sf, join = st_within)

counties <- counties(state = "CO", cb = TRUE, class = "sf")
crash_sf <- st_as_sf(crash_data, coords = c("LONGITUDE", "LATITUDE"), crs = 4326, remove = FALSE)
counties <- st_transform(counties, crs = st_crs(crash_sf))

crashes_with_county <- st_join(crash_sf, counties, join = st_within)

injuries_by_county <- crashes_with_county %>%
  st_drop_geometry() %>%
  group_by(NAME) %>%
  summarise(TOTAL_INJURIES = sum(TOTAL_INJURIES, na.rm = TRUE))
county_map <- left_join(counties, injuries_by_county, by = "NAME")


tm_shape(county_map) +
  tm_polygons("TOTAL_INJURIES",
              palette = "Orange",
              style = "quantile",
              title = "Crash Injuries") +
  tm_layout(
    title = "Colorado Crash Injuries by County",
    legend.outside = TRUE
  )

library(tmap)
library(grid)

# Save your map without a title
map_co_crash_2010 <- tm_shape(county_map) +
  tm_polygons("TOTAL_INJURIES",
              palette = "Blues",
              style = "quantile",
              title = "Crash Injuries") +
  tm_layout(
    legend.outside = TRUE,
    title = NULL  # IMPORTANT: no title here
  )


##test
library(tmap)

map_co_crash_2010 <- tm_shape(county_map) +
  tm_polygons(
    fill = "TOTAL_INJURIES",                # use 'fill' for shading
    palette = "Blues",
    style = "quantile",
    fill.legend = tm_legend(title = "Crash Injuries")
  ) +
  tm_layout(
    legend.outside = TRUE,
    title = NULL
  )




# Create a plot with title ABOVE the map
grid.newpage()
pushViewport(viewport(layout = grid.layout(2, 1, heights = unit(c(1, 9), "null"))))

# Add title in row 1
grid.text("Colorado Crash Injuries by County", 
          vp = viewport(layout.pos.row = 1),
          gp = gpar(fontsize = 18, fontface = "bold"))

# Add map in row 2
print(map, vp = viewport(layout.pos.row = 2))


library(tmap)

tmap_mode("plot")  # static mode

tm_shape(county_map) +
  tm_polygons("TOTAL_INJURIES",
              palette = "Blues",
              style = "quantile",
              title = "Crash Injuries") +
  tm_layout(
    legend.outside = TRUE,
    outer.margins = c(0.12, 0.02, 0.02, 0.02)  # add top margin so title can float
  ) +
  tm_credits(
    "Colorado Crash Injuries by County", 
    position = c("center", "top"), 
    size = 1.5,
    fontface = "bold",
    col = "black"
  )

library(tmap)
library(grid)

tmap_mode("plot")  # static map

# Create your map WITHOUT a title
my_map <- tm_shape(county_map) +
  tm_polygons("TOTAL_INJURIES",
              palette = "Blues",
              style = "quantile",
              title = "Crash Injuries") +
  tm_layout(legend.outside = TRUE, title = NULL)

# Open a new plot device with space for title + map
grid.newpage()

# Make layout: 2 rows, title on top, map below
pushViewport(viewport(layout = grid.layout(2, 1, heights = unit(c(1, 10), "lines"))))

# Draw title in top row
grid.text("Colorado Crash Injuries by County", 
          vp = viewport(layout.pos.row = 1, layout.pos.col = 1), 
          gp = gpar(fontsize = 18, fontface = "bold"))

# Draw the map in the second row
print(my_map, vp = viewport(layout.pos.row = 2, layout.pos.col = 1))

library(tmap)
library(grid)

tmap_mode("plot")  # static plotting mode

# Create your map WITHOUT a title, but WITH north arrow & scale bar
my_map <- tm_shape(county_map) +
  tm_polygons("TOTAL_INJURIES",
              palette = "Blues",
              style = "quantile",
              title = "Crash Injuries") +
  tm_compass(position = c("right", "top")) +   # north arrow top-left
  tm_scalebar(position = c("right", "bottom"), size =5) +  # scale bar bottom-left
  tm_layout(legend.outside = TRUE)

pdf("plots/test.pdf", width = 8, height = 8)
print(my_map)
dev.off()

# Open a new plot device with space for title + map
grid.newpage()

# Create layout with 2 rows: title, then map
pushViewport(viewport(layout = grid.layout(2, 1, heights = unit(c(1, 10), "lines"))))

# Draw title in the top row
grid.text("Colorado Crash Injuries by County", 
          vp = viewport(layout.pos.row = 1, layout.pos.col = 1), 
          gp = gpar(fontsize = 18, fontface = "bold"))

# Draw the map with north arrow & scale bar in the second row
print(my_map, vp = viewport(layout.pos.row = 2, layout.pos.col = 1))