# dir.create("data")
# dir.create("figures")

library(tidyverse)
library(ggplot2)

# make figures not use scientific notation
options(scipen=999) 

### DEVELOPMENT OF ROAD NETWORK
vejnet <- read_csv2("data/vejnet_clean.csv")

# labeller for facet_wrap() below
region_names <- as_labeller(
  c(copenhagen_metropolitan_area = "Copenhagen Metropolitan Area",
  east_jutland = "East Jutland",
  west_jutland = "West Jutland")
)

vejnet %>% 
  filter(region == "copenhagen_metropolitan_area"|region == "east_jutland"|region == "west_jutland") %>% 
  ggplot(aes(x=year)) +
  facet_wrap(~ region, labeller = region_names) +
  geom_line(aes(y=highway, color="Highways")) + 
  geom_line(aes(y=expressway, color="Expressways")) + 
  geom_line(aes(y=other_roads, color="Other Roads")) +
  ggtitle("Figure 01 - Road network in DK in kilometers, by year") +
  theme(text = element_text(size = 12)) +
  theme_bw() +
  labs(
    y="Road length in km",
    x="Year",
    colour="Colour"
  )
ggsave(
  "FIG1_VEJNET.png",
  plot = get_last_plot(),
  path="figures/",
  scale = 1,
  width = 3840,
  height = 2160,
  units = "px",
  dpi = 320,
  limitsize = TRUE
)

### QUARTERLY RAIL
banebrug <- read_csv2("data/banebrug.csv")
# it reads banebrug$date as Date, not chr, great!

banebrug %>% 
  ggplot(aes(x=date)) +
  geom_line(aes(y=`S-tog`, color="S-train")) +
  geom_line(aes(y=east_of_storebaelt, color="East of Storebælt")) +
  geom_line(aes(y=west_of_storebaelt, color="West of Storebælt")) +
  geom_line(aes(y=LETBANE, color="Light rail")) +
  geom_line(aes(y=METRO, color="Metro")) +
  ggtitle("Figure 02 - Thousands of passengers on Danish rail network, quarterly") +
  theme(text = element_text(size = 12)) +
  theme_bw() +
  labs(
    x = "Year, in quarters",
    y = "Passengers in thousands",
    colour = "Type of rail"
  )
ggsave(
  "FIG2_PASSENGERS_QUARTERLY.png",
  plot = get_last_plot(),
  path="figures/",
  scale = 1,
  width = 3840,
  height = 2160,
  units = "px",
  dpi = 320,
  limitsize = TRUE
)

### YEARLY RAIL
banebrugYears <- read_csv2("data/banebrugYears.csv", na="..")

banebrugYears %>% 
  filter(YEAR>2005) %>% 
  ggplot(aes(x=YEAR)) +
  geom_line(aes(y=`S-tog`, color="S-tog")) +
  geom_line(aes(y=east_of_storebaelt, color="East of Storebælt")) +
  geom_line(aes(y=west_of_storebaelt, color="West of Storebælt")) +
  geom_line(aes(y=LETBANE, color="Letbane")) +
  geom_line(aes(y=METRO, color="Metro")) +
  ggtitle("Figure 03 - Thousands of passengers on Danish rail network, in years") +
  theme(text = element_text(size = 12)) +
  theme_bw() +
  labs(
    x = "Year",
    y = "Passengers in thousands",
    colour = "Type of rail"
  )
ggsave(
  "FIG3_PASSENGERS_YEARLY.png",
  plot = get_last_plot(),
  path="figures/",
  scale = 1,
  width = 3840,
  height = 2160,
  units = "px",
  dpi = 320,
  limitsize = TRUE
)

### COVID CASES
covidfigures <- read_csv("data/covidfigures.csv")
covidfigures$Date_reported <- as.Date(covidfigures$Date_reported) # to convert Date_reported from strings to Dates

## plot of COVID in DK, Sweden and Finland
covidfigures %>% 
  filter(Country=="Denmark"|Country=="Sweden"|Country=="Finland") %>% 
  filter(Date_reported<"2023-01-01") %>% 
  ggplot(aes(x=Date_reported)) +
  geom_line(aes(y=Cumulative_cases, color=Country)) +
  ggtitle("Figure 04 - Cumulative COVID-19 figures in Denmark, Finland and Sweden") +
  theme_bw() +
  labs(
    x="Year",
    y="Cumulative COVID-19 cases",
    color="Country"
  )
ggsave(
  "FIG4_CUMULATIVE_COVID_CASES.png",
  plot = get_last_plot(),
  path="figures/",
  scale = 1,
  width = 3840,
  height = 2160,
  units = "px",
  dpi = 320,
  limitsize = TRUE
)

### BANEBRUG COVID-19
covidDenmark <- covidfigures %>% 
  filter(Country=="Denmark") %>% 
  mutate(Cumulative_cases = Cumulative_cases/100)

ggplot() +
  geom_line(data=covidDenmark, aes(x=Date_reported, y=Cumulative_cases, color="Cumulative COVID-19 cases")) +
  geom_line(data=banebrug, aes(x=date, y=`S-tog`, color="Passengers on S-trains")) +
  geom_line(data=banebrug, aes(x=date, y=east_of_storebaelt, color="Passengers East of Storebælt")) +
  geom_line(data=banebrug, aes(x=date, y=west_of_storebaelt, color="Passengers West of Storebælt")) +
  geom_line(data=banebrug, aes(x=date, y=LETBANE, color="Passengers on Light rail")) +
  geom_line(data=banebrug, aes(x=date, y=METRO, color="Passengers on Metro")) +
  scale_x_date(
    limits = as.Date(c("2019-01-01", "2023-01-01"))) +
  ggtitle("Figure 05 - Thousands of passengers on rail network vs Hundreds of (cumulative) COVID-19 cases in Denmark") +
  theme(text = element_text(size = 12)) +
  theme_bw() +
  labs(
    x = "Year",
    y = "Passengers in thousands - COVID-19 cases in hundreds",
    colour = "Legend"
  )
ggsave(
  "FIG5_PASSENGERS_COVID.png",
  plot = get_last_plot(),
  path="figures/",
  scale = 1,
  width = 3840,
  height = 2160,
  units = "px",
  dpi = 320,
  limitsize = TRUE
)

### UNITED NATIONS ECONOMIC COMMISSION FOR EUROPE - "Passenger transport - urban rail ridership"
UNECE <- read_csv("data/UNECE_rail.csv")

# labeller for facet_wrap()
UNECE_labeller <- as_labeller(
  c("Copenhagen" = "Copenhagen Metro",
    "Helsinki" = "Helsinki Trams",
    "Stockholm" = "Stockholm Metro")
)

UNECE %>% 
  filter(
    City=="Copenhagen" & Type=="Metro" & Variable=="Pass" |
    City=="Helsinki" & Type=="Tram" & Variable=="Pass" |
    City=="Stockholm" & Type=="Metro" & Variable=="Pass") %>% 
  ggplot(aes(x=Year)) +
  facet_wrap(~ City, labeller = UNECE_labeller) +
  geom_line(aes(y=Value)) +
  ggtitle("Figure 06 - Public rail transport passengers in three cities by year") +
  theme(text = element_text(size = 12)) +
  theme_bw()
ggsave(
  "FIG6_RAIL_UNECE.png",
  plot = get_last_plot(),
  path="figures/",
  scale = 1,
  width = 3840,
  height = 2160,
  units = "px",
  dpi = 320,
  limitsize = TRUE
)

### BUS PÅSTIGERE (BOARDERS) - From passagertal.dk 
paastigere <- read_csv2("data/paastigere.csv")

paastigere %>% 
  filter(Selskab!="Total") %>% 
  ggplot(aes(x=År)) +
  geom_line(aes(y=`Bybusruter - Påstigere`, color=Selskab)) +
  ggtitle("Figure 07 - City bus passengers in Denmark by company, in thousands") +
  theme_bw() +
  labs(
    x="Year",
    y="Passengers on city buses, in thousands",
    color="Company"
  )
ggsave(
  "FIG7_CITYBUS_BOARDERS.png",
  plot = get_last_plot(),
  path="figures/",
  scale = 1,
  width = 3840,
  height = 2160,
  units = "px",
  dpi = 320,
  limitsize = TRUE
)
