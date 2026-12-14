# Final Assignment

# load in libraries 
library(tidyverse)
library(janitor)
library(readxl)
library(ggplot2)
library(dplyr)
library(ggrepel)
library(sf)

# load in pawnshop licenses issued by the NYC DCWP
pawnshops <- read_csv("data/Issued_Licenses_20261130.csv")

# changing column names to lowercase
pawnshops <- pawnshops %>% 
  clean_names

# output column names
colnames(pawnshops)

# keep selected columns and active licenses
pawnshops_clean <- pawnshops %>% 
  filter(license_status == "Active") %>% 
  select(
    license_number,
    business_name,
    business_category,
    license_status,
    zip_code,
    borough,
    council_district,
    bbl,
    nta,
    census_block_2010,
    census_tract_2010,
    latitude,
    longitude
    )

# remove rows missing longitude and latitude
pawnshops_clean <- pawnshops_clean %>%
  filter(!is.na(latitude), !is.na(longitude))

# export clean dataset
write_csv(pawnshops_clean, "data/pawnshops_clean.csv")

# loading in the ACS 2024 econ and soc data
econ_file <- "data/Econ_2024ACS5YR_NTA.xlsx"
soc_file <- "data/Soc_2024ACS5YR_NTA.xlsx"

econ <- read_excel(econ_file)
soc <- read_excel

# check dataset structure
glimpse(econ)
glimpse(soc)

# view column names
names(econ)
names(soc)

# inspect income, employment, and poverty fields
econ %>%
  select(
    GeoID, GeogName, Borough,
    starts_with("MdHHInc"),
    starts_with("CvLF"),
    starts_with("CvEm"),
    starts_with("UEm"),
    starts_with("PopPv"),
    starts_with("PBwPv")
  ) %>%
  glimpse()

# prepare nta socioeconomic indicators
econ_clean <- econ %>%
  transmute(
    GeoID,
    GeogName,
    Borough,
    median_income = readr::parse_number(MdHHIncE),
    income_moe = MdHHIncM,
    unemployment_rate = (UEmE / CvLF1E) * 100,
    poverty_rate = PBwPvP
  )

# check the cleaned data
glimpse(econ_clean)

# save the cleaned dataset
write_csv(econ_clean, "data//nta_economic_indicators.csv")

# prepare nta social indicators
social_clean <- soc %>%
  transmute(
    GeoID,
    GeogName,
    Borough,
    total_population = Pop_4E,
    foreign_born = Fb1E,
    population_25_plus = EA_P25plE,
    less_than_high_school = EA_LTHSGrE,
    bachelors_or_higher = EA_BchDHE
  )

# save the cleaned dataset
write_csv(social_clean, "data/nta_social_indicators.csv")

# combine economic and social indicators
nta_data <- econ_clean %>%
  left_join(
    social_clean %>% select(-GeogName, -Borough),
    by = "GeoID"
  )

# calculate neighborhood percentages
nta_data <- nta_data %>%
  mutate(
    foreign_born_pct = (foreign_born / total_population) * 100,
    less_than_high_school_pct =
      (less_than_high_school / population_25_plus) * 100,
    bachelors_or_higher_pct =
      (bachelors_or_higher / population_25_plus) * 100
  )

# save combined dataset
write_csv(nta_data, "data/nta_socioeconomic_data.csv")

# check percentage ranges
summary(nta_data %>%
          select(
            foreign_born_pct,
            less_than_high_school_pct,
            bachelors_or_higher_pct
          ))

# check for duplicate NTAs
nta_data %>%
  count(GeoID) %>%
  filter(n > 1)

# check percentage ranges
summary(nta_data %>%
          select(foreign_born_pct,
                 less_than_high_school_pct,
                 bachelors_or_higher_pct))

# loading in joined dataset from QGIS
nta_afs <- read_csv("data/nta_afs_socioeconomic.csv")

# renaming variables
nta_analysis <- nta_afs %>%
  select(
    ntaname,
    boroname,
    AFS_COUNT,
    AFS_SQMI,
    median_income = nta_socioeconomic_data_median_income,
    unemployment_rate = nta_socioeconomic_data_unemployment_rate,
    poverty_rate = nta_socioeconomic_data_poverty_rate,
    total_population = nta_socioeconomic_data_total_population
  )

nta_analysis %>%
  summarise(
    total_ntas = n(),
    zero_population = sum(total_population == 0, na.rm = TRUE),
    missing_income = sum(is.na(median_income)),
    missing_poverty = sum(is.na(poverty_rate))
  )

nta_analysis_populated <- nta_analysis %>%
  filter(total_population > 0)

nrow(nta_analysis_populated)

###################################
#  MHI AND AFS DENSITY ANALYSIS   #


# Pearson correlation — all NYC NTAs
income_cor_all <- cor.test(
  nta_analysis_populated$median_income,
  nta_analysis_populated$AFS_SQMI,
  method = "pearson"
)

# Pearson correlation — excluding Manhattan
income_no_manhattan <- nta_analysis_populated %>%
  filter(boroname != "Manhattan")

income_cor_no_manhattan <- cor.test(
  income_no_manhattan$median_income,
  income_no_manhattan$AFS_SQMI,
  method = "pearson"
)

# Compare results
data.frame(
  Sample = c("All NYC NTAs", "Excluding Manhattan"),
  N = c(nrow(nta_analysis_populated), nrow(income_no_manhattan)),
  Pearson_r = c(
    unname(income_cor_all$estimate),
    unname(income_cor_no_manhattan$estimate)
  ),
  P_value = c(
    income_cor_all$p.value,
    income_cor_no_manhattan$p.value
  )
)

##################################################
#   FOREIGN BORN POP AND AFS DENSITY ANALYSIS    #

# Pearson correlation — all NYC NTAs
cor_all <- cor.test(
  nta_analysis_populated$nta_socioeconomic_data_foreign_born_pct,
  nta_analysis_populated$AFS_SQMI,
  method = "pearson"
)

# Pearson correlation — excluding Manhattan
nta_no_manhattan <- nta_analysis_populated %>%
  filter(boroname != "Manhattan")

cor_no_manhattan <- cor.test(
  nta_no_manhattan$nta_socioeconomic_data_foreign_born_pct,
  nta_no_manhattan$AFS_SQMI,
  method = "pearson"
)

# compare results
r_all <- unname(cor_all$estimate)
r_no_manhattan <- unname(cor_no_manhattan$estimate)

data.frame(
  Sample = c("All NYC NTAs", "Excluding Manhattan"),
  N = c(nrow(nta_analysis_populated), nrow(nta_no_manhattan)),
  Pearson_r = c(r_all, r_no_manhattan),
  P_value = c(cor_all$p.value, cor_no_manhattan$p.value)
)

# calculate absolute and percentage increase
r_increase <- r_no_manhattan - r_all
percentage_increase <- (r_increase / abs(r_all)) * 100

r_increase
percentage_increase

####################################################
#.  FOREIGN BORN % AND AFS DENSITY SCATTERPLOT    #
###################################################

# removing observations with missing values
plot_data <- nta_analysis_populated %>%
  filter(
    !is.na(nta_socioeconomic_data_foreign_born_pct),
    !is.na(AFS_SQMI)
  )

afs_foreign_born_scatterplot <- ggplot(
  plot_data,
  aes(x = nta_socioeconomic_data_foreign_born_pct, y = AFS_SQMI)
) +
  
  # neighborhood points
  geom_point(
    color = "#E5A04B",
    size = 2.5,
    alpha = 0.8
  ) +
  
  # linear trend line
  geom_smooth(
    method = "lm",
    se = FALSE,
    color = "#C6533C",
    linewidth = 1.1
  ) +
  
  # Graph styling
  labs(
    x = NULL,
    y = NULL
  ) +
  
  theme_minimal() +
  
  theme(
    plot.background = element_rect(
      fill = "#323434",
      color = NA
    ),
    panel.background = element_rect(
      fill = "#323434",
      color = NA
    ),
    panel.grid.major = element_line(
      color = "#555959",
      linewidth = 0.4
    ),
    panel.grid.minor = element_blank(),
    axis.text = element_text(
      color = "#F2F0E9",
      size = 10
    ),
    axis.title = element_blank(),
    plot.title = element_blank(),
    plot.subtitle = element_blank(),
    plot.caption = element_blank(),
    plot.margin = margin(20, 25, 20, 20)
  )

# display graph
afs_foreign_born_scatterplot

# save image
ggsave(
  "AFS_foreign_born_scatterplot.png",
  plot = afs_foreign_born_scatterplot,
  width = 10,
  height = 7,
  dpi = 300,
  bg = "#323434"
)


# preparing table for datawrapper #
top_10_afs <- nta_analysis_populated %>%
  arrange(desc(AFS_SQMI)) %>%
  slice_head(n = 10) %>%
  select(
    Neighborhood = ntaname,
    Borough = boroname,
    AFS_Providers_per_Sq_Mile = AFS_SQMI,
    Foreign_Born_Population_Pct = nta_socioeconomic_data_foreign_born_pct
  )

top_10_afs

# aggregate afs counts and population by borough
borough_afs <- nta_analysis_populated %>%
  group_by(boroname) %>%
  summarise(
    AFS_COUNT = sum(AFS_COUNT, na.rm = TRUE),
    total_population = sum(total_population, na.rm = TRUE)
  ) %>%
  mutate(
    AFS_PER_100K = (AFS_COUNT / total_population) * 100000
  ) %>%
  arrange(desc(AFS_PER_100K))

borough_afs

# bar chart: afs providers by borough #

borough_chart <- ggplot(
  borough_afs,
  aes(
    x = reorder(boroname, AFS_PER_100K),
    y = AFS_PER_100K
  )
) +
  
  # borough bars
  geom_col(
    fill = "#E5A04B",
    width = 0.65
  ) +
  
  # value labels
  geom_text(
    aes(label = sprintf("%.2f", AFS_PER_100K)),
    hjust = -0.3,
    color = "#F2F0E9",
    size = 3.5
  ) +
  
  # horizontal bars
  coord_flip() +
  
  # chart labels
  labs(
    title = "Brooklyn and Queens Have the Highest Rates of AFS Providers",
    subtitle = "AFS providers per 100,000 residents, by borough",
    x = NULL,
    y = NULL
  ) +
  
  # graph styling
  theme_minimal() +
  
  theme(
    plot.background = element_rect(
      fill = "#323434",
      color = NA
    ),
    panel.background = element_rect(
      fill = "#323434",
      color = NA
    ),
    panel.grid.major = element_line(
      color = "#555959",
      linewidth = 0.4
    ),
    panel.grid.minor = element_blank(),
    axis.text = element_text(
      color = "#F2F0E9",
      size = 10
    ),
    axis.title = element_blank(),
    plot.title = element_text(
      color = "#F2F0E9",
      face = "bold",
      size = 13
    ),
    plot.subtitle = element_text(
      color = "#F2F0E9",
      size = 10
    ),
    plot.caption = element_blank(),
    plot.margin = margin(20, 35, 20, 20)
  ) +
  
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.18))
  )

borough_chart

