# Final Assignment

# load in libraries 
library(tidyverse)
library(janitor)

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
