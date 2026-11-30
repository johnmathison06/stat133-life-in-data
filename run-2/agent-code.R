# executeCode: List sheets
library(readxl)
excel_sheets('data/New_ZEV_Sales_Last_updated_07-17-2026_ada.xlsx')

# executeCode: Read County sheet and preview
library(readxl)
county_df <- read_excel('data/New_ZEV_Sales_Last_updated_07-17-2026_ada.xlsx', sheet = 'County')
# Show column names and first few rows
print(colnames(county_df))
head(county_df)

# executeCode: List distinct fuel types for 2026
library(dplyr)
# distinct fuel types for 2026
county_df %>% filter(`Data Year` == 2026) %>% distinct(FUEL_TYPE) %>% arrange(FUEL_TYPE) %>% pull()

# executeCode: Preview 2026 rows
library(dplyr)
# preview rows for 2026
county_df %>% filter(`Data Year` == 2026) %>% slice_head(n = 20) %>% select(`Data Year`, Quarter, COUNTY, FUEL_TYPE, `Number of Vehicles`) %>% head()

# executeCode: list sheets again
excel_sheets('data/New_ZEV_Sales_Last_updated_07-17-2026_ada.xlsx')

# executeCode: Read ZIP sheet preview
library(readxl)
zip_df <- read_excel('data/New_ZEV_Sales_Last_updated_07-17-2026_ada.xlsx', sheet = 'ZIP')
print(colnames(zip_df))
head(zip_df)

# executeCode: Compute total and by fuel type for 2026
library(dplyr)
# Ensure numeric column name correct: 'Number of Vehicles'
# Sum total ZEV sales for 2026 across all counties
total_2026 <- county_df %>% filter(`Data Year` == 2026) %>% summarise(total = sum(`Number of Vehicles`, na.rm = TRUE)) %>% pull(total)
# Breakdown by fuel type
by_fuel <- county_df %>% filter(`Data Year` == 2026) %>% group_by(FUEL_TYPE) %>% summarise(sold = sum(`Number of Vehicles`, na.rm = TRUE))
list(total = total_2026, by_fuel = by_fuel)

# executeCode: Read Readme sheet
library(readxl)
readme_df <- read_excel('data/New_ZEV_Sales_Last_updated_07-17-2026_ada.xlsx', sheet = 'Readme')
print(readme_df)
