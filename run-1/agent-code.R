# executeCode: Inspect sheets and County sheet
library(tidyverse)
library(readxl)
f <- "data/New_ZEV_Sales_Last_updated_07-17-2026_ada.xlsx"
sheet_names <- excel_sheets(f)
sheet_names
county <- read_excel(f, sheet = "County")
glimpse(county)

# executeCode: Read the Readme sheet (errored: everywhere() does not exist)
read_excel(f, sheet = "Readme") |>
  transmute(across(everywhere(), ~as.character(.x))) |>
  slice(1:min(60, n()))

# executeCode: Fuel types and year/quarter coverage
county |> count(FUEL_TYPE)
county |>
  group_by(`Data Year`, Quarter) |>
  summarise(n = n(), veh = sum(`Number of Vehicles`), .groups = "drop") |>
  filter(`Data Year` >= 2024)

# executeCode: Dump the Readme sheet
rm <- read_excel(f, sheet = "Readme", col_names = FALSE)
dim(rm)
rm |> mutate(across(everything(), ~as.character(.x))) |> as.data.frame() |> head(80)

# executeCode: Inspect ZIP sheet (second line errored: must be size 1, not 2)
zip <- read_excel(f, sheet = "ZIP")
glimpse(zip)
zip |> summarise(across(everything(), ~c(min=.x[1], max=.x[n()])))

# executeCode: 2026 ZEV totals by fuel type and makes
county |> filter(`Data Year` == 2026) |>
  group_by(FUEL_TYPE) |>
  summarise(veh = sum(`Number of Vehicles`, na.rm = TRUE),
            n_rows = n(), na_rows = sum(is.na(`Number of Vehicles`)),
            min = min(`Number of Vehicles`, na.rm=TRUE), max = max(`Number of Vehicles`, na.rm=TRUE),
            .groups = "drop")
county |> filter(`Data Year` == 2026) |> distinct(MAKE) |> arrange(MAKE)

# (bash: List internal sheets in xlsx; bash: Look for other project files;
#  read: ~/Downloads/Project6-john_mathison/project.qmd -- DECLINED by user)

# executeCode: Check county coverage and subtotal rows
c26 <- county |> filter(`Data Year` == 2026)
c26 |> count(COUNTY) |> arrange(desc(n))
# subtotal-style rows?
county |> distinct(COUNTY) |> filter(grepl("total|state|calif|unknown|n/a", toupper(COUNTY)))
# duplicate key rows (possible subtotals)
c26 |> count(`Data Year`, Quarter, COUNTY, FUEL_TYPE, MAKE, MODEL) |> filter(n > 1)

# executeCode: Quarterly table and ZIP cross-check (errored: no package janitor)
county |> filter(`Data Year` == 2026) |>
  pivot_wider(names_from = FUEL_TYPE, values_from = `Number of Vehicles`, values_fn = sum, values_fill = 0) |>
  janitor::adorn_totals(where = c("row","col"))

# executeCode: 2026 ZEV by quarter and fuel type
county |> filter(`Data Year` == 2026) |>
  group_by(Quarter, FUEL_TYPE) |>
  summarise(veh = sum(`Number of Vehicles`), .groups = "drop") |>
  pivot_wider(names_from = FUEL_TYPE, values_from = veh, values_fill = 0) |>
  mutate(total = Electric + Hydrogen + PHEV)

# executeCode: ZIP sheet 2026 totals for cross-check
zip |> filter(Data_Year == 2026) |>
  group_by(Quarter, FUEL_TYPE) |>
  summarise(veh = sum(`Number of Vehicles`), .groups = "drop") |>
  pivot_wider(names_from = FUEL_TYPE, values_from = veh, values_fill = 0) |>
  mutate(total = Electric + Hydrogen + PHEV)

# (bash: Check sheet structure and used range)

# executeCode: County coverage and model list for 2026
c26 <- county |> filter(`Data Year` == 2026)
c26 |> distinct(COUNTY) |> summarise(n_distinct_counties = n())
c26 |> distinct(COUNTY) |> slice(1:58) |> arrange(COUNTY)
c26 |> distinct(FUEL_TYPE, MAKE, MODEL) |> arrange(MAKE, MODEL) |> print(n = 200)

# executeCode: Quantify van/medium-duty models in 2026
tot <- c26 |> summarise(all = sum(`Number of Vehicles`)) |> pull(all)
# models that are vans / medium-duty rather than light-duty
md <- c26 |> filter(MODEL %in% c("BrightDrop 400","BrightDrop 600","eSprinter","ProMaster EV","E-Transit","Commercial Van 500"))
md |> group_by(MAKE, MODEL) |> summarise(veh = sum(`Number of Vehicles`), .groups="drop") |>
  mutate(pct_of_2026_zev = round(100*veh/tot, 2))
md |> summarise(md_veh = sum(`Number of Vehicles`))

# executeCode: Final Q1 answer plus year-over-year context
ans1 <- county |>
  filter(`Data Year` == 2026) |>
  group_by(FUEL_TYPE) |>
  summarise(`New ZEVs` = sum(`Number of Vehicles`), .groups = "drop") |>
  mutate(`Share of ZEV` = round(100*`New ZEVs`/sum(`New ZEVs`), 1))
ans1 |> add_row(`FUEL_TYPE` = "Total", `New ZEVs` = sum(ans1$`New ZEVs`), `Share of ZEV` = 100)
# context: same two quarters in prior years
county |>
  filter(`Data Year` %in% 2023:2026, Quarter <= 2) |>
  group_by(`Data Year`) |>
  summarise(H1_zev = sum(`Number of Vehicles`), .groups = "drop")

# (bash: Check for project memory/instruction files in run-1)

# executeCode: Confirm no non-ZEV fuel types; BEV+FCEV subtotal
# Fuel types present anywhere in the workbook (is there a non-ZEV denominator?)
bind_rows(county |> transmute(src="County", ft=FUEL_TYPE),
          zip    |> transmute(src="ZIP",    ft=FUEL_TYPE)) |>
  count(src, ft)
# ZEV excluding PHEV (strict battery/FCEV)
c26 |> filter(FUEL_TYPE != "PHEV") |> summarise(bev_fcev = sum(`Number of Vehicles`))
