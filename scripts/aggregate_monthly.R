library(tidyverse)
library(nanoparquet)

parts_daily <- read_parquet(
  "~/Documents/Projects/SimulationInventoryManagement/data/parts_daily.parquet"
)

parts_monthly <-
  parts_daily |>
  group_by(Part, Control_Period, Control_Year) %>%
  summarise(Demand = sum(Demand), Lines = sum(Lines))

write_parquet(
  parts_monthly,
  "~/Documents/Projects/SimulationInventoryManagement/data/parts_monthly.parquet"
)
