library(nanoparquet)

# Load parts_daily data
parts_daily <- read_parquet(
  "SimulationInventoryManagement/data/parts_daily.parquet"
)
