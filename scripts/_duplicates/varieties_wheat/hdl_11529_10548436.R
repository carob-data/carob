# R script for "carob"

## REJECTED
# Duplicate of hdl:11529/10548435, which is kept. The archive of this dataset (9th Harvest Plus Advanced Nursery) has the data files of the 8th Harvest Plus Advanced Nursery.
# The raw data files are identical, and so are all records and long records. Reconsider if the publisher adds the right files.

carob_script <- function(path) {
  
"The Harvest Plus Advanced Nursery (HPAN) contains spring bread wheat (Triticum aestivum) germplasm adapted to ME1 (Optimally Irrigated, low rainfall environment) and ME5 (Warmer area environment) environments. It has 100-200 entries with a single replication, white grain color and distributed to more than 35 locations. (2017)"

  uri <- "hdl:11529/10548436"
  group <- "varieties_wheat"
  ff <- carobiner::get_data(uri, path, group)
  
  meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
    data_organization = "CIMMYT",
    publication= NA,
    project="Harvest Plus Advanced Nursery",
    data_type= "experiment",
    response_vars = "yield",
    treatment_vars = "variety_code",
    carob_contributor= "Fredy Chimire",
    carob_effort = NA,
    carob_date="2024-11-01"
  )
  
  proc_wheat <- carobiner::get_function("proc_wheat", path, group)
  d <- proc_wheat(ff)
  
    carobiner::write_files(path, meta, d$wide, d$long)
}
