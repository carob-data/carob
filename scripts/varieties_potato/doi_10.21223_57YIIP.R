# R script for "carob"
# license: GPL (>=3)

## ISSUES
# Coordinates are given with low precision in the Minimal sheet .

carob_script <- function(path) {
  
  "
Dataset for: Evaluation of Potato Clones for Performance in Burundi, 2005

An evaluation of 24 potato clones was carried out in the cities of Mugerero , Burundi, in 2005. The study utilized a Completely Randomized Block Design to assess the clones' performance under local conditions.
"
  
  uri <- "doi:10.21223/57YIIP"
  group <- "varieties_potato"
  ff <- carobiner::get_data(uri, path, group)
  
  meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
    data_organization = "CIP",
    publication = NA,
    project = NA,
    design = "RCBD",
    data_type = "experiment",
    treatment_vars = "variety",
    response_vars = "yield;yield_marketable",
    notes = NA,
    carob_contributor = "Maryam Yahya",
    carob_date = "2026-11-30",
    carob_completion = 80,
    carob_effort = 2.0
  )
  f1 <- ff[basename(ff) == "PTYL200507_MUG.xls"]
  f2 <- ff[basename(ff) == "02_Material_list.xlsx"]
  
  r1 <- carobiner::read.excel(f1, sheet = "Fieldbook")
  r2 <- carobiner::read.excel(f2)
  r3 <- carobiner::read.excel(f1, sheet = "Minimal")
  m <- as.list(setNames(r3$Value, r3$Factor))
  r1$INSTN <- trimws(r1$INSTN)
  variety_lookup <- setNames(r2$`Clone or variety name`, trimws(r2$`Institutional number`))
  vname <- variety_lookup[r1$INSTN]
  vname[vname == "REICHE"] <- "Reiche"
  
  d <- data.frame(
    trial_id = "57YIIP",
    plot_id = as.character(r1$PLOT),
    rep = as.integer(r1$REP),
    variety_code = r1$INSTN,
    variety = ifelse(is.na(vname), r1$INSTN, vname),
    country = m$Country,
    adm1 = m$Admin1,
    adm2 = m$Admin2,
    location = m$Locality,
    longitude = as.numeric(m$Longitude),
    latitude = as.numeric(m$Latitude),
    geo_from_source = TRUE,
    elevation = as.numeric(m$Elevation),
    planting_date = as.character(as.Date(m$`Begin date`)),
    harvest_date = as.character(as.Date(m$`End date`)),
    crop = "potato",
    on_farm = NA,
    is_survey = FALSE,
    irrigated = NA,
    yield = r1$TTYNA * 1000,
    yield_marketable = r1$MTYNA * 1000,
    yield_part = "tubers",
    yield_moisture = 100 - r1$AVDM,
    yield_isfresh = TRUE,
    N_fertilizer = NA,
    P_fertilizer = NA,
    K_fertilizer = NA
  )
  
  carobiner::write_files(path, meta, d)
}