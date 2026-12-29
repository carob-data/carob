carob_script <- function(path) {
  
  "
  Dataset for: Heritability for yield components in LBHT potato clones, 
  under warm conditions
  
  In anticipation of the effects of global warming on potato cultivation 
  in both tropical and subtropical environments. Since 2004, efforts have 
  turned to the development of a new group in Population B with improved 
  adaptation to warm environments, resistance to late blight and virus, 
  mid-season maturity (90 day growing period under short day length 
  conditions), adaptation to mid elevations, low glycoalkaloids content, 
  along with economically important traits such as high tuber yield, 
  quality for table and industry, denominated LBHT (late blight, heat 
  tolerance). In this context, in order to determine the narrow-sense 
  heritability for yield components in the LBHT population, 32 clones 
  were crossed at the Huancayo station in Peru in 2012 under greenhouse 
  conditions using the North Carolina II mating design. The design was 
  comprised of 4 sets, with 4 female and 4 male progenitors producing 
  16 full-sib progenies per set, for a total of 64 full-sib families. 
  Tuber families of each progeny were generated in 2013 for evaluation 
  under field conditions. And during 2014-2015, the progenies were 
  evaluated under field conditions, in three contrasting environments 
  in Peru: San Ramon, La Molina, and Majes, where average temperatures 
  at night were between 15.9 to 22.6 degC, and during the day fluctuated 
  between 22.9 to 27.5 degC. The randomized complete block (RCB) design 
  was used, with 4 sets and 3 replications of 50 genotypes per progeny.
  "
  
issues <- "
	In 50 plots fewer than 50 tubers were planted (26 to 49, column ntp), but yield was computed with the same plot area (13.5 m2). In these plots yield_adj is for a plot with 50 plants.
"

notes <- "
	yield and yield_marketable are the observed yields (TTYNA, MTYNA).
	yield_adj is the source's yield_fresh, that is weight per harvested plant x 37,037 plants/ha (TTYA).
	NOT PROCESSED: marketable yield adjusted for missing plants (MTYA).
"

  uri <- "doi:10.21223/P3_EKOYZ1"
  group <- "varieties_potato"
  
  ff <- carobiner::get_data(uri, path, group)
  
  meta <- carobiner::get_metadata(uri, path, group, major = 2, minor = 1,
    data_organization = "CIP",
    publication = NA,
    project = NA,
    design = "RCBD",
    data_type = "experiment",
    treatment_vars = "variety",
    response_vars = "yield",
    notes = NA,
    carob_contributor = "Maryam Yahya",
    carob_LLM = "Claude Opus 5.6",
    carob_date = "2026-09-15",
    carob_completion = 80,
    carob_effort = 3.5
  )
  
  ## Source files (processed data)
  f3 <- ff[basename(ff) == "PTYield072014_CIPSRM_exp2_processed.xlsx"]
  f5 <- ff[basename(ff) == "PTYield102015_CIPHQ_exp9_processed.xlsx"]
  f7 <- ff[basename(ff) == "PTYield112014_MAJ_exp1_processed.xlsx"]
  
  ## Read processed data
  r3 <- carobiner::read.excel(f3)
  r5 <- carobiner::read.excel(f5)
  r7 <- carobiner::read.excel(f7)
  
  ## Add location identifiers
  r3$location <- "San Ramon"
  r5$location <- "La Molina"
  r7$location <- "Majes"
  
  ## Combine the three trials
  r <- carobiner::bindr(r3, r5, r7)
  
  ## Create final standardized data.frame
  d <- data.frame(
    trial_id = paste("EKOYZ1_", r$location),
    plot_id = as.character(r$plot),
    rep = as.integer(r$rep),
    variety = r$variety,
    variety_pedigree = paste(r$female, "x", r$male),
    location = r$locality,
    adm1 = r$admin1,
    adm2 = r$admin2,
    adm3 = r$admin3,
    country = "Peru",
    crop = "potato",
    on_farm = FALSE,
    is_survey = FALSE,
    irrigated = NA,
    yield_part = "tubers",
    ## observed yields, t/ha
    yield = r$ttyna * 1000,
    yield_marketable = r$mtyna * 1000,
    ## yield_fresh = TTYA (total tuber yield adjusted for missing plants), t/ha
    yield_adj = r$yield_fresh * 1000,
    ## all plots are 13.5 m2 (10 * ttwp / ttyna)
    seed_density = r$ntp * 10000 / 13.5,
    ## the source uses nph / 50 to adjust the yield, so all plants of the plot were harvested
    plants_lost = 100 * (1 - r$nph / r$ntp),
    yield_moisture = NA,
    yield_isfresh = TRUE,
    latitude = as.numeric(r$latitude),
    longitude = as.numeric(r$longitude),
    elevation = as.numeric(r$elevation),
    geo_from_source = TRUE,
    planting_date = as.character(as.Date(r$planting_date)),
    harvest_date = as.character(as.Date(r$harvest_date)),

# not clear what this really is, as it was after harvest in La Molina. How measured??
    maturity_date = as.character(as.Date(as.POSIXct(r$maturity_date, origin = "1970-01-01"))),
    N_fertilizer = NA,
    P_fertilizer = NA,
    K_fertilizer = NA,
    soil_texture = tolower(r$soil_texture)
  )
  
  carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
