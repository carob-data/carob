# R script for "carob"


carob_script <- function(path) {
  
"In the 2020-2021 season, three clones with high levels of resistance to late blight were evaluated in adaptation and efficiency tests for tuber yield, dry matter content, frying and baking quality throughout Peru in six locations, compared Two varieties planted by farmers and very well accepted by end consumers, Canchan and Unica, are currently also used for frying in sticks, but without stability in all crops due to the genotype x environment interaction. The randomized complete block design was used with three replications of 150 plants, the fertilization dose was 200-220-180 Kg of NPK, using potassium sulfate as a source of potassium to improve frying quality. At harvest, samples were taken to determine the dry matter, reducing sugar content, traditional and blanched fixture color, and baking quality. The clone was equal to or superior to the check for the yield of tubers, it presented good quality of frying color in all localities compared to the control varieties that did not present good quality of frying color in all localities, It is expected to complete all the documents requested by the Peruvian Seed Authority (SENASA) to be registered as a new potato variety with resistance to late blight and quality for frying and/or baking. These experiments correspond to the second year"

notes <- "
	The fertilizer rate (200-220-180 NPK) is taken as N, P2O5 and K2O, as for the same rate in the trials of the year before (doi:10.21223/JKNWBC and doi:10.21223/XPF4C8).
	duplicate_of: the 36 records of Canchan and Unica are also in doi:10.21223/WCLRKI, as checks for another variety. CIP395123.6 is only here.
"
  
  uri <- "doi:10.21223/L9WDYD"
  group <- "varieties_potato"
  ff  <- carobiner::get_data(uri, path, group)
  
  meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
      data_organization = "CIP;PATAZ",
      publication = NA,
      related_to = "overlaps:doi_10.21223_WCLRKI",
      project = NA,
      data_type = "experiment",
      treatment_vars = "variety",
      response_vars = "yield;yield_marketable", 
      carob_contributor = "Henry Juarez",
      carob_effort = NA,
      carob_date = "2024-09-13",
      notes = NA
  )

  f <- ff[grep("Combinado", basename(ff))]
  
  r <- carobiner::read.excel(f[1], sheet="COMBINADO 2020-2021") 
  
  colnames(r) <- r[9,]
  r <- r[-c(1:9), -c(20:38)]
  colnames(r)[20] <- "Locations"
  
# use standard name "d"  
  d <- data.frame(
      rep = as.integer(r$Rep),
      variety = r$Clone,
      yield = as.numeric(r$TTYNA) * 1000, # total
      yield_marketable = as.numeric(r$MTYNA) * 1000,
      AUDPC = as.numeric(r$AUDPC) / 100,
      country = "Peru",
      location = r$Locations,
      trial_id = gsub("\\.xlsx$", "", basename(f[1]))
  )

  ## bottom rows with other info
  d <- d[!is.na(d$yield),]
   
  
  d$on_farm <- TRUE
  d$is_survey <- FALSE
  d$irrigated <- FALSE
  d$crop <- "potato"
  d$pathogen <- "Phytophthora infestans"
  d$yield_part <- "tubers"
  d$geo_from_source = FALSE
  d$N_fertilizer = 200
  d$P_fertilizer = 220 / 2.29
  d$K_fertilizer = 180 / 1.2051
  

  # coordinates and dates of the same six trials in GQUPBQ; the names of the files here have the same months
  geo <- data.frame(
      location = c("Uñigan", "Licame", "Yanac", "Chinchao", "Jauja", "Majes"),
      latitude = c(-6.5516594, -7.7667731, -7.8154676, -9.6146422, -11.7751615, -16.3242988),
      longitude = c(-78.3891572, -77.834892, -78.0487063, -76.1287916, -75.5000068, -72.2878298),
      planting_date = c("2020-11-05", "2020-11-18", "2020-11-23", "2020-11-07", "2020-11-20", "2021-02-17"),
      harvest_date = c("2021-05-10", "2021-05-08", "2021-05-10", "2021-04-14", "2021-05-12", "2021-06-17")
  )
  
  d <- merge(d, geo, by = "location", all.x=TRUE)

  # the check varieties are also in WCLRKI; found by location, replicate and yield
  d$duplicate_of <- ifelse(d$variety %in% c("Canchan", "Unica"), "doi_10.21223_WCLRKI", NA)
  # keep these records when compiling, because the experiment has no other checks
  d$duplicate_keep <- ifelse(is.na(d$duplicate_of), NA, TRUE)

  carobiner::write_files(path = path, metadata = meta, wide=d, notes=notes) 
}

