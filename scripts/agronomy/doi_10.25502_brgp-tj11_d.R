# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Seed yam (Dioscorea rotundata Poir.) production from whole tubers versus minisetts

An experiment was conducted to investigate the effects of using whole tubers versus minisetts to produce seed yams. Six treatments were combinations of whole tubers and minisetts and three tuber-size classes of 30 – 59 g, 60 - 89 g, and 90 – 120 g (referred to as 45 g, 75 g, and 105 g, respectively). The eExperiment was conducted as a Randomized Complete Block Design with three replications.
"

notes <- "
	Six treatments combine whole tubers vs minisetts with three tuber-size classes.
	Mapped Day50_perc_Sprout to emergence_days, ANTHRAC to disease = anthracnose / disease_severity, and INSECT (1-5 score) to pest_species = insect / pest_severity.
	Missing: harvest_date, yield_moisture, and fertilizer rates (not reported in source file).
"

	uri <- "doi:10.25502/brgp-tj11/d"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)


	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "seed_treatment",
		response_vars = "yield", 
		carob_contributor = "Cedric Ngakou",
		carob_date = "2026-08-24",
		carob_completion = 100,	
		carob_effort = 2
	)
	

	f1 <- ff[basename(ff) == "cut-vs-whole-trial-yiifswa_abj_data.csv"]

	r1 <- read.csv(f1)

#### process
	
	d <- data.frame(
	  plot_id = as.character(r1$Plot),
	  rep = r1$Rep,
	  location = r1$Loc,
	  planting_date = as.character(r1$YearFull),
	  #seed_size = r1$Size,
	  seed_treatment = paste(r1$SettType,r1$Size, sep = "-"),
	  emergence_days = r1$Day50_perc_Sprout, # days to 50% sprouting
	  yield = r1$tha*1000,
	  LAI = r1$LAI,
	  virus_severity = as.character(r1$VIRUS),
	  disease = "anthracnose",
	  disease_severity = as.character(r1$ANTHRAC),
	  root_infection = r1$C_ROOT,
	  #crack_severity = r1$CRACK,
	  pest_species = "insect",
	  pest_severity = as.character(r1$INSECT),
	  severity_scale = "1-5",
	  crop = "yam",
	  country = "Nigeria",
	  trial_id = paste(r1$Loc, r1$YearFull, sep = "_")
	)
	
	
	d$is_survey <- FALSE
	d$on_farm <- FALSE
	d$yield_isfresh <- TRUE
	d$yield_part <- "tubers"
	d$geo_from_source <- FALSE
	d$latitude <- 9.0547
	d$longitude <- 7.4917
	d$geo_source <- "Google Maps" 
	d$irrigated <- NA

	carobiner::write_files(path, meta, d, notes=notes)
}

