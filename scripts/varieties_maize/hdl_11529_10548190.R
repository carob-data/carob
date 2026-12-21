# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Replication Data for: Nonlinear heat effects on African maize as evidenced by historical yield trials

This dataset provides supplementary files for the trials and sites described in the 2011 paper in https://www.nature.com/nclimate/ available at https://dx.doi.org/10.1038/NCLIMATE1043
"

issues <- "
	118 records have yrcode earlier than PlantingDate year (sites 736, 905, 961); harvest_date set to NA.
	Five ASI values exceed 30 days (up to 33.5) under stress; consistent with DaysToSilk - AnthesisDate, kept as reported.
"

notes <- "
	Corrected wrong-country source coordinates for Alupe (KE), Maseru (LS), and Lambo Estate (TZ; geo_from_source = FALSE).
	Missing: fertilizer rates, yield_moisture, irrigated status (managed drought trials receive pre-flowering irrigation).
	NOT PROCESSED: derived gridded weather covariates in maizedata.lobell.sep2011.csv (gs150.*, presilk.*, silk.*, postsilk.*).
"

	uri <- "hdl:11529/10548190"
	group <- "varieties_maize"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "BAU; CIMMYT; STANFORD",
		publication = "doi:10.1038/nclimate1043",
		project = NA,
		carob_date = "2026-10-09",
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety_type;stress",
		response_vars = "yield",
		carob_contributor = "Mitchelle Njukuya",
		carob_completion = 100,
		carob_effort = 3
	)

	f1 <- ff[basename(ff) == "EIL_site_latlon.csv"]
	f2 <- ff[basename(ff) == "maizedata.lobell.sep2011.csv"]

	r1 <- read.csv(f1)
	r2 <- unique(read.csv(f2))

	d1 <- data.frame(
		country = r1$Country,
		location = r1$Location,
		longitude = r1$Longitude,
		latitude = r1$Latitude,
		elevation = r1$ElevM,
		sitecode = r1$LocationID,
		geo_from_source = TRUE
	)

	d1$country <- carobiner::fix_name(d1$country, "title")
	d1$country[d1$country == "South Africa Rep."] <- "South Africa"
	d1$country[d1$country == "Swaziland"] <- "Eswatini"
	d1$country[d1$country == "Zaire"] <- "Democratic Republic of the Congo"
	d1$location <- carobiner::fix_name(d1$location, "title")

	# Correct source coordinates that fell across country borders
	i <- d1$location == "Alupe"
	d1$longitude[i] <- 34.13 # https://www.geonames.org/search.html?q=Alupe&country=KE
	d1$geo_from_source[i] <- FALSE

	i <- d1$location == "Maseru"
	d1$longitude[i] <- 27.48 # https://www.geonames.org/search.html?q=Maseru&country=LS
	d1$latitude[i] <- -29.31
	d1$geo_from_source[i] <- FALSE

	# Lambo Estate, Hai District, Kilimanjaro, Tanzania (ElevM = 935 m; source 37.88 E fell in Kenya)
	i <- d1$location == "Lambo"
	d1$longitude[i] <- 37.2281
	d1$latitude[i] <- -3.2895
	d1$geo_from_source[i] <- FALSE

	pdate <- as.character(as.Date(as.character(r2$PlantingDate), "%Y%m%d"))
	pyear <- as.integer(substr(pdate, 1, 4))

	d2 <- data.frame(
		crop = "maize",
		yield_part = "grain",
		yield = exp(r2$logYield) * 1000,
		treatment = r2$Management,
		stress = carobiner::replace_values(
			r2$Management,
			c("Drought", "Low N", "Low pH", "Maize Streak Virus", "Optimal"),
			c("drought", "nitrogen deficiency", "soil acidity", "disease", "none")
		),
		disease = ifelse(r2$Management == "Maize Streak Virus", "maize streak virus", NA_character_),
		planting_date = pdate,
		harvest_date = ifelse(r2$yrcode < pyear, NA_character_, as.character(r2$yrcode)),
		anthesis_days = r2$AnthesisDate,
		silking_days = r2$DaysToSilk,
		asi = r2$ASI,
		variety_type = ifelse(grepl("HY$", r2$vargroup), "hybrid", "OPV"),
		variety_traits = ifelse(grepl("^E", r2$vargroup), "early-intermediate", "intermediate-late"),
		trial_id = paste(r2$sitecode, r2$yrcode, sep = "_"),
		sitecode = r2$sitecode
	)

	d <- merge(d2, d1, by = "sitecode", all.x = TRUE)
	d$sitecode <- NULL

	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$irrigated <- NA
	d$yield_isfresh <- NA

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}


