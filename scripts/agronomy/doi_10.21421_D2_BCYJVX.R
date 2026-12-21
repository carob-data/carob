# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Data on sequential observations of agronomically important traits like Leaf biomass, Stem biomass, Total biomass, Leaf area, and Grain yield during cropping season for the year 2016 in Kharif for Sorghum at ICRISAT Patancheru campus research fields.Data on multi factorial treatments in 2016-17 Kharif Sorghum at Patancheru"
	
issues <- "
	Verify whether sorghum biomass columns (TC-leaf-biom-ha, TC-stem-biom-ha, TC-stover-wt-ha, TC-tot-biom-ha) and grain weight (TC-grain-wt-ha) are dry weight or fresh weight (the accompanying Word documentation does not specify moisture basis).
"

notes <- "
	N_fertilizer (110 kg/ha), P_fertilizer (20.1 kg/ha), plant_density (83,300 plants/ha), and irrigated (TRUE) are constant across all plots (WW_LD_HN); only genotype (variety_code) varies as a treatment factor across the three panels.
	Final harvest records (Day == NA) are stored in d and in-season sequential destructive biomass/LAI observations (Day != NA) are stored in long format linked by record_id and date.
"

	uri <- "doi:10.21421/D2/BCYJVX"
	group <- "agronomy"

	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "ICRISAT",
		publication = NA,
		project = NA,
		data_type = "experiment",
		treatment_vars = "variety_code",
		response_vars = "yield", 
		carob_contributor = "Mitchelle Njukuya",
		carob_effort = NA,
		carob_date = "2024-08-21"
	)

	f1 <- ff[basename(ff) == "2.Experiment.xlsx"]
	f2 <- ff[basename(ff) == "1.Growth and development.xlsx"]
	f3 <- ff[basename(ff) == "7.Weather.xlsx"]

	r1 <- carobiner::read.excel(f1)
	r2 <- carobiner::read.excel(f2, na = "NA", col_types = "text")
	r3 <- carobiner::read.excel(f3)

	d1 <- data.frame(
		record_id = seq_len(nrow(r1)),
		plot_id = as.character(r1$Plot),
		trial_id = r1$`Experiment-code`,
		plant_no = as.character(r1$`Plant-no`),
		variety_code = r1$Genotype,
		planting_date = as.character(as.Date(r1$`Sowing-date`, "%d/%m/%Y")),
		emergence_date = as.character(as.Date(r1$`Emergence-date`, "%d/%m/%Y")),
		flowering_date = as.character(as.Date(r1$`Flowering-date`, "%d/%m/%Y")),
		maturity_date = as.character(as.Date(r1$`Maturity-date`, "%d/%m/%Y")),
		row_spacing = r1$`Row-spacing`,
		soil_type = r1$`Soil-type`,
		irrigated = TRUE,
		irrigation_number = 3L,
		irrigation_amount = r1$`Irri1-amt` + r1$`Irri2-amt` + r1$`Irri3-amt`,
		## DAP: 18% N 20.1% P; urea: 46% N
		N_fertilizer = r1$`Fert1-amt` * 0.18 + r1$`Fert2-amt` * 0.46 + r1$`Fert3-amt` * 0.46,
		P_fertilizer = r1$`Fert1-amt` * 0.201,
		K_fertilizer = 0,
		fertilizer_date = paste(as.Date(r1$`Fert1-date`, "%d/%m/%Y"), as.Date(r1$`Fert2-date`, "%d/%m/%Y"), as.Date(r1$`Fert3-date`, "%d/%m/%Y"), sep = ";"),
		irrigation_dates = paste(as.Date(r1$`Irri1-date`, "%d/%m/%Y"), as.Date(r1$`Irri2-date`, "%d/%m/%Y"), as.Date(r1$`Irri3-date`, "%d/%m/%Y"), sep = ";"),
		fertilizer_type = "DAP;urea"
	)

	d2 <- data.frame(
		variety_code = r2$`Cultivar-short-name`,
		plot_id = as.character(r2$`Plot-id`),
		trial_id = r2$`Location-code`,
		plant_no = as.character(r2$`Plant-no`),
		date = as.character(as.Date(r2$Day, "%d/%m/%Y")),
		treatment = ifelse(r2$`Treatment-combinations` == "WW_LD_HN", "well watered_low density_high nitrogen", r2$`Treatment-combinations`),
		fwy_leaves = as.numeric(r2$`TC-leaf-biom-ha`),
		fwy_stems = as.numeric(r2$`TC-stem-biom-ha`),
		fwy_residue = as.numeric(r2$`TC-stover-wt-ha`),
		fwy_total = as.numeric(r2$`TC-tot-biom-ha`),
		plant_density = as.numeric(r2$`TC-density`) * 10000,
		LAI = as.numeric(r2$`TC-lai`),
		yield = as.numeric(r2$`TC-grain-wt-ha`)
	)

	# Final harvest grain yield and plant density (Day == NA) for wide table d
	d2_fin <- d2[is.na(d2$date), ]
	d2_fin <- d2_fin[!duplicated(d2_fin[, c("trial_id", "plot_id", "variety_code", "plant_no")]), ]

	d <- merge(d1, d2_fin[, c("trial_id", "plot_id", "variety_code", "plant_no", "treatment", "plant_density", "yield")],
		by = c("trial_id", "plot_id", "variety_code", "plant_no"), all.x = TRUE, sort = FALSE)

	# All sequential + final-harvest biomass and LAI observations in long table
	d2_all <- merge(d1[, c("record_id", "trial_id", "plot_id", "variety_code", "plant_no", "maturity_date")],
		d2[, c("trial_id", "plot_id", "variety_code", "plant_no", "date", "fwy_leaves", "fwy_stems", "fwy_residue", "fwy_total", "LAI")],
		by = c("trial_id", "plot_id", "variety_code", "plant_no"), all.y = TRUE, sort = FALSE)
	d2_all$growth_stage <- ifelse(is.na(d2_all$date), "maturity", NA_character_)
	d2_all$date[is.na(d2_all$date)] <- d2_all$maturity_date[is.na(d2_all$date)]
	dlong <- d2_all[!is.na(d2_all$record_id), c("record_id", "date", "growth_stage", "fwy_leaves", "fwy_stems", "fwy_residue", "fwy_total", "LAI")]
	dlong <- dlong[!duplicated(dlong[, c("record_id", "date", "growth_stage")]), ]
	dlong <- dlong[rowSums(!is.na(dlong[, c("fwy_leaves", "fwy_stems", "fwy_residue", "fwy_total", "LAI")])) > 0, ]

	d$plant_no <- NULL
	d$country <- "India"
	d$adm1 <- "Telangana"
	d$adm2 <- "Sangareddy"
	d$location <- "Patancheru"
	d$site <- "ICRISAT Patancheru campus"
	d$longitude <- 78.276
	d$latitude <- 17.51
	d$geo_from_source <- FALSE
	d$season <- "kharif"
	d$crop <- "sorghum"
	d$yield_part <- "grain"
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	# Keep only rows that have final harvest or linked sequential observations
	d <- d[!is.na(d$yield) | d$record_id %in% dlong$record_id, ]

	dw <- data.frame(
		country = "India",
		adm1 = "Telangana",
		adm2 = "Sangareddy",
		location = "Patancheru",
		site = "ICRISAT Patancheru campus",
		longitude = 78.276,
		latitude = 17.51,
		geo_from_source = FALSE,
		station_name = r3$`MetStation-Name`,
		date = as.character(as.Date(r3$Date, "%d/%m/%Y")),
		prec = r3$Rain,
		srad = r3$Radn,
		tmax = r3$MaxT,
		tmin = r3$MinT,
		rhmx = r3$MaxRH,
		rhmn = r3$MinRH
	)

	carobiner::write_files(path, meta, d, long=dlong, wth=dw, issues=issues, notes=notes)
}



