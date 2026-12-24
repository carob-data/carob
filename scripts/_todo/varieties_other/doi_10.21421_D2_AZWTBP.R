# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# season: post-rainy (chickpea post-rainy season, equivalent to rabi)

carob_script <- function(path) {

"Data on plant growth-promoting traits of Pseudomonas geniculata isolated from Chickpea nodules

A bacterium, isolated from nodules of Chickpea grown in alluvial soils of Haryana state of India, designated as IC-76 was characterized for in vitro plant growth-promoting (PGP) properties and further evaluated under greenhouse, on-station and on-farm field conditions.   The experiment was conducted in 2013–14 cropping seasons (post-rainy) at ICRISAT, The experiment was laid out in a randomized complete block design (RCBD) with three replicates and subplot sizes of 4 m x 3 ridges. At 30 days after sowing, plant height, nodule number, and weight and shoot and root weight whereas at harvest stover yield (T per Ha), grain yield (T per Ha), total dry matter (T per Ha), pod weight (g per plant), seed number (per plant), and 1000 seed weight (g) were noted.  IC-76 was also evaluated under on-farm field conditions at Mennipadu and Ramapuram villages (220 and 214 km, respectively, from ICRISAT) of Mahbubnagar districts. The experiment was conducted at four farmer's field (one acre each) in each village in 2013–14 post-rainy seasons with Kabuli chickpea variety ICCV-2 on Vertisol under rain fed conditions. Plant growth parameters including stove, pod yield (T per Ha), grain yield (T per Ha), shoot and pod weight (g per plant), number of pods (per plant), and number of seeds (per plant) were determined at harvest.        Experiment location on Google Map
"

issues <- "
	On-farm file village is Mannepadu; abstract and paper say Mennipadu.
	Plot size is 4 m x 3 ridges; area in m2 is not stated.
	Paper calls on-farm dry matter stover plus pod yield; workbook column is Dry.matter.
"

notes <- "
	Station RCBD of IC-76 versus control on ICCV 2 at ICRISAT, sown 2013-11-01 and harvested 2014-02-06.
	On-farm plots at Mannepadu and Ramapuram, rainfed, sown 2013-10-15 and harvested 2014-01-21.
	Grain, stover, and dry matter converted from t/ha to kg/ha. Station dry matter equals stover plus grain.
	Station 30 DAS height and nodule number, and 0-15 cm soil on reps 1-2, stored in long.
	Paper soil methods: total N, Olsen P, organic carbon.
	Station: coordinates are the center of field BP13B as outlined on the Google map linked in the dataset description (geo_from_source = TRUE).
	On-farm village coordinates are estimated; the description does not give them.
	Paper places the villages in Andhra Pradesh; GADM 4.1 places them in Telangana, Mahbubnagar.
	MISSING: fertilizer rates, station irrigated is TRUE from the paper, on-farm rainfed.
	NOT PROCESSED: greenhouse workbook; per-plant weights and counts without plant density; nodule and root weight in mg/plant.
"

	uri <- "doi:10.21421/D2/AZWTBP"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major = 1, minor = 4,
		data_organization = "ICRISAT",
		publication = "doi:10.1007/s13205-014-0263-4",
		project = NA,
		design = "RCBD",
		data_type = "on-farm experiment",
		treatment_vars = "seed_treatment",
		response_vars = "yield;dmy_residue;dmy_total;seed_weight;plant_height;nodule_plant",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Composer",
		carob_completion = 80,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "Data file of Effect of IC-76 chickpea at 30 DAS growth, 90 DAS yield.xlsx"]
	f2 <- ff[basename(ff) == "Data file of Effect of IC-76 on yield performance on-farm.xlsx"]
	r1 <- carobiner::read.excel(f1, fix_names = TRUE, na = "NA")
	r2 <- carobiner::read.excel(f2, fix_names = TRUE, na = "NA")

	h <- r1[r1$DAS == "90 DAS", ]
	trt <- trimws(as.character(h$Treatment))
	d1 <- data.frame(
		country = "India",
		adm1 = "Telangana",
		adm2 = "Medak",
		location = "Patancheru",
		site = "ICRISAT field BP-13B",
		crop = "chickpea",
		variety = "ICCV 2",
		variety_type = "kabuli",
		treatment = trt,
		inoculant = ifelse(trt == "Control", NA_character_, trt),
		seed_treatment = ifelse(trt == "Control", "none", trt),
		rep = as.integer(h$Replication.number),
		yield = as.numeric(h$Grain.yield) * 1000,
		dmy_residue = as.numeric(h$Stover.yield) * 1000,
		dmy_total = as.numeric(h$Dry.matter) * 1000,
		seed_weight = as.numeric(h$Thousand.seed.weight),
		yield_part = "seed",
		yield_moisture = 0,
		planting_date = "2013-11-01",
		harvest_date = "2014-02-06",
		season = "post-rainy",
		row_spacing = 60,
		plant_spacing = 10,
		irrigated = TRUE,
		soil_texture = "clay",
		trial_id = "Patancheru_2013",
		plot_id = paste("station", trt, h$Replication.number, sep = "-"),
		on_farm = FALSE,
		is_survey = FALSE,
		longitude = 78.2685,
		latitude = 17.5069,
		geo_uncertainty = 100,
		geo_source = NA,
		geo_from_source = TRUE,
		stringsAsFactors = FALSE
	)

	vill <- trimws(as.character(r2$Village))
	farmer <- trimws(as.character(r2$Farmer))
	otrt <- trimws(as.character(r2$Treatment))
	d2 <- data.frame(
		country = "India",
		adm1 = "Telangana",
		adm2 = "Mahbubnagar",
		location = vill,
		site = farmer,
		crop = "chickpea",
		variety = "ICCV 2",
		variety_type = "kabuli",
		treatment = otrt,
		inoculant = ifelse(otrt == "Control", NA_character_, "IC-76"),
		seed_treatment = ifelse(otrt == "Control", "none", "IC-76"),
		rep = as.integer(r2$Replication.number),
		yield = as.numeric(r2$Grain.yield) * 1000,
		dmy_total = as.numeric(r2$Dry.matter) * 1000,
		yield_part = "seed",
		planting_date = "2013-10-15",
		harvest_date = "2014-01-21",
		season = "post-rainy",
		irrigated = FALSE,
		soil_texture = "clay",
		trial_id = paste(vill, farmer, sep = "_"),
		plot_id = paste(vill, farmer, otrt, r2$Replication.number, sep = "-"),
		on_farm = TRUE,
		is_survey = FALSE,
		longitude = ifelse(vill == "Mannepadu", 77.930, 77.831),
		latitude = ifelse(vill == "Mannepadu", 15.894, 16.017),
		geo_uncertainty = 5000,
		geo_from_source = FALSE,
		stringsAsFactors = FALSE
	)
	stopifnot(!any(is.na(d2$longitude)))

	d <- carobiner::bindr(d1, d2)
	d$record_id <- as.integer(seq_len(nrow(d)))
	stopifnot(!anyDuplicated(d$plot_id))

	g <- r1[r1$DAS == "30 DAS", ]
	l1 <- data.frame(
		record_id = d$record_id[match(paste("station", trimws(g$Treatment), g$Replication.number, sep = "-"), d$plot_id)],
		DAP = 30L,
		plant_height = as.numeric(g$Plant.height),
		nodule_plant = as.numeric(g$Nodules.number),
		stringsAsFactors = FALSE
	)
	s <- r1[!is.na(r1$Nitrogen), ]
	l2 <- data.frame(
		record_id = d$record_id[match(paste("station", trimws(s$Treatment), s$Replication.number, sep = "-"), d$plot_id)],
		DAP = as.integer(sub(" DAS", "", s$DAS)),
		depth_top = 0,
		depth_bottom = 15,
		soil_N_total = as.numeric(s$Nitrogen),
		soil_P = as.numeric(s$Phosphorus),
		soil_SOC = as.numeric(s$Organic.Carbon),
		stringsAsFactors = FALSE
	)
	stopifnot(!anyNA(l1$record_id), !anyNA(l2$record_id))
	dlong <- carobiner::bindr(l1, l2)

	soilmeta <- data.frame(variable = "soil_P", method = "Olsen")
	carobiner::write_files(path, meta, d, long = dlong, var_meta = soilmeta, issues = issues, notes = notes)
}
