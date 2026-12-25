# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Data on plant growth-promoting traits of Pseudomonas geniculata isolated from Chickpea nodules

A bacterium, isolated from nodules of Chickpea grown in alluvial soils of Haryana state of India, designated as IC-76 was characterized for in vitro plant growth-promoting (PGP) properties and further evaluated under greenhouse, on-station and on-farm field conditions.   The experiment was conducted in 2013–14 cropping seasons (post-rainy) at ICRISAT, The experiment was laid out in a randomized complete block design (RCBD) with three replicates and subplot sizes of 4 m x 3 ridges. At 30 days after sowing, plant height, nodule number, and weight and shoot and root weight whereas at harvest stover yield (T per Ha), grain yield (T per Ha), total dry matter (T per Ha), pod weight (g per plant), seed number (per plant), and 1000 seed weight (g) were noted.  IC-76 was also evaluated under on-farm field conditions at Mennipadu and Ramapuram villages (220 and 214 km, respectively, from ICRISAT) of Mahbubnagar districts. The experiment was conducted at four farmer's field (one acre each) in each village in 2013–14 post-rainy seasons with Kabuli chickpea variety ICCV-2 on Vertisol under rain fed conditions. Plant growth parameters including stove, pod yield (T per Ha), grain yield (T per Ha), shoot and pod weight (g per plant), number of pods (per plant), and number of seeds (per plant) were determined at harvest.        Experiment location on Google Map
"

issues <- "
	The coordinates of Mannepadu and Ramapuram have no source.
	Not clear if the on-farm yields are dry weight.
"

notes <- "
	Trial of the bacterium IC-76 and an untreated control on ICCV 2, on station (6 plots) and on farms (48 plots), 2013-14 post-rainy season (rabi).
	From the paper: sowing and harvest dates, plant spacing, irrigation (on station at 21 and 49 days after sowing; on-farm rainfed), and soil texture.
	Grain, stover, and dry matter converted from t/ha to kg/ha.
	On station dry matter = stover + grain, therefore yield_moisture = 0.
	On-farm dry matter includes the pods and there is no stover weight; dmy_residue is not available.
	Plant height and nodule number (30 days after sowing) and soil (0-15 cm; rep 1 and 2) are in long.
	Station coordinates are the center of field BP13B as outlined on the Google map linked in the dataset description.
	The paper places the villages in Andhra Pradesh; they are now in Telangana.
	Mannepadu (data) is spelled Mennipadu in the paper.
	MISSING: N_fertilizer, P_fertilizer, K_fertilizer (the paper mentions DAP, without a rate).
	NOT PROCESSED: greenhouse workbook.
	NOT PROCESSED: weights and counts per plant, because plant density is not known.
"

	uri <- "doi:10.21421/D2/AZWTBP"
	group <- "agronomy"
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
		carob_LLM = "Claude Opus 5.6",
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
		inoculant = ifelse(trt == "Control", "none", trt),
		inoculated = trt != "Control",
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
		season = "rabi",
		row_spacing = 60,
		plant_spacing = 10,
		irrigated = TRUE,
		soil_texture = "clay",
		soil_sand = 26,
		soil_silt = 21,
		soil_clay = 52,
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
		inoculant = ifelse(otrt == "Control", "none", "IC-76"),
		inoculated = otrt != "Control",
		seed_treatment = ifelse(otrt == "Control", "none", "IC-76"),
		rep = as.integer(r2$Replication.number),
		yield = as.numeric(r2$Grain.yield) * 1000,
		dmy_total = as.numeric(r2$Dry.matter) * 1000,
		yield_part = "seed",
		planting_date = "2013-10-15",
		harvest_date = "2014-01-21",
		season = "rabi",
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
