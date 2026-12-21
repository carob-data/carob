# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Cassava best planting practices set 5

The African Cassava Agronomy Initiative (ACAI) aims at improving cassava root yield and quality, and cassava supply to the processing sector. The project has 6 use cases of which best planting practices (BPP) is one. BPP is focusing on guiding farmers in choosing best-suited planting practices for cassava, with a focus on tillage operations and in close relation with improved weed control recommendations.
"

issues <- "
	Companion soil dataset (doi:10.25502/dedn-zq96/d) uses aggregated site names (Abeokuta, Saki) without subsite numbers (1/2); Saki REP 1-4 and 5-6 match Saki 1 and Saki 2 exactly, whereas Abeokuta REP 1-4 and 5-8 are mapped to Abeokuta 1 (rep 1-4) and Abeokuta 2 (rep 1-4) by assumption.
"

notes <- "
	Companion soil profile data (0-20 and 20-50 cm) from doi:10.25502/dedn-zq96/d (bpp5_soildata_forckan.csv) were linked at the main-plot level (location, rep, primary ploughing treatment) to the 5 secondary-tillage subplots and written to the long table.
	High cassava fresh leaf (up to 22,554 kg/ha) and stem (up to 32,808 kg/ha) weights are kept as reported.
	harvest_date, yield_moisture, fertilizer rates, and irrigated are not reported in the dataset.
"

	uri <- "doi:10.25502/zbqv-k659/d"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)
	ff1 <- carobiner::get_data("doi:10.25502/dedn-zq96/d", path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "ACAI",
		carob_effort = NA,
		carob_date = "2025-11-06",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "land_prep_method",
		response_vars = "yield;yield_marketable",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 100
	)

	f <- ff[basename(ff) == "bbp5_harvestdata.csv"]
	f1 <- ff1[basename(ff1) == "bpp5_soildata_forckan.csv"]

	r <- read.csv(f)
	r1 <- read.csv(f1)

### process

	d <- data.frame(
		record_id = r$ID,
		country = r$Country,
		location = r$Site,
		plot_id = as.character(r$Plot_no),
		rep = r$Rep,
		plant_density = r$plants_m2*10000, # plant/ha
		fwy_leaves = r$Leaf_mass_fresh_m2*10000,
		fwy_stems = r$Stem_mass_fresh_m2*10000,
		yield_marketable = r$mass_roots_fresh_m2*10000,
		yield = rowSums(r[, c("mass_roots_fresh_m2", "mass_bad_roots_fresh_m2")])*10000,
		yield_isfresh = TRUE,
		latitude = r$Lat,
		longitude = r$Long,
		elevation = r$Altitude,
		trial_id = paste(r$Site, r$ID, sep = "-"),
		planting_date = "2016",
		on_farm = TRUE,
		is_survey = FALSE,
		crop = "cassava",
		yield_part = "roots",
		geo_from_source = TRUE,
		trt = trimws(r$Plough)
	)

	t1 <- ifelse(d$trt == "DP", "double ploughing", ifelse(d$trt == "SP", "single ploughing", ""))
	t2 <- gsub("Ridge", "ridge tillage", gsub("Harrow", "harrowing",
			gsub("/", ";", gsub("No/No|No/|/No", "", r$Sec_tillage))))
	t2[t2 == "harrowing;harrowing"] <- "double harrowing"
	t12 <- apply(cbind(t1, t2), 1, \(x) paste(x, collapse=";"))

	t12[t12 == ";"] <- "none"
	t12 <- gsub("^;|;$", "", t12)

	d$land_prep_method <- t12

### Fixing long and lat

	P <- carobiner::fix_name(d$latitude)
	P <- gsub("N 7o 34' 30''", 7.5750, P)
	P <- gsub("N 7o 34' 22''", 7.5728, P)
	P <- gsub("N 8o 37' 4''", 8.6178, P)
	P <- gsub("N 8o 35' 44''", 8.5956, P)
	d$latitude <- as.numeric(P)

	P <- carobiner::fix_name(d$longitude)
	P <- gsub("E 2o 51' 27''", 2.8575, P)
	P <- gsub("E 2o 51' 48''", 2.8633, P)
	P <- gsub("E 3o 33' 10''", 3.5528, P)
	P <- gsub("E 3o 36' 24''", 3.6067, P)
	d$longitude <- as.numeric(P)

### Companion soil profile data (0-20 and 20-50 cm, main-plot level)
	depth <- strsplit(gsub(" ", "", r1$DEPTH_CM), "-")
	d1 <- data.frame(
		location = ifelse(r1$Site == "Abeokuta",
			ifelse(r1$REP <= 4, "Abeokuta 1", "Abeokuta 2"),
			ifelse(r1$REP <= 4, "Saki 1", "Saki 2")),
		rep = ifelse(r1$Site == "Abeokuta" & r1$REP > 4, as.integer(r1$REP - 4L), as.integer(r1$REP)),
		trt = trimws(r1$TRT),
		sample_id = paste0(r1$Site, "_", r1$SampleID),
		depth_top = as.numeric(sapply(depth, `[`, 1)),
		depth_bottom = as.numeric(sapply(depth, `[`, 2)),
		soil_pH = r1$pH_H20_1_2_5,
		soil_SOC = r1$OC_perc,
		soil_N_total = r1$N_perc * 10000,
		soil_P = r1$MehP_ppm,
		soil_K_exch = r1$K_coml_kg,
		soil_Ca_exch = r1$Ca_coml_kg,
		soil_Mg_exch = r1$Mg_coml_kg,
		soil_sand = r1$Sand_perc,
		soil_silt = r1$Silt_perc,
		soil_clay = r1$Caly_perc
	)

	dlong <- merge(d[, c("record_id", "location", "rep", "trt")], d1, by = c("location", "rep", "trt"))
	dlong <- dlong[order(dlong$record_id, dlong$depth_top), ]
	dlong$location <- dlong$rep <- dlong$trt <- NULL
	d$trt <- NULL

	soilmeta <- data.frame(variable = "soil_P", method = "Mehlich")

	carobiner::write_files(path, meta, d, long = dlong, var_meta = soilmeta, issues = issues, notes = notes)

}


