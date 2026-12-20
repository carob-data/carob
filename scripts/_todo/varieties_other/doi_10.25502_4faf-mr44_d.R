# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# pod_weight: average pod weight (g; unit from magnitude).
# damaged_pod_share: percentage of damaged pods per plot.

carob_script <- function(path) {

"
Okra adaptation and yield stability of various germplasms under diversed agroecologies

IPM of aphid pests of vegetables
"

	issues <- "
	No plot area, so TotWt/pod counts cannot become yield or densities.
	Second-season DayCoMat is mostly 0-22 while First is 60-150 DAP; kept as recorded.
	DayCoMat includes 0 and many values below maturity_days minimum 45.
	on_farm, fertilizer and irrigation are not stated; left NA.
	Confirm assumed units: height/pod size cm; pod_weight g.
	"

	notes <- "
	Okra germplasm at Foumbot, Buea, Evodoula and Maroua, Cameroon (2014).
	Season First/Second mapped to terminag first/second. Sowing dates are DMY.
	Plot means used for height, stem diameter, pod length/width/weight.
	Block (1-3) stored as rep and block_id. Coordinates from place names.
	Metadata also lists CORAF/WECARD; data_organization kept as IITA.
	Not processed: PodPerPlt*, DamagedPodPerPlt*, PlantHeight1-5, StemDiameter1-5, PodNum1-5, PW*, PodL*, PodW*: plant/pod replicates; plot means used.
	Not processed: TotWt, TotPodHarvest, TotDamagedPod, TotPod, NoPlnts: per-plot totals without plot area.
	Not processed: AvgNoPodsPerPlt: derived from pod counts.
	Not processed: ID: row number. data_dictionary_*.csv: codebook only.
	Missing: yield, yield_moisture, harvest_date, N_fertilizer, P_fertilizer, K_fertilizer, irrigated
	"

	uri <- "doi:10.25502/4faf-mr44/d"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA; CORAF",
		publication = NA,
		project = "IPM of aphid pests of vegetables",
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "plant_height;flowering_days;maturity_days;pod_length;pod_width;pod_weight;damaged_pod_share",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 55,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "okra_adaptation_and_yield_stability.csv"]
	r <- read.csv(f, na.strings=c("", "NA", " "), check.names=FALSE)

	d <- data.frame(
		country = "Cameroon",
		location = r$Location,
		trial_id = paste(r$Location, tolower(r$Season), sep="_"),
		season = c(First="first", Second="second")[r$Season],
		# sowing dates are day/month/year (27/03/2014, 5/4/2014)
		planting_date = as.character(as.Date(trimws(r$SowingDate), "%d/%m/%Y")),
		rep = as.integer(r$Block),
		block_id = as.character(r$Block),
		variety = r$Accession,
		treatment = r$Accession,
		variety_type = ifelse(r$Accession == "Local", "local", NA_character_),
		flowering_days = as.numeric(r$Anthesis),
		maturity_days = as.numeric(r$DayCoMat),
		# dictionary has no units; magnitudes match cm for height/pod size
		plant_height = as.numeric(r$AvPlntHt),
		stem_diameter = as.numeric(r$AvStemDiam),
		pod_length = as.numeric(r$AvPodL),
		pod_width = as.numeric(r$AvPodW),
		# average pod weight; grams inferred from values about 2-311
		pod_weight = as.numeric(r$AvPodWt),
		damaged_pod_share = as.numeric(r[["%DamagePodPerPlt"]]),
		crop = "okra",
		yield_part = "fruit",
		on_farm = as.logical(NA),
		is_survey = FALSE,
		geo_from_source = FALSE
	)

	geo <- data.frame(
		location = c("Buea", "Evodoula", "Foumbot", "Maroua"),
		latitude = c(4.156, 4.083, 5.508, 10.591),
		longitude = c(9.232, 11.200, 10.632, 14.316),
		geo_uncertainty = c(5000, 5000, 5000, 5000),
		geo_source = "Google Maps"
	)
	d <- merge(d, geo, by="location", all.x=TRUE)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
