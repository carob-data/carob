# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"This dataset contains soil health data set from multiple agronomic trials conducted in different regions in Kenya. It captures information on crop yield responses to cropping systems, field management practices, fertilizer regimes, manure, crop residues, and lime, across different agro-ecological conditions, seasons, and years. The data is suitable for soil health related analysis, yield modelling, and evaluation of sustainable land management practices."

issues <- "
	On-farm status is not stated and the compilation mixes trials, so on_farm is not set.
	80 KLHHKE Farmers_Practice rows have unknown N, P, K rates; kept as NA.
	10 SOM_mbu_yield_Phenology rows lack grain yield but carry treatment history; kept.
"

notes <- "
	duplicate_of: 8573 records are from 13 datasets that are also in Carob; the source is the dataset_id. The other 2431 are only here.
	The 37 records that came from doi:10.7910/DVN/SOAWL6 are marked as duplicate_of doi:10.25502/w6w2-6p25/d, because all records of SOAWL6 are in that newer compilation.
	For the records from Carob, the area is used as adm1, and lime is in kg/ha.
	Used raw source coordinates (stripping stray leading-digit typos on 10 KLHHKE longitudes); filled 86 missing KLHHKE coordinates from adm3 centroids (geo_from_source = FALSE).
	Decoded N rates from treatment labels in SOM_mbu_yield_Phenology (0N -> 0, 120N -> 120) and set missing omitted nutrients to 0 for DAP/NPK/Control.
	Mapped Manure and Manure_amt (t/ha x1000 to kg/ha) to OM_used, OM_type, and OM_amount; Residue_amount (t/ha x1000) to residue_prevcrop.
	MISSING: harvest_date (except SOM_mbu_yield_Phenology), planting_date (KLHHKE), fertilizer_type, yield moisture, and irrigation status.
"

	uri <- "doi:10.7910/DVN/OTFXKE"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIAT;IITA",
		publication = NA,
		project = NA,
		data_type = "compilation",
		treatment_vars = "N_fertilizer;P_fertilizer;K_fertilizer",
		response_vars = "yield",
		carob_completion = 100,
		carob_contributor = "Blessing Dzuda",
		carob_effort = NA,
		carob_date = "2025-05-31",
		related_to = "overlaps:doi_10.18167_DVN1_DLTQWR;overlaps:doi_10.25502_20180814_1446_HJ;overlaps:doi_10.25502_6G5B-RM44_D;overlaps:doi_10.25502_DGQZ-YP49_D;overlaps:doi_10.25502_VMVB-SN23_D;overlaps:doi_10.25502_s0ra-cz37;overlaps:doi_10.25502_w6w2-6p25_d;overlaps:doi_10.5061_dryad.3692hh9;overlaps:doi_10.5061_dryad.fg15tg2;overlaps:doi_10.5061_dryad.j3tx95xhc;overlaps:doi_10.5061_dryad.rxwdbrvcj;overlaps:doi_10.7910_DVN_8AJQJJ;overlaps:doi_10.7910_DVN_GXUNAZ;overlaps:doi_10.7910_DVN_SOAWL6",
		design = NA
	)

	f <- ff[basename(ff) == "02a. Kenya soil health data.csv"]
	r <- read.csv(f, sep=";")
	r[r == ""] <- NA

	# these records were taken from Carob (13 datasets), and the source is the dataset_id
	from_carob <- grepl("^doi_", r$Study_Source)

	# Convert European decimal commas to dots in numeric text columns
	to_num <- function(x) as.numeric(gsub(",", ".", trimws(as.character(x))))
	# Strip stray leading-digit typos (e.g. "7 34.7779") in 10 KLHHKE longitudes
	lon_clean <- sub("^[0-9]+\\s+", "", gsub(",", ".", trimws(as.character(r$longitude))))
	manure_t <- to_num(r$Manure_amt.t.ha.)

	d <- data.frame(
		country = "Kenya",
		adm3 = trimws(r$Area),
		location = trimws(r$location),
		longitude = as.numeric(lon_clean),
		latitude = to_num(r$latitude),
		planting_date = trimws(r$planting_date),
		harvest_date = trimws(r$harvest_date),
		season = ifelse(r$Season == "SR", "short rains", ifelse(r$Season == "LR", "long rains", NA_character_)),
		rep = as.integer(r$rep),
		crop = tolower(trimws(r$crop)),
		variety = trimws(r$variety),
		yield = to_num(r$Grain_yield.kg.ha.),
		N_fertilizer = to_num(r$N_fertilizer),
		P_fertilizer = to_num(r$P_fertilizer),
		K_fertilizer = to_num(r$K_fertilizer),
		lime = to_num(r$lime.t.ha.) * 1000, # t/ha to kg/ha
		OM_used = ifelse(is.na(manure_t), NA, manure_t > 0),
		OM_type = ifelse(!is.na(manure_t) & manure_t > 0, "farmyard manure",
			ifelse(!is.na(manure_t) & manure_t == 0, "none", NA_character_)),
		OM_amount = manure_t * 1000, # t/ha to kg/ha
		soil_type = trimws(r$soil_type),
		soil_pH = to_num(r$soil_pH),
		previous_crop_residue_management = ifelse(tolower(trimws(r$Residue)) %in% c("maize stover", "tithonia", "retained", "removed"),
			tolower(trimws(r$Residue)), tolower(trimws(r$Residue))),
		residue_prevcrop = to_num(r$Residue_amount.t.ha.) * 1000, # t/ha to kg/ha
		reference = trimws(r$Study_Source),
		treatment = trimws(r$treatment)
	)

	# more variables of the records that were taken from Carob
	d$adm1 <- ifelse(from_carob, d$adm3, NA)
	d$adm3[from_carob] <- NA
	i <- grepl("rxwdbrvcj", d$reference)
	d$yield[i] <- to_num(r$fw_yield)[i]
	d$crop[d$crop == "vegetables"] <- "vegetable"
	d$lime[from_carob] <- to_num(r$lime.t.ha.)[from_carob] # kg/ha
	d$OM_used[from_carob] <- as.logical(r$OM_used)[from_carob]
	d$source_trial <- ifelse(from_carob, r$trial_id, NA)
	d$intercrops <- r$intercrops
	d$previous_crop <- gsub("; ", ";", r$previous_crop)
	d$crop_rotation <- gsub("; ", ";", r$crop_rotation)
	d$crop_rotation[d$crop_rotation == "s"] <- NA
	d$fertilizer_type <- gsub("; ", ";", r$fertilizer_type)
	d$Zn_fertilizer <- to_num(r$Zn_fertilizer)
	d$S_fertilizer <- to_num(r$S_fertilizer)
	d$B_fertilizer <- to_num(r$B_fertilizer)
	d$Ca_fertilizer <- to_num(r$Ca_fertilizer)
	d$Mg_fertilizer <- to_num(r$Mg_fertilizer)
	d$inoculated <- as.logical(r$inoculated)
	d$irrigated <- as.logical(r$irrigated)
	d$land_prep_method <- r$land_prep_method
	d$soil_texture <- r$soil_texture
	# Keep residue material names in residue_type where Residue names a material rather than management
	res_raw <- tolower(trimws(r$Residue))
	d$residue_type <- ifelse(res_raw %in% c("maize stover", "tithonia"), res_raw, NA_character_)
	d$previous_crop_residue_management <- ifelse(res_raw %in% c("maize stover", "tithonia"), "incorporated", res_raw)

	# the day and month of the records from Carob were swapped if the day is 12 or less
	swap <- function(x) {
		i <- from_carob & grepl("^([1-9]|1[0-2])/", x)
		x[i] <- sub("^([0-9]+)/([0-9]+)/", "\\2/\\1/", x[i])
		x
	}
	d$planting_date <- swap(d$planting_date)
	d$harvest_date <- swap(d$harvest_date)

	# Parse DD/MM/YYYY dates to ISO
	i <- grep("/", d$planting_date)
	d$planting_date[i] <- as.character(as.Date(d$planting_date[i], "%d/%m/%Y"))
	i <- grep("/", d$harvest_date)
	d$harvest_date[i] <- as.character(as.Date(d$harvest_date[i], "%d/%m/%Y"))

	# Fill fertilizer rates explicitly encoded in treatment names (Farmers_Practice kept NA)
	trt <- d$treatment
	d$N_fertilizer[!is.na(trt) & grepl("\\b0N\\b", trt) & is.na(d$N_fertilizer)] <- 0
	d$N_fertilizer[!is.na(trt) & grepl("\\b120N\\b", trt) & is.na(d$N_fertilizer)] <- 120
	d$P_fertilizer[!is.na(trt) & trt == "Control 0N" & is.na(d$P_fertilizer)] <- 0
	d$K_fertilizer[!is.na(trt) & trt == "Control 0N" & is.na(d$K_fertilizer)] <- 0
	d$K_fertilizer[!is.na(trt) & trt == "DAP" & is.na(d$K_fertilizer)] <- 0
	d$lime[!is.na(trt) & trt %in% c("DAP", "NPK", "Control 0N", "Control 120N") & is.na(d$lime)] <- 0

	# Use source GPS where present; fall back to adm3 centroids for 86 KLHHKE rows lacking GPS
	d$geo_from_source <- !is.na(d$longitude) & !is.na(d$latitude)
	geo <- data.frame(
		adm3 = c("Mosop", "Nandi Hills", "Aldai", "Chesumei", "Tinderet", "Emgwen"),
		lon = c(35.1580, 35.1655, 34.9760, 35.1077, 35.2654, 35.1011),
		lat = c(0.3240, 0.1150, 0.0580, 0.2740, -0.0183, 0.1863),
		geo_uncertainty = c(15105, 7235, rep(NA_real_, 4)),
		geo_source = c("GADM 4.1, adm3", "GADM 4.1, adm3", rep("estimated adm3 centroid", 4))
	)
	d <- merge(d, geo, by="adm3", all.x=TRUE)
	miss_geo <- !d$geo_from_source & !is.na(d$lon)
	d$longitude[miss_geo] <- d$lon[miss_geo]
	d$latitude[miss_geo] <- d$lat[miss_geo]
	d$geo_uncertainty[!miss_geo] <- NA_real_
	d$geo_source[!miss_geo] <- NA_character_
	d$lon <- d$lat <- NULL

	from_carob <- grepl("^doi_", d$reference)
	d$trial_id <- ifelse(from_carob, d$source_trial, substr(d$reference, 1, 12))
	i <- is.na(d$trial_id)
	d$trial_id[i] <- d$reference[i]
	d$source_trial <- NULL
	d$duplicate_of <- ifelse(from_carob, d$reference, NA)
	# all records of SOAWL6 are in a newer compilation; the preferred copies are there
	d$duplicate_of[d$duplicate_of %in% "doi_10.7910_DVN_SOAWL6"] <- "doi_10.25502_w6w2-6p25_d"
	d$yield_part <- "grain"
	d$yield_isfresh <- NA
	d$is_survey <- FALSE
	d <- d[!duplicated(d) | !is.na(d$duplicate_of), ]

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
