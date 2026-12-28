# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Title: N2Africa agronomy trials - Kenya, 2011
Description: N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project.The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries."

issues <- "
	Experiment AT_KE010_LR_2011_MAIZE_ROT_BUTERE (58 rows) has left-shifted columns and all-zero yields in data.csv; excluded.
	Sympal and Phosphate rock (MRP) are assumed applied at 30 kg P/ha (matching TSP/DAP in N2Africa Kenya input trials), giving 37.2 kg K/ha for Sympal (0-23-15); verify rates.
	One row (AT_KE010_LR_2011_INPUT_CB_MABANGA, rep 1) has root dry weight 1086 g/0.75 m2 (dmy_roots = 14480 kg/ha), likely a decimal typo; kept as reported.
	GPS latitude signs in soil_properties.csv are inverted for sites north of the equator (e.g. Bungoma -0.6); replaced with gazetteer coordinates (geo_from_source = FALSE).
"

notes <- "
	Removed 8 repeated header rows, 26 blank rows (replication_no = 0), and 3 duplicate copy trials (AT_KE001_SR_2011_INPUT_SB_BUTERE_COPY, AT_KE002_SR_2011_INPUT_SB_MIGORI_COPY, AT_KE001_SR_2011_VAR_SB_MIGORI_(2)) matching their originals.
	Extracted inoculated from both sub_treatment_inoc and main_treatment, plus lime_used and fungicide_used from main_treatment.
	Converted root and nodule dry weights and above-ground dry biomass from g per area_biomass_sampling (0.45-0.75 m2) to kg/ha (* 10 / area_biomass_sampling).
	Mapped MRP (Minjingu rock phosphate) to \"Phosphate rock\" and SYMPAL to \"sympal\".
	Assigned district/action-site gazetteer coordinates (geo_from_source = FALSE); fixed invalid zero dates to NA and harvest year 0 in AT_KE003_LR_2011_INPUT_SB_BUTULA to 2011.
	MISSING: irrigated, yield_moisture.
	NOT PROCESSED: rust_score.csv (leaf-level rust ratings without standardized scale), moisture_content (0 on most rows), nodule counts, and biomass subsample weights.
	duplicate_in: 1648 records from Kenya are also in doi:10.7910/DVN/OTFXKE, a compilation that took 1849 records from this dataset.
"

	uri <- "doi:10.25502/VMVB-SN23/D"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		related_to = "overlaps:doi_10.7910_DVN_OTFXKE",
		project = "N2Africa",
		publication = "doi:10.21955/gatesopenres.1115299.1",
		data_organization = "IITA;ICRAF;WUR",
		carob_contributor = "Rachel Mukami; Effie Ochieng'",
		carob_effort = NA,
		carob_date = "2022-08-03",
		data_type = "on-farm experiment",
		treatment_vars = "N_fertilizer;P_fertilizer;K_fertilizer;inoculated",
		response_vars = "yield"
	)

	f1 <- ff[basename(ff) == "data.csv"]
	f2 <- ff[basename(ff) == "soil_properties.csv"]

	r1 <- read.csv(f1)
	r2 <- read.csv(f2)

	# exclude repeated header rows, blank rows, duplicate COPY trials, and column-shifted trial
	drop_trials <- c(
		"AT_KE001_SR_2011_INPUT_SB_BUTERE_COPY",
		"AT_KE002_SR_2011_INPUT_SB_MIGORI_COPY",
		"AT_KE001_SR_2011_VAR_SB_MIGORI_(2)",
		"AT_KE010_LR_2011_MAIZE_ROT_BUTERE"
	)
	keep <- !(r1$experiment_id %in% drop_trials) &
		r1$main_treatment != "Main treatment" &
		r1$replication_no != 0 &
		!(r1$main_treatment == "" & r1$sub_treatment_inoc == "" & r1$sub_treatment_fert == "")
	r1 <- r1[keep, ]

	# parse dates safely (zero year/month/day are missing)
	p_ok <- r1$planting_date_yyyy > 2000 & r1$planting_date_mm %in% 1:12 & r1$planting_date_dd %in% 1:31
	planting_date <- rep(NA_character_, nrow(r1))
	planting_date[p_ok] <- as.character(as.Date(paste(r1$planting_date_yyyy[p_ok], r1$planting_date_mm[p_ok], r1$planting_date_dd[p_ok], sep = "-")))

	hy <- r1$date_harvest_yyyy
	hy[r1$experiment_id == "AT_KE003_LR_2011_INPUT_SB_BUTULA" & hy == 0] <- 2011
	h_ok <- hy > 2000 & r1$date_harvest_mm %in% 1:12 & r1$date_harvest_dd %in% 1:31
	harvest_date <- rep(NA_character_, nrow(r1))
	harvest_date[h_ok] <- as.character(as.Date(paste(hy[h_ok], r1$date_harvest_mm[h_ok], r1$date_harvest_dd[h_ok], sep = "-")))

	# clean treatment labels
	y <- carobiner::fix_name(r1$main_treatment)
	y[grepl("lime|kenya|inoculated|sprayed", y, ignore.case = TRUE)] <- carobiner::fix_name(y[grepl("lime|kenya|inoculated|sprayed", y, ignore.case = TRUE)], "title")
	y <- carobiner::replace_values(y,
		c("GASIRIDA", "KK071", "KK072", "KK15", "KK8", "MAMESA", "NEWROSCOCO", "OKWODHO", "RWV2070", "UMUBANO", "Minus Lime", "Withou Lime"),
		c("Gasilida", "KK 071", "KK 072", "KK 15", "KK 8", "Mamesa", "Newrosecoco", "Okwodho", "RWV 2070", "Umubano", "Without Lime", "Without Lime")
	)

	si <- carobiner::fix_name(r1$sub_treatment_inoc)
	si[grepl("inoc", si, ignore.case = TRUE)] <- carobiner::fix_name(si[grepl("inoc", si, ignore.case = TRUE)], "title")
	si <- carobiner::replace_values(si, c("Inoculation", "Not Inociulated"), c("Inoculated", "Not Inoculated"))
	si <- gsub("KCL", "KCl", si)

	sf <- carobiner::fix_name(r1$sub_treatment_fert)
	sf <- carobiner::replace_values(sf, c("Gasirida", "Mac44"), c("Gasilida", "Mac 44"))
	sf[grepl("mac", sf, ignore.case = TRUE)] <- carobiner::fix_name(sf[grepl("mac", sf, ignore.case = TRUE)], "upper")
	sf[sf %in% c("MRP-DUST", "MRP-PALLET", "MRP-PALLETS")] <- "Phosphate rock"
	sf[sf %in% c("None", "NONE")] <- "none"
	sf <- carobiner::replace_values(sf,
		c("TSP/KCL", "TSP/KCL/Urea", "SYMPAL"),
		c("TSP/KCl", "TSP/KCl/urea", "sympal")
	)

	ft <- ifelse(si %in% c("TSP/KCl", "KCl"), si,
		ifelse(sf %in% c("DAP", "TSP", "TSP/KCl", "TSP/KCl/urea", "sympal", "none", "Phosphate rock"), sf, NA_character_))
	ft <- gsub("/", ";", ft)

	# Fertilizer rates (N2Africa Kenya protocol): P sources at 30 kg P/ha; KCl at 30 kg K/ha; urea 60 kg N/ha (2 splits)
	# DAP (18-46-0): 30 kg P/ha -> product = 30 * 2.29 / 0.46 -> 26.88 kg N/ha
	# Sympal (0-23-15 P2O5-K2O): 30 kg P/ha -> product = 30 * 2.29 / 0.23 -> 37.18 kg K/ha
	tot_DAP <- 30 * 2.29 / 0.46
	N_fert <- ifelse(grepl("urea", ft), 60, 0)
	N_fert[!is.na(ft) & ft == "DAP"] <- tot_DAP * 0.18
	P_fert <- ifelse(grepl("TSP|DAP|Phosphate rock|sympal", ft), 30, 0)
	K_fert <- ifelse(grepl("KCl", ft), 30, 0)
	K_fert[!is.na(ft) & ft == "sympal"] <- 30 * (0.15 / 1.2051) / (0.23 / 2.29)

	# inoculated appears in sub_treatment_inoc or in main_treatment (when sub_treatment_inoc holds fertilizer)
	is_inoc <- (!is.na(si) & si == "Inoculated") | (!is.na(y) & y == "Inoculated")
	not_inoc <- (!is.na(si) & si == "Not Inoculated") | (!is.na(y) & y == "Not Inoculated")
	inoc <- ifelse(is_inoc, TRUE, ifelse(not_inoc, FALSE, NA))

	# variety cleanup (names from publication)
	vv <- carobiner::fix_name(r1$variety)
	vv[grepl("kenya|umubano|gasir", vv, ignore.case = TRUE)] <- carobiner::fix_name(vv[grepl("kenya|umubano|gasir", vv, ignore.case = TRUE)], "title")
	vv[grepl("mac", vv, ignore.case = TRUE)] <- carobiner::fix_name(vv[grepl("mac", vv, ignore.case = TRUE)], "upper")
	vv[vv %in% c("saga", "Saga")] <- "SC Saga"
	vv <- carobiner::replace_values(vv,
		c("EAI3600", "Gasirida", "KK071", "KK072", "KK15", "KK8", "MAC44", "Maksoy 4M", "MAMESA", "Namsoy 2N",
		  "NEWROSCOCO", "OKWODHO", "RWV2070", "SB19", "Sequel", "Squire", "TGx-1987-62 F", "TGx1740-2F", "TGx1987-62F",
		  "TGx1987-6F", "TGx-1987-62F"),
		c("EAI 3600", "Gasilida", "KK 071", "KK 072", "KK 15", "KK 8", "MAC 44", "Maksoy", "Mamesa", "Namsoy",
		  "Newrosecoco", "Okwodho", "RWV 2070", "SB 19", "SC Sequel", "SC Squire", "TGx-1987-62F", "TGx 1740-2F",
		  "TGx 1987-62F", "TGx 1987-62F", "TGx 1987-62F")
	)
	vv <- gsub("x", "X", vv)

	# biomass samples are in g per area_biomass_sampling (0.45-0.75 m2); g/m2 * 10 = kg/ha
	b_area <- ifelse(r1$area_biomass_sampling > 0, r1$area_biomass_sampling, NA_real_)

	d1 <- data.frame(
		trial_id = r1$experiment_id,
		rep = as.integer(r1$replication_no),
		variety = vv,
		treatment = trimws(paste0("Main treatment: ", y, " | Fertilizer treatment: ", sf, " | Inoculant treatment: ", si)),
		inoculated = inoc,
		lime_used = ifelse(y == "With Lime", TRUE, ifelse(y == "Without Lime", FALSE, NA)),
		fungicide_used = ifelse(y == "Sprayed", TRUE, ifelse(y == "Not Sprayed", FALSE, NA)),
		planting_date = planting_date,
		harvest_date = harvest_date,
		fertilizer_type = ft,
		N_splits = ifelse(grepl("urea", ft), 2L, 0L),
		N_fertilizer = N_fert,
		P_fertilizer = P_fert,
		K_fertilizer = K_fert,
		yield = as.numeric(r1$grain_yield_ha_calc),
		fwy_residue = as.numeric(r1$tot_stover_yield_haulm_husks_calc),
		seed_weight = as.numeric(r1$dry_weight_100_seeds) * 10,
		dmy_roots = as.numeric(r1$root_dry_weight_roots_no_nodules) * 10 / b_area,
		dmy_total = (as.numeric(r1$above_ground_dry_biomass) + as.numeric(r1$root_dry_weight_roots_no_nodules) + as.numeric(r1$nodule_dry_weight)) * 10 / b_area
	)
	d1 <- d1[!is.na(d1$yield), ]

	# site metadata and elevation from soil_properties.csv
	d2 <- data.frame(
		trial_id = r2$experiment_id,
		country = "Kenya",
		location = carobiner::fix_name(sapply(strsplit(r2$action_site, "-"), \(i) i[1]), "title"),
		elevation = ifelse(as.numeric(r2$gps_altitude_dec) < -99, NA_real_, as.numeric(r2$gps_altitude_dec))
	)

	# gazetteer coordinates (source GPS latitudes have inverted signs north of the equator)
	geo <- data.frame(
		location = c("Bungoma", "Butere", "Butula", "Kakamega", "Kakamega South", "Kisumu West", "Migori", "Mumias", "Rarieda"),
		latitude = c(0.5635, 0.20694, 0.33796, 0.28422, 0.17124, -0.09170, -1.0634, 0.33474, -0.1760),
		longitude = c(34.56055, 34.49006, 34.3355, 34.75229, 34.7380, 34.6770, 34.4731, 34.48796, 34.3170),
		geo_from_source = FALSE
	)
	d2 <- merge(d2, geo, by = "location", all.x = TRUE)

	d <- merge(d1, d2, by = "trial_id", all.x = TRUE)

	d$crop <- NA_character_
	d$crop[grepl("_CB|_BB", d$trial_id)] <- "common bean"
	d$crop[grepl("_SB|rust|MAIZE_ROT", d$trial_id, ignore.case = TRUE)] <- "soybean"

	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$yield_part <- "seed"
	d$yield_isfresh <- NA

	# the records from Kenya are also in the compilation OTFXKE, that was partly made from Carob
	d$duplicate_in <- ifelse(d$country %in% "Kenya", "doi_10.7910_DVN_OTFXKE", NA)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
