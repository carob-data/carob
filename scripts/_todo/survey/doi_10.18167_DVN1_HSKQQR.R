# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# farm_workers: number of household members working in the fields, count (checked hh_size, farm_labour_hh)
# fallow_area: area of fallow land on the farm, ha (checked farmland, cropland)
# fallow_years: typical fallow duration practiced, years (checked crop_rotation)

carob_script <- function(path) {

"
Exploitations dans les zones cotonnières de Côte d'Ivoire, enquête 2014

Enquête dans les treize régions administratives où la culture du coton a été enregistrée lors de la campagne 2013-14. Enquête réalisée dans le cadre de l'étude \"MISSION D’OBSERVATION DES EXPLOITATIONS COTONNIERES EN CÔTE D’IVOIRE\" sous le CONTRAT N°970 FIRCA / TECHNOSERVE. Le rapport de l'étude, propriété du FIRCA (Abidjan, Côte d'Ivoire), est disponible sur demande à ce dernier.
"

	issues <- "
	NPK fertilizer grade is not stated in files or paper; elemental N/P/K computed for no-NPK farms (120 rows) and left NA where NPK was applied (319 rows).
	Individual village coordinates (263 villages) were not geocoded; sous-préfecture coordinates used instead.
	Net benefit (MARI_ha) is negative for 16 farmers where input credit exceeded cotton sales; kept as reported.
	"

	notes <- "
	439 cotton farmers across 13 regions of Côte d'Ivoire (2013-14 season, surveyed July-August 2014); Koné & Fok (2021), doi:10.1051/cagri/2020051.
	Uses Typo_base_data sheet of 000_group_perf_typo_data.xlsx; 000_regress_perf_data.xlsx is a subset of the same 439 farmers.
	Yield is seed cotton sold divided by company-measured cotton area (Rdt_frm_cotco); crop_price is Val_Y_total_sole / Qauntite_coton_total (225-250 XOF/kg).
	Input costs per ha are company input credits divided by cotton area; net_benefit is MARI_ha (crop_value minus input credit per ha).
	Georeferenced at sous-préfecture level (263 villages not individually geocoded): 52 GADM v4.1 adm4 centroids and 13 Wikipedia/GeoNames sub-prefecture seats.
	999 sentinels in fallow area (D2_S_jachère) and fallow duration (D3_Duree_jachère) recoded to NA (4 rows each).
	Missing: Planting and harvest dates (only crop year 2013 and unlabelled sowing-decade code), yield_moisture, and elemental N/P/K rates for NPK-treated farms are unavailable.
	Not processed: 000_regress_perf_data.xlsx: subset and recoded versions of variables already in 000_group_perf_typo_data.xlsx.
	Not processed: Farmer-stated cotton area, yield, and fertilizer doses (company credit/sales records used instead).
	Not processed: Attitude, opinion, knowledge, training, group-status, and demographic breakdown columns in Typo_base_data.
	Not processed: List_variables_perf.xlsx, List_variables_typo.xlsx, and Readme.txt: codebooks and documentation.
	"

	uri <- "doi:10.18167/DVN1/HSKQQR"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIRAD",
		publication = "doi:10.1051/cagri/2020051",
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield;crop_price;crop_value;net_benefit",
		carob_LLM = "Gemini 4 Neon",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_completion = 55,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "000_group_perf_typo_data.xlsx"]

	# Farmer typology and cotton performance table (439 households)
	r1 <- carobiner::read.excel(f1, sheet="Typo_base_data")

	sex_map <- c(Homme="male", Femme="female")
	edu_map <- c(Analphabete="none", Primaire="primary", Secondaire="secondary", "Lycée"="high school", Autre="other")
	herb_map <- c(Oui=TRUE, Souvent=TRUE, Non=FALSE)

	d1 <- data.frame(
		trial_id = trimws(as.character(r1$Paysan_ID)),
		hhid = trimws(as.character(r1$Paysan_ID)),
		country = "Côte d'Ivoire",
		raw_sp = trimws(as.character(r1$`Ss_pref_nom_harmonisé`)),
		location = carobiner::fix_name(trimws(as.character(r1$Village)), "title"),
		survey_year = as.integer(r1$Nian),
		interview_date = "2014",
		planting_date = as.character(as.integer(r1$Nian_culture)),
		sex = unname(sex_map[trimws(as.character(r1$A7_Genre))]),
		age = as.numeric(r1$A8_Age),
		education = unname(edu_map[trimws(as.character(r1$CE_Nivo_classe))]),
		hh_size = as.numeric(r1$`Nb_fam_mber_renseignés_f`),
		farm_workers = as.numeric(r1$C3_Nb_mber_infield),
		farmland = as.numeric(r1$A15_Surf_tot),
		field_size = as.numeric(r1$Surface_coton_2013),
		crop = "cotton",
		yield = as.numeric(r1$Rdt_frm_cotco),
		yield_part = "seed",
		crop_amount_sold = as.numeric(r1$Qauntite_coton_total),
		crop_value = as.numeric(r1$Val_Y_total_ha),
		crop_price = as.numeric(r1$Val_Y_total_sole) / as.numeric(r1$Qauntite_coton_total),
		variable_cost = (as.numeric(r1$Credit_uree) + as.numeric(r1$Credit_NPK) +
			as.numeric(r1$Credit_insecticide) + as.numeric(r1$Credit_herbicide)) / as.numeric(r1$Surface_coton_2013),
		net_benefit = as.numeric(r1$MARI_ha),
		currency = "XOF",
		fertilizer_amount = as.numeric(r1$dose_uree_theorik) + as.numeric(r1$dose_npk_theorik),
		fertilizer_cost = (as.numeric(r1$Credit_uree) + as.numeric(r1$Credit_NPK)) / as.numeric(r1$Surface_coton_2013),
		OM_used = as.logical(r1$L2_F_O_tjs),
		herbicide_used = unname(herb_map[trimws(as.character(r1$L52_utilise_herbi))]),
		herbicide_cost = as.numeric(r1$cout_herbi_ha),
		insecticide_times = as.integer(r1$L68_Nb_traitmt_13),
		insecticide_cost = as.numeric(r1$Credit_insecticide) / as.numeric(r1$Surface_coton_2013),
		weeding_times = as.integer(r1$L61_Nb_sarcla_2013),
		cooperative_member = as.numeric(r1$I2_Nb_group_affili) > 0,
		credit_access = as.numeric(r1$total_credit_sole) > 0,
		animal = "cattle",
		heads = as.numeric(r1$B14_Nb_bovins),
		fallow_area = as.numeric(r1$`D2_S_jachère`),
		fallow_years = as.numeric(r1$`D3_Duree_jachère`)
	)

	# 999 is a missing-value sentinel in fallow columns (4 rows each)
	d1$fallow_area[d1$fallow_area == 999] <- NA_real_
	d1$fallow_years[d1$fallow_years == 999] <- NA_real_

	# Derive fertilizer_used, fertilizer_type, and elemental N/P/K where NPK (unknown grade) was not applied
	urea_kg_ha <- as.numeric(r1$dose_uree_theorik)
	npk_kg_ha <- as.numeric(r1$dose_npk_theorik)
	has_urea <- urea_kg_ha > 0
	has_npk <- npk_kg_ha > 0
	d1$fertilizer_used <- has_urea | has_npk
	d1$fertilizer_type <- ifelse(has_urea & has_npk, "urea; NPK",
		ifelse(has_urea, "urea", ifelse(has_npk, "NPK", "none")))
	# Urea is 46% N; elemental N/P/K are exact for no-fertilizer (103) and urea-only (17) farms, NA where NPK of unknown grade was used (319)
	d1$N_fertilizer <- ifelse(has_npk, NA_real_, urea_kg_ha * 0.46)
	d1$P_fertilizer <- ifelse(has_npk, NA_real_, 0)
	d1$K_fertilizer <- ifelse(has_npk, NA_real_, 0)
	d1$insecticide_used <- d1$insecticide_times > 0
	d1$weeding_done <- d1$weeding_times > 0
	d1$on_farm <- TRUE
	d1$is_survey <- TRUE
	d1$geo_from_source <- FALSE

	# Sous-préfecture lookup reconciled to GADM v4.1 (52 GADM adm4 centroids + 13 Wikipedia/GeoNames sub-prefecture seats verified inside GADM)
	dgeo <- data.frame(
		raw_sp = c(
			"BOOKO", "BOROTOU", "OUANINOU", "BOUNDIALI", "GANAONI", "KASSERE", "SIEMPURGO",
			"GBON", "KOLIA", "KOUTO", "TENGRELA", "YAMOUSSOUKRO", "KONGASSO", "BOUANDOUGOU",
			"DIANRA", "MANKONO", "SARHALA", "TIENINGBOUE", "GOULIA", "KANIASSO", "MINIGNAN",
			"SOKORO", "TIENKO", "BODOKRO", "ARIKOKAHA", "BADIKAHA", "NIAKARAMADOUGOU",
			"NIEDIEKAHA", "TAFIRE", "TORTIYA", "BAZRA-NATTIS", "VAVOUA", "BAKO",
			"DIOULATIEDOUGOU", "GBONGAHA", "ODIENNE", "TIEME", "SAMATIGUILA", "SEGUELON",
			"BOUAFLE", "ZUENOULA", "BORON", "DIKODOUGOU", "KANOROBA", "KARAKORO",
			"KOMBORODOUGOU", "KORHOGO", "NAPIELEDOUGOU", "NIOFOIN", "SIRASSO",
			"TIORONIARADOUGOU", "BOUGOU", "KATIALI", "M'BENGUE", "SINEMATIALI",
			"FERKESSEDOUGOU", "KONG", "DIAWALA", "NIELLE", "OUANGOLODOUGOU",
			"FADIADOUGOU", "KANI", "MORONDO", "WOROFLA", "SEGUELA"
		),
		adm1 = c(
			"Woroba", "Woroba", "Woroba", "Savanes", "Savanes", "Savanes", "Savanes",
			"Savanes", "Savanes", "Savanes", "Savanes", "Yamoussoukro", "Woroba", "Woroba",
			"Woroba", "Woroba", "Woroba", "Woroba", "Denguélé", "Denguélé", "Denguélé",
			"Denguélé", "Denguélé", "Vallée du Bandama", "Vallée du Bandama", "Vallée du Bandama", "Vallée du Bandama",
			"Vallée du Bandama", "Vallée du Bandama", "Vallée du Bandama", "Sassandra-Marahoué", "Sassandra-Marahoué", "Denguélé",
			"Denguélé", "Denguélé", "Denguélé", "Denguélé", "Denguélé", "Denguélé",
			"Sassandra-Marahoué", "Sassandra-Marahoué", "Savanes", "Savanes", "Savanes", "Savanes",
			"Savanes", "Savanes", "Savanes", "Savanes", "Savanes",
			"Savanes", "Savanes", "Savanes", "Savanes", "Savanes",
			"Savanes", "Savanes", "Savanes", "Savanes", "Savanes",
			"Woroba", "Woroba", "Woroba", "Woroba", "Woroba"
		),
		adm2 = c(
			"Bafing", "Bafing", "Bafing", "Bagoué", "Bagoué", "Bagoué", "Bagoué",
			"Bagoué", "Bagoué", "Bagoué", "Bagoué", "Yamoussoukro", "Béré", "Béré",
			"Béré", "Béré", "Béré", "Béré", "Folon", "Folon", "Folon",
			"Folon", "Folon", "Gbeke", "Hambol", "Hambol", "Hambol",
			"Hambol", "Hambol", "Hambol", "Haut-Sassandra", "Haut-Sassandra", "Kabadougou",
			"Kabadougou", "Kabadougou", "Kabadougou", "Kabadougou", "Kabadougou", "Kabadougou",
			"Marahoué", "Marahoué", "Poro", "Poro", "Poro", "Poro",
			"Poro", "Poro", "Poro", "Poro", "Poro",
			"Poro", "Poro", "Poro", "Poro", "Poro",
			"Tchologo", "Tchologo", "Tchologo", "Tchologo", "Tchologo",
			"Worodougou", "Worodougou", "Worodougou", "Worodougou", "Worodougou"
		),
		adm3 = c(
			"Koro", "Koro", "Ouaninou", "Boundiali", "Boundiali", "Boundiali", "Boundiali",
			"Kouto", "Kouto", "Kouto", "Tengréla", "Yamoussoukro", "Kounahiri", "Mankono",
			"Dianra", "Mankono", "Mankono", "Mankono", "Kaniasso", "Kaniasso", "Minignan",
			"Minignan", "Minignan", "Béoumi", "Niakarmadougou", "Niakarmadougou", "Niakarmadougou",
			"Niakarmadougou", "Niakarmadougou", "Niakarmadougou", "Vavoua", "Vavoua", "Odienné",
			"Odienné", "Seguelon", "Odienné", "Odienné", "Samatiguila", "Madinani",
			"Bouaflé", "Zuénoula", "Dikodougou", "Dikodougou", "Korhogo", "Korhogo",
			"Korhogo", "Korhogo", "Korhogo", "Korhogo", "Korhogo",
			"Korhogo", "M'bengue", "Korhogo", "M'bengue", "Sinematiali",
			"Ferkessedougou", "Kong", "Ouangolodougou", "Ouangolodougou", "Ouangolodougou",
			"Kani", "Kani", "Kani", "Séguéla", "Séguéla"
		),
		adm4 = c(
			"Booko", "Borotou", "Ouaninou", "Boundiali", "Boundiali", "Kassere", "Boundiali",
			"Gbon", "Kolia", "Kouto", "Tengréla", "Yamoussoukro", "Kongasso", "Tieningboue",
			"Dianra", "Mankono", "Sarhala", "Tieningboue", "Goulia", "Kaniasso", "Minignan",
			"Minignan", "Tienko", "Bodokro", "Niakarmadougou", "Tafiere", "Niakarmadougou",
			"Niakarmadougou", "Tafiere", "Tortiya", "Vavoua", "Vavoua", "Bako",
			"Dioulatiedougou", "Gbongaha", "Odienné", "Tieme", "Samatiguila", "Seguelon",
			"Bouafle", "Zuénoula", "Dikodougou", "Dikodougou", "Sirasso", "Karakoro",
			"Komborodougou", "Korhogo", "Napieoledougou", "Niofoin", "Sirasso",
			"Tioroniaradougou", "M'bengue", "Niofoin", "M'bengue", "Sinematiali",
			"Ferkessedougou", "Kong", "Diawala", "Nielle", "Ouangolodougou",
			"Morondo", "Kani", "Morondo", "Worofla", "Séguéla"
		),
		latitude = c(
			8.8990, 8.6352, 8.2391, 9.3773, 9.2850, 9.8494, 9.5167,
			9.9695, 9.8591, 10.0405, 10.4727, 6.8081, 7.7899, 8.2167,
			8.8158, 8.0448, 8.4659, 8.3252, 10.0700, 9.9020, 10.0767,
			10.1964, 10.2555, 7.9260, 8.7833, 9.2028, 8.6900,
			8.9361, 9.1732, 8.7000, 7.6083, 7.4275, 9.0310,
			8.9378, 9.3622, 9.6395, 9.5228, 9.8558, 9.1451,
			7.1242, 7.4758, 8.6939, 8.8767, 9.1049, 9.4119,
			9.3749, 9.5855, 9.0625, 9.6006, 9.1342,
			9.3324, 10.2228, 9.8212, 10.0659, 9.5367,
			9.7052, 9.1866, 9.9919, 10.2212, 10.0775,
			8.7000, 8.4999, 8.8424, 8.2948, 8.0482
		),
		longitude = c(
			-7.7553, -7.6097, -7.8652, -6.5407, -6.3229, -6.2041, -6.2000,
			-6.5391, -6.6656, -6.4129, -6.4774, -5.3140, -6.0846, -5.6667,
			-6.2780, -6.0743, -6.1465, -5.7080, -7.1321, -7.4875, -7.8112,
			-7.8352, -7.4982, -5.4554, -5.2000, -5.1693, -5.2450,
			-5.1760, -5.2024, -5.6029, -6.5215, -6.6893, -7.5205,
			-7.2832, -7.1386, -7.6129, -7.3451, -7.5952, -6.9149,
			-5.6872, -6.1508, -5.9707, -5.8402, -6.1249, -5.5315,
			-5.4302, -5.6853, -5.6033, -6.0066, -6.0704,
			-5.7116, -5.8657, -5.9330, -6.0036, -5.3985,
			-5.0376, -4.4651, -5.5128, -5.6015, -5.1836,
			-6.6167, -6.6076, -6.6812, -6.9285, -6.5117
		),
		geo_uncertainty = c(
			30900, 41500, 32800, 58400, 10000, 31000, 10000,
			30200, 45900, 32000, 43000, 33700, 20900, 10000,
			54200, 49200, 31000, 54600, 70300, 26300, 36500,
			10000, 32900, 31100, 10000, 10000, 56600,
			10000, 44600, 26000, 10000, 76200, 47800,
			53400, 33400, 44500, 21100, 13600, 29400,
			49200, 48900, 10000, 45100, 10000, 13200,
			16300, 35500, 40900, 41200, 41100,
			17800, 10000, 10000, 57000, 21600,
			45200, 97800, 57200, 34400, 34500,
			10000, 30400, 42500, 38900, 37900
		),
		geo_source = c(
			"GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid", "Wikipedia/GeoNames sub-prefecture seat", "GADM v4.1 adm4 centroid", "Wikipedia/GeoNames sub-prefecture seat",
			"GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid", "Wikipedia/GeoNames sub-prefecture seat",
			"GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid",
			"Wikipedia/GeoNames sub-prefecture seat", "GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid", "Wikipedia/GeoNames sub-prefecture seat", "Wikipedia/GeoNames sub-prefecture seat", "GADM v4.1 adm4 centroid",
			"Wikipedia/GeoNames sub-prefecture seat", "GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid", "Wikipedia/GeoNames sub-prefecture seat", "GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid",
			"GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid",
			"GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid", "Wikipedia/GeoNames sub-prefecture seat", "GADM v4.1 adm4 centroid", "Wikipedia/GeoNames sub-prefecture seat", "GADM v4.1 adm4 centroid",
			"GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid",
			"GADM v4.1 adm4 centroid", "Wikipedia/GeoNames sub-prefecture seat", "Wikipedia/GeoNames sub-prefecture seat", "GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid",
			"GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid",
			"Wikipedia/GeoNames sub-prefecture seat", "GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid", "GADM v4.1 adm4 centroid"
		)
	)

	d <- merge(d1, dgeo, by="raw_sp", all.x=TRUE, sort=FALSE)
	d$raw_sp <- NULL
	stopifnot(nrow(d) == nrow(r1), !anyDuplicated(d$hhid), !anyNA(d$latitude))

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
