# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# tillage_category: 2022 wheat tillage and residue category as recorded (checked terminag land_prep_method).
# seeder_type: specific direct/conservation seeder used (checked terminag planting_implement).
# border_observation: 2022 field-border weed/burning visual groundtruth (checked terminag weed_severity).

carob_script <- function(path) {

"
Plot-level datasets for groundtruthing and satellite detection of tillage operations, Punjab (India)

The intensive, irrigated rice-wheat systems of the northwestern Indo-Gangetic Plains (NW IGP) are associated with the widespread burning of excess rice residue that cannot be otherwise disposed-off within the limited turn-around time. The second-generation direct seeders (SGDS) for wheat sowing, such as Happy Seeder, facilitate sowing under heavy stubble conditions, and thereby avoid the need for residue burning. The plot level datasets were constructed twice (for 2021 and 2022 Rabi seasons) for identifying tillage types and residue burning through remote sensing. These datasets were not from the same set of farmers, and the plot selection was not random.
"

	issues <- "
	Three 2022 plots have undefined Kharif_Crop codes (0 and 23); left NA in previous_crop.
	2021 HH_head_gender uses code 2 (not 0 as in codebook) for the 2 female heads.
	2021 groundwater_depth (30-180) is stored as reported in m per questionnaire, though farmers may report feet.
	"

	notes <- "
	Plot-level groundtruth surveys of wheat tillage and rice residue burning in Punjab, India (rabi 2021 and 2022).
	Plot areas and landholdings converted from acres to ha (1 acre = 0.4046863 ha).
	GPS coordinates are rounded to 0.01 degrees (geo_uncertainty = 750 m); 2022 trailing empty row dropped.
	District Nawanshar mapped to GADM 4.1 Shahid Bhagat Singh Nagar; all coordinates fall within Punjab.
	Code 14/16 in HH_head_edu mapped to education levels; Code 4 seed source 6 is listed as both University and NGO.
	Not processed: Household caste, straw spreader flag, off-plot residue burning, laser/conventional leveling after 2018, and KVK/cooperative meeting flags.
	Not processed: Total rice/wheat/fallow farm areas, number of wheat plots, spring crop flags, previous kharif sowing/harvest dates, and tube-well count.
	Not processed: 2022 recall of 2021 tillage/passes, enumerator residue visibility notes, corner GPS coordinates, and free-text comments.
	Not processed: Questionnaire PDFs (used for code definitions only).
	"

	uri <- "hdl:11529/10548905"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = "SPIA",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "land_prep_method;previous_crop_burnt;residue_prevcrop_used",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 75,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "Punjab_plot_owner_2021 No PII.xlsx"]
	f2 <- ff[basename(ff) == "Punjab_Plot_Owner_2022 No PII.xlsx"]

	# 2021 rabi plot-owner survey main sheet
	r1 <- carobiner::read.excel(f1, sheet="Main sheet", col_types="text")
	# 2022 rabi plot-owner survey main sheet
	r2 <- carobiner::read.excel(f2, sheet="Main_data", col_types="text")

	acre_ha <- 0.4046863
	kharif_map <- c("1"="rice", "2"="rice", "3"="wheat", "4"="maize", "5"="sorghum",
		"8"="mustard", "9"="soybean", "10"="groundnut", "18"="potato")
	edu_map <- c(
		"0"="none", "1"="grade 1", "2"="grade 2", "3"="grade 3", "4"="grade 4",
		"5"="grade 5", "6"="grade 6", "7"="grade 7", "8"="grade 8", "9"="grade 9",
		"10"="grade 10", "11"="grade 11", "12"="grade 12", "13"="incomplete bachelor",
		"14"="bachelor", "15"="incomplete master", "16"="master or above"
	)
	rel_map <- c("0"="none", "1"="sikh", "2"="hindu", "3"="muslim", "4"="christian")
	seed_map <- c("0"="own", "1"="other farmers in village", "2"="farmers from other village",
		"3"="cooperative", "4"="KVK", "5"="government extension", "6"="university or ngo",
		"7"="private dealer", "8"="seed company")
	irri_map <- c("1"="river", "2"="pond", "3"="canal", "4"="groundwater", "5"="groundwater", "6"="groundwater")
	well_map <- c("4"="hand-dug well", "5"="tube well", "6"="tube well")
	soil_map <- c("1"="sand", "2"="loam", "3"="clay")
	slope_map <- c("1"="flat", "2"="medium slope", "3"="steep slope")

	d1 <- data.frame(
		country = "India",
		adm1 = "Punjab",
		adm2 = carobiner::fix_name(gsub("_", " ", trimws(r1$District_name)), "title"),
		location = carobiner::fix_name(gsub("_", " ", trimws(r1$Village_name)), "title"),
		hhid = paste0("2021_", trimws(r1$Farmer_id)),
		trial_id = paste0("2021_", trimws(r1$Farmer_id)),
		survey_year = 2021L,
		season = "rabi",
		interview_date = as.character(as.Date(as.numeric(r1$Interview_date), origin="1899-12-30")),
		age = as.numeric(r1$HH_head_age),
		sex = ifelse(r1$HH_head_gender == "1", "male", ifelse(r1$HH_head_gender == "2", "female", NA_character_)),
		education = unname(edu_map[trimws(r1$HH_head_edu)]),
		religion = unname(rel_map[trimws(r1$HH_religion)]),
		hh_size = as.numeric(r1$HH_member_num),
		cropland_owned = as.numeric(r1$Total_cultivable_own_land) * acre_ha,
		cropland_rentedin = as.numeric(r1$Total_leased_in_land) * acre_ha,
		cropland_rentedout = as.numeric(r1$Total_leased_out_land) * acre_ha,
		crop = "wheat",
		variety = gsub("\\s*/\\s*", "; ", trimws(r1$Wheat_var_name)),
		planting_date = as.character(as.Date(as.numeric(r1$Wheat_sowing_date), origin="1899-12-30")),
		seed_source = unname(seed_map[trimws(r1$Wheat_seedsource)]),
		field_size = as.numeric(r1$Large_wheat_Plot) * acre_ha,
		field_distance = as.numeric(r1$Dist_wheat_Plot),
		previous_crop = unname(kharif_map[trimws(r1$Kha_crop_name)]),
		previous_crop_burnt = ifelse(r1$Burnt_kha_resi_in_Plot == "1", TRUE,
			ifelse(r1$Burnt_kha_resi_in_Plot == "0", FALSE, NA)),
		residue_prevcrop_used = r1$Plot_crop_residue_mulching == "1",
		irrigated = TRUE,
		irrigation_number = as.integer(r1$Num_irri_wheat),
		irrigation_source = unname(irri_map[trimws(r1$Irri_main_source_wheat)]),
		well_type = unname(well_map[trimws(r1$Irri_main_source_wheat)]),
		groundwater_depth = as.numeric(r1$Depth_water_table),
		soil_texture = unname(soil_map[trimws(r1$Soil_type)]),
		land_form = unname(slope_map[trimws(r1$Soil_slope)]),
		soil_constraint = ifelse(r1$Soil_salinity == "1" & r1$Soil_acidity == "1", "saline; acidic",
			ifelse(r1$Soil_salinity == "1", "saline",
			ifelse(r1$Soil_acidity == "1", "acidic", "none"))),
		latitude = as.numeric(r1$Plot_GPS_centre_gps_Lat),
		longitude = as.numeric(r1$Plot_GPS_center_gps_Long),
		elevation = as.numeric(r1[["Plot_center_gps-altitude"]]),
		geo_from_source = TRUE,
		geo_uncertainty = 750,
		geo_source = "survey GPS rounded to 0.01 degrees",
		on_farm = TRUE,
		is_survey = TRUE
	)
	d1$land_prep_method <- ifelse(r1$Plot_use_rotavator_tillage == "1", "rotovating",
		ifelse(r1$Plot_used_sup_seeder == "1", "reduced tillage",
		ifelse(r1$Plot_used_hs == "1" | r1$Plot_conven_zero_till_drill == "1", "none",
		ifelse(r1$Plot_used_seed_drill == "1" | r1$Plot_tilled_once == "1", "conventional", NA_character_))))
	d1$land_prep_implement <- ifelse(r1$Plot_use_rotavator_tillage == "1", "rotovator", NA_character_)
	d1$planting_implement <- ifelse(r1$Plot_used_hs == "1" | r1$Plot_used_sup_seeder == "1" |
		r1$Plot_conven_zero_till_drill == "1", "direct seeder",
		ifelse(r1$Plot_used_seed_drill == "1", "seed drill", NA_character_))
	d1$seeder_type <- apply(
		cbind(
			ifelse(r1$Plot_used_hs == "1", "happy seeder", NA_character_),
			ifelse(r1$Plot_used_sup_seeder == "1", "super seeder", NA_character_),
			ifelse(r1$Plot_conven_zero_till_drill == "1", "zero tillage drill", NA_character_),
			ifelse(r1$Plot_used_seed_drill == "1", "seed drill", NA_character_)
		), 1, function(v) { v <- v[!is.na(v)]; if (length(v) == 0) NA_character_ else paste(v, collapse="; ") }
	)

	# Drop empty trailing summary row in 2022 sheet (Interview_id_new is NA, GPS are 0)
	ok2 <- !is.na(r2$Interview_id_new)
	mon_map <- c(Oct=10L, Nov=11L)
	till2 <- trimws(r2[["Till_ Category _Wheat _2022"]][ok2])
	pref2 <- sub("_.*$", "", till2)
	resi_map <- c(
		"cat-1_Most_(>75%)"="most (>75%)",
		"cat-2_Half"="half",
		"cat-3_Less_than_half"="less than half"
	)
	obs_map <- c(
		"Healthy_weeds"="healthy weeds",
		"Weeds_cleared"="weeds cleared",
		"Weeds_charred"="weeds charred",
		"Weed_charred"="weeds charred"
	)

	d2 <- data.frame(
		country = "India",
		adm1 = "Punjab",
		adm2 = carobiner::fix_name(gsub("_", " ", trimws(r2$District_name[ok2])), "title"),
		location = carobiner::fix_name(gsub("_", " ", trimws(r2$Village_name[ok2])), "title"),
		hhid = paste0("2022_", trimws(r2$Interview_id_new[ok2])),
		trial_id = paste0("2022_", trimws(r2$Interview_id_new[ok2])),
		survey_year = 2022L,
		season = "rabi",
		interview_date = as.character(as.Date(as.numeric(r2$Date_interview[ok2]), origin="1899-12-30")),
		crop = "wheat",
		planting_date = sprintf("2022-%02d-%02d",
			unname(mon_map[trimws(r2[["Wheat _Sowing_ Month"]][ok2])]),
			as.integer(r2[["Wheat _Sowing_ Date"]][ok2])),
		field_size = as.numeric(r2[["Plot_ size"]][ok2]) * acre_ha,
		previous_crop = unname(kharif_map[trimws(r2[["Kharif_ Crop"]][ok2])]),
		land_prep_method = ifelse(pref2 == "CT", "conventional",
			ifelse(pref2 == "ZT", "none", ifelse(pref2 == "SS", "reduced tillage", NA_character_))),
		planting_implement = ifelse(pref2 %in% c("ZT", "SS"), "direct seeder", NA_character_),
		seeder_type = ifelse(pref2 == "SS", "super seeder",
			ifelse(pref2 == "ZT", "zero tillage drill or happy seeder", NA_character_)),
		tillage_category = gsub("[-_]", " ", till2),
		land_prep_times = as.integer(r2[["Num_ of _tillage_ 2022"]][ok2]),
		residue_prevcrop_used = grepl("keeping_residues", till2),
		previous_crop_residue_management = unname(resi_map[trimws(r2[["Resi_ percentag_ Rabi _2022"]][ok2])]),
		border_observation = unname(obs_map[trimws(r2$Plot_observations[ok2])]),
		latitude = as.numeric(r2$Inside_plot_GPS_Lat[ok2]),
		longitude = as.numeric(r2$Inside_plot_GPS_Long[ok2]),
		elevation = as.numeric(r2$Inside_plot_GPS_altitude[ok2]),
		geo_from_source = TRUE,
		geo_uncertainty = 750,
		geo_source = "survey GPS rounded to 0.01 degrees",
		on_farm = TRUE,
		is_survey = TRUE
	)
	# Reconcile Nawanshar to official GADM 4.1 district name
	d2$adm2[d2$adm2 == "Nawanshar"] <- "Shahid Bhagat Singh Nagar"

	d <- carobiner::bindr(d1, d2)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
