# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# seeder_type: machine used for sowing in residue: happy seeder, super seeder, zero tillage drill (checked: planting_implement)

carob_script <- function(path) {

"
Plot-level datasets for groundtruthing and satellite detection of tillage operations, Punjab (India)

The intensive, irrigated rice-wheat systems of the northwestern Indo-Gangetic Plains (NW IGP) are associated with the widespread burning of excess rice residue that cannot be otherwise disposed-off within the limited turn-around time. The second-generation direct seeders (SGDS) for wheat sowing, such as Happy Seeder, facilitate sowing under heavy stubble conditions, and thereby avoid the need for residue burning. The objective of the study is to test the causal relationship between Happy Seeder diffusion and reduction in residue burning and, ultimately, reduction in air pollution in the NW IGP. We draw on data from remote sensing, a systematic review of literature, existing primary datasets, and new surveys among farm-households, service providers, and village elders. The estimated reduction in air pollution due to the technology diffusion will then be converted to savings in human health costs. As part of this study, we aim to study the village characteristics and do groundtruthing for remote sensing of plots where SGDS has adopted. The plot level datasets were constructed twice (for 2021 and 2022 Rabi seasons) for identifying tillage types and residue burning through remote sensing. These datasets were not from the same set of farmers, and the plot selection was not random.
"

issues <- "
	There is no yield. The main use is to verify satellite images of tillage and burning of residue.
	The depth of the water table (30 to 180) is in m according to the questionnaire but is more likely in feet; not used.
	2021 has gender code 2 for two household heads; assumed to be female.
	Three plots in 2022 have an unknown code for the previous crop.
	In 2021 several plots have a combination of tillage and zero tillage machines.
"

notes <- "
	The largest wheat plot of farmers in Punjab. The farmers in 2021 (262) and 2022 (426) are not the same.
	'2021' is the season 2021-22 and '2022' the season 2022-23.
	land_prep_method is 'none' for zero tillage drills and happy seeders and 'reduced tillage' for super seeders.
	Areas are in acres. A household head of 5006 years old was set to NA.
	Coordinates have two decimals; they are of the center of the plot.
	Nawanshar is Shahid Bhagat Singh Nagar in GADM 4.1.
	NOT PROCESSED: caste, religion, areas of rice and fallow, levelling, water table, coordinates of the corners of the plots.
	NOT PROCESSED: tillage in 2021 of the plots in the 2022 survey, visual assessment of weeds and residue, comments.
	MISSING: yield, fertilizer; the 2022 survey does not have the variety.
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
		response_vars = "none",
		carob_contributor = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 85
	)

	r1 <- carobiner::read.excel(ff[basename(ff) == "Punjab_plot_owner_2021 No PII.xlsx"], sheet="Main sheet")
	r2 <- carobiner::read.excel(ff[basename(ff) == "Punjab_Plot_Owner_2022 No PII.xlsx"], sheet="Main_data")
	names(r2) <- gsub(" ", "", names(r2))
	r2 <- r2[!is.na(r2$Interview_id_new), ]

	acre <- 0.4046863
	crops <- c("1"="rice", "2"="rice", "3"="wheat", "4"="maize", "9"="soybean")

	zt <- r1$Plot_used_hs == 1 | r1$Plot_conven_zero_till_drill == 1
	machines <- data.frame(r1$Plot_used_hs == 1, r1$Plot_used_sup_seeder == 1, r1$Plot_conven_zero_till_drill == 1)
	names(machines) <- c("happy seeder", "super seeder", "zero tillage drill")

	d1 <- data.frame(
		adm2 = r1$District_name,
		location = r1$Village_name,
		hhid = paste0("2021-", r1$Farmer_id),
		interview_date = as.character(as.Date(r1$Interview_date)),
		age = ifelse(r1$HH_head_age > 100, NA, r1$HH_head_age),
		sex = c("male", "female")[r1$HH_head_gender],
		education_years = as.integer(ifelse(r1$HH_head_edu > 12, NA, r1$HH_head_edu)),
		hh_size = r1$HH_member_num,
		cropland_owned = r1$Total_cultivable_own_land * acre,
		cropland_rentedin = r1$Total_leased_in_land * acre,
		cropland_rentedout = r1$Total_leased_out_land * acre,
		variety = gsub(" ?/ ?", ";", r1$Wheat_var_name),
		planting_date = as.character(as.Date(r1$Wheat_sowing_date)),
		seed_source = c("own production", "other farmers in village", "other farmers", "cooperative", "KVK", "government extension",
			"university or NGO", "private dealer", "seed company")[r1$Wheat_seedsource + 1],
		field_size = r1$Large_wheat_Plot * acre,
		field_distance = r1$Dist_wheat_Plot,
		previous_crop = crops[as.character(r1$Kha_crop_name)],
		previous_crop_burnt = c(FALSE, TRUE, NA)[r1$Burnt_kha_resi_in_Plot + 1],
		residue_prevcrop_used = r1$Plot_crop_residue_mulching == 1,
		irrigated = TRUE,
		irrigation_number = as.integer(r1$Num_irri_wheat),
		irrigation_source = c("river", "pond", "canal", "groundwater", "groundwater", "groundwater")[r1$Irri_main_source_wheat],
		soil_texture = c("sand", "loam", "clay")[r1$Soil_type],
		land_form = c("level", "medium slope", "steep slope")[r1$Soil_slope],
		soil_constraint = ifelse(r1$Soil_salinity == 1, "saline", ifelse(r1$Soil_acidity == 1, "acidic", "none")),
		latitude = r1$Plot_GPS_centre_gps_Lat,
		longitude = r1$Plot_GPS_center_gps_Long,
		elevation = r1[["Plot_center_gps-altitude"]],
		land_prep_method = ifelse(r1$Plot_use_rotavator_tillage == 1, "rotovating", ifelse(r1$Plot_used_sup_seeder == 1, "reduced tillage",
			ifelse(zt, "none", ifelse((r1$Plot_used_seed_drill == 1) | (r1$Plot_tilled_once == 1), "conventional", NA)))),
		planting_implement = ifelse(zt | (r1$Plot_used_sup_seeder == 1), "direct seeder", ifelse(r1$Plot_used_seed_drill == 1, "seed drill", NA)),
		seeder_type = apply(machines, 1, function(i) paste(names(machines)[i], collapse=";"))
	)
	d1$seeder_type[d1$seeder_type == ""] <- NA

	tillage <- substr(r2$Till_Category_Wheat_2022, 1, 2)
	comments <- tolower(gsub(" ", "", r2$comments))
	d2 <- data.frame(
		adm2 = gsub("Nawanshar", "Shahid Bhagat Singh Nagar", r2$District_name),
		location = r2$Village_name,
		hhid = paste0("2022-", r2$Interview_id_new),
		interview_date = as.character(as.Date(r2$Date_interview)),
		planting_date = paste0("2022-", ifelse(r2$Wheat_Sowing_Month == "Oct", "10-", "11-"), sprintf("%02d", r2$Wheat_Sowing_Date)),
		field_size = r2$Plot_size * acre,
		previous_crop = crops[as.character(r2$Kharif_Crop)],
		land_prep_method = c(CT="conventional", ZT="none", SS="reduced tillage")[tillage],
		land_prep_times = as.integer(r2$Num_of_tillage_2022),
		planting_implement = c(ZT="direct seeder", SS="direct seeder")[tillage],
		seeder_type = ifelse(tillage == "SS", "super seeder", ifelse(tillage == "ZT" & grepl("happyseeder", comments), "happy seeder",
			ifelse(tillage == "ZT" & grepl("zt|zerod", comments), "zero tillage drill", NA))),
		residue_prevcrop_used = grepl("keeping", r2$Till_Category_Wheat_2022),
		latitude = r2$Inside_plot_GPS_Lat,
		longitude = r2$Inside_plot_GPS_Long,
		elevation = r2$Inside_plot_GPS_altitude
	)

	d <- carobiner::bindr(d1, d2)
	d$adm2 <- gsub("_", " ", d$adm2)
	d$location <- carobiner::fix_name(gsub("_", " ", d$location), "title")
	d$trial_id <- d$hhid
	d$country <- "India"
	d$adm1 <- "Punjab"
	d$crop <- "wheat"
	d$season <- "rabi"
	d$geo_from_source <- TRUE
	d$geo_uncertainty <- 750
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
