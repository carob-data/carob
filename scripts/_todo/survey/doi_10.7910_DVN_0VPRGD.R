# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plot_size_local_: raw plot size in reported local unit, local unit (checked field_size, plot_area)
# plot_unit_: local unit of plot_size_local_ as reported, unit name (checked field_size)
# prop_plot_area_: proportion of the plot planted to this crop or variety, fraction (checked field_size)
# submergence_damage_: crop damage attributed to submergence, % (checked submergence, flood_stress)
# salinity_damage_: crop damage attributed to salinity, % (checked stress, soil_EC)
# drought_damage_: crop damage attributed to drought, % (checked drought, drought_stress)
# irrigated_percent_: share of plot area irrigated, % (checked irrigated, land_irrigated)

carob_script <- function(path) {

"
Rice Monitoring Survey: South Asia

Rice Monitoring Survey: South Asia (RMS-SA) Project was IRRI implemented with support from the Bill and Melinda Gates Foundation (BMGF) to monitor rice system that captures varietal turnovers over time. The project consisted of (a) household surveys of about 9,000 rice farmers in India, Bangladesh, and Nepal, (b) rice seeds collection from 20 % of the sample households, and (c) DNA fingerprinting of the sampled rice seeds.
"

	issues <- "
	NEPAL_2014 Crop, PlotList, and VarietyList duplicate NEPAL_2011 files in doi:10.7910/DVN/VVGCH7; retained here.
	Katha, Dhur, Ropani, and Other plot units disagree with coding-manual conversions; field_size and yield left NA (2992 Nepal and 1604 India plots).
	Extreme calculated yields (up to > 2 million kg/ha) and prop_plot_area > 1 (India) reflect raw unit or entry errors; kept as reported.
	Duplicate household/plot keys exist in raw India (19 hh, 47 plots) and Nepal (30 hh, 58 plots) lookup tables; first row kept on merge.
	Bangladesh boro irrigation_times reaches 28880 (corrupt/mixed values) and is left unprocessed; boro planting_date left NA (2013-14).
	"

	notes <- "
	Rice Monitoring Survey South Asia (RMS-SA), 2014 household and plot survey in India, Nepal, and Bangladesh (2013 kharif/aman and 2013-14 boro seasons).
	Joins crop, plot, and household tables by household and plot IDs; crop area = plot area (ha) x prop_plot_area; production converted to kg via coding-manual bag/unit weights.
	Georeferenced with GADM v4.1 centroids: India at state level (4 states; sub-state IDs unlabelled), Nepal at district level (10 CBS district codes verified by village names), Bangladesh at thana level (75 thanas).
	Companion STRASA policy briefs cited in bundled docx (Malabayabas et al., 2015, Nos. 5 & 6); no journal DOI in metadata.
	Fallow rows dropped; \"Other (specify)\" and \"Fodder\" crops set to NA; impossible household-head ages (< 12 years, 6 rows) recoded to NA.
	Missing: Field coordinates (only admin centroids), yield_moisture, exact planting/harvest dates, and fertilizer/pesticide rates are unavailable.
	Not processed: VarietyList tables (INDIA/NEPAL/BANGLADESH_2014_VarietyList_*.xls): seed replenishment, varietal turnover, grain disposal, and trait preferences.
	Not processed: Animal and Asset tables (*_Animal_*.xls, *_Asset_*.xls): livestock and asset inventories.
	Not processed: Household opinion, demo/minikit awareness, and time-preference modules; Bangladesh irrigation_times (corrupt values up to 28880).
	Not processed: Rice Monitoring Survey South Asia.docx: project summary document.
	"

	uri <- "doi:10.7910/DVN/0VPRGD"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		data_organization = "IRRI",
		publication = NA,
		project = "RMS-SA",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 55,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "INDIA_2014_Crop_IN.xls"]
	f2 <- ff[basename(ff) == "INDIA_2014_PlotList_IN.xls"]
	f3 <- ff[basename(ff) == "INDIA_2014_Household_IN.xls"]
	f4 <- ff[basename(ff) == "NEPAL_2014_Crop_NP.xls"]
	f5 <- ff[basename(ff) == "NEPAL_2014_PlotList_NP.xls"]
	f6 <- ff[basename(ff) == "NEPAL_2014_Household_NP.xls"]
	f7 <- ff[basename(ff) == "BANGLADESH_2014_Aman_rice_BD.xls"]
	f8 <- ff[basename(ff) == "BANGLADESH_2014_Boro_rice_BD.xls"]
	f9 <- ff[basename(ff) == "BANGLADESH_2014_PlotList_BD.xls"]
	f10 <- ff[basename(ff) == "BANGLADESH_2014_Household_BD.xls"]

	# India crop, plot, and household tables
	r1 <- carobiner::read.excel(f1, sheet="Crop", guess_max=100000)
	r2 <- carobiner::read.excel(f2, sheet="PlotList", guess_max=100000)
	r3 <- carobiner::read.excel(f3, sheet="Household", guess_max=100000)
	# Nepal crop, plot, and household tables
	r4 <- carobiner::read.excel(f4, sheet="Crop", guess_max=100000)
	r5 <- carobiner::read.excel(f5, sheet="PlotList", guess_max=100000)
	r6 <- carobiner::read.excel(f6, sheet="Household", guess_max=100000)
	# Bangladesh aman rice, boro rice, plot, and household tables
	r7 <- carobiner::read.excel(f7, sheet="Aman_rice", guess_max=100000)
	r8 <- carobiner::read.excel(f8, sheet="Boro_rice", guess_max=100000)
	r9 <- carobiner::read.excel(f9, sheet="Plot_list", guess_max=100000)
	r10 <- carobiner::read.excel(f10, sheet="Hosuehold", guess_max=100000)

	# Unit conversion factors from coding manuals
	ha_map <- c(
		"Acre (2.471 Acre = 1 ha)" = 1 / 2.471,
		"Decimal (100 Decimal = 1 Acre" = 0.01 / 2.471,
		"Decimal (100 Decimal = 1 Acre)" = 0.01 / 2.471,
		"Bisswa (32 Bisswa=1 acre)" = 1 / (32 * 2.471),
		"Bigha (20 Bisswa = 1 Bigha)" = 20 / (32 * 2.471),
		"ha (1 ha=4 Bigha, 80 Bisswa)" = 1,
		"ha" = 1,
		"Bigha (1 Bigha = 33 decimal)" = 0.33 / 2.471
	)
	kg_map <- c(
		"kgs" = 1, "40 kg bag" = 40, "40 kg bag (1 mann)" = 40, "40 kg bag (Mann)" = 40,
		"50 kg bag" = 50, "60 kg bag" = 60, "60 kg bag (1 Muri)" = 60,
		"75 kg bag" = 75, "80 kg bag" = 80, "100 kg bag" = 100,
		"Gon (170.66 Kg)" = 170.66, "Mani (10.6kg)" = 10.6
	)
	crop_map <- c("Rice"="rice", "Maize"="maize", "Sugarcane"="sugarcane", "Peagion Pea"="pigeon pea", "Peagion pea"="pigeon pea")
	pmeth_map <- c("Transplanting"="transplanting", "Broadcasting"="direct seeding", "Direct (line) seeding"="direct seeding")
	yn_map <- c(Yes=TRUE, No=FALSE)

	clean_tenure <- function(x) {
		x <- tolower(trimws(as.character(x)))
		x[x %in% c("other", "other (specify)")] <- "other"
		x
	}
	parse_irsrc <- function(x) {
		x <- tolower(trimws(as.character(x)))
		x <- gsub("deisel", "diesel", gsub("sallow", "shallow", x))
		src <- rep("unknown", length(x))
		src[is.na(x) | !nzchar(x)] <- NA_character_
		src[grepl("no irrigation|rainfed", x)] <- "none"
		src[grepl("tube ?well|bore ?well|ground", x)] <- "groundwater"
		src[grepl("canal", x)] <- "canal"
		src[grepl("pond/river|river/pond|lift irrigation", x)] <- "surface water"
		src[x == "pond"] <- "pond"
		src[x == "river"] <- "river"
		src[grepl("reservoir|tank", x)] <- "small reservoir"
		src
	}
	parse_irlift <- function(x) {
		x <- tolower(trimws(as.character(x)))
		x <- gsub("deisel", "diesel", gsub("sallow", "shallow", x))
		lft <- rep(NA_character_, length(x))
		lft[grepl("diesel", x)] <- "diesel pump"
		lft[grepl("electric", x)] <- "electric pump"
		lft[grepl("lift irrigation", x)] <- "motorized pump"
		lft
	}
	clean_var <- function(v, nc) {
		v <- trimws(as.character(v))
		nc <- trimws(as.character(nc))
		rep_other <- v %in% c("Others", "Other (specify)") & !is.na(nc) & nzchar(nc)
		v[rep_other] <- nc[rep_other]
		v[v %in% c("Unknown/ don't know", "Dont know", "")] <- NA_character_
		v
	}
	parse_idate <- function(x) {
		s <- substr(trimws(as.character(x)), 1, 10)
		as.character(as.Date(s, format="%d/%m/%Y"))
	}
	clean_age <- function(x) {
		a <- as.numeric(x)
		a[!is.na(a) & a < 12] <- NA_real_
		a
	}

	# India: household (d3), plot (d2), crop (d1)
	in_states <- c("Bihar", "Odisha", "Uttar Pradesh", "West Bengal")
	d3 <- data.frame(
		hhid = paste("India", match(r3$State_ID, in_states), r3$District_ID, r3$Tahsil_ID, r3$Village_ID, r3$Household_number, sep="-"),
		interview_date = parse_idate(r3$starting_time),
		sex = tolower(trimws(as.character(r3$sex))),
		age = clean_age(r3$age),
		education = trimws(as.character(r3$Edu)),
		religion = tolower(trimws(as.character(r3$religion))),
		hh_size = as.numeric(r3$adults) + as.numeric(r3$children),
		hh_child_18 = as.numeric(r3$children),
		farmland_owned = as.numeric(r3$own_toland) * unname(ha_map[r3$land_un]),
		electricity = unname(yn_map[trimws(as.character(r3$electricity))])
	)
	d3 <- d3[!duplicated(d3$hhid), ]

	d2 <- data.frame(
		hhid = paste("India", r2$State_ID, r2$District_ID, r2$Tahsil_ID, r2$Village_ID, r2$Household_number, sep="-"),
		field_id = as.character(r2$Plot_ID),
		plot_area_ha = as.numeric(r2$plot_size) * unname(ha_map[r2$unit_plot]),
		plot_size_local_ = as.numeric(r2$plot_size),
		plot_unit_ = as.character(r2$unit_plot),
		land_tenure = clean_tenure(r2$tenure),
		landscape_position = tolower(trimws(as.character(r2$land_type))),
		irrigation_source = parse_irsrc(r2$irrigation_source),
		irrigation_lifting = parse_irlift(r2$irrigation_source),
		irrigated_percent_ = as.numeric(r2$irrigation_percent)
	)
	d2 <- d2[!duplicated(d2[, c("hhid", "field_id")]), ]

	d1 <- data.frame(
		country = "India",
		geo_key = in_states[r1$State_ID],
		hhid = paste("India", r1$State_ID, r1$District_ID, r1$Tahsil_ID, r1$Village_ID, r1$Household_number, sep="-"),
		field_id = as.character(r1$Plot_ID),
		season = "kharif",
		planting_date = "2013",
		crop = unname(crop_map[r1$crop_which]),
		raw_crop = as.character(r1$crop_which),
		variety = clean_var(r1$variety_name_rice, r1$not_coded),
		planting_method = unname(pmeth_map[r1$method_planting]),
		prop_plot_area_ = as.numeric(r1$prop_plot_area),
		prod_kg = as.numeric(r1$proct_total) * unname(kg_map[r1$unit_prod]),
		submergence = unname(yn_map[r1$was_submerged]),
		submergence_damage_ = as.numeric(r1$prop_damage),
		salinity_damage_ = ifelse(r1$salinity_dam %in% "No", 0, as.numeric(r1$salinity_damage)),
		drought = unname(yn_map[r1$drogh_kha]),
		drought_damage_ = as.numeric(r1$prot_dam)
	)
	d1 <- d1[!(d1$raw_crop %in% "Fallow"), ]
	d1$raw_crop <- NULL
	d_in <- merge(d1, d2, by=c("hhid", "field_id"), all.x=TRUE, sort=FALSE)
	d_in <- merge(d_in, d3, by="hhid", all.x=TRUE, sort=FALSE)
	d_in$field_size <- d_in$plot_area_ha * d_in$prop_plot_area_
	d_in$yield <- d_in$prod_kg / d_in$field_size
	d_in$plot_area_ha <- NULL
	d_in$prod_kg <- NULL

	# Nepal: household (d6), plot (d5), crop (d4)
	d6 <- data.frame(
		hhid = paste("Nepal", r6$Region_ID, r6$District_ID, r6$VDC_ID, r6$Household_ID, sep="-"),
		location = carobiner::fix_name(trimws(as.character(r6$village_name)), "title"),
		interview_date = parse_idate(r6$starting_time),
		sex = tolower(trimws(as.character(r6$sex))),
		age = clean_age(r6$age),
		education = trimws(as.character(r6$Edu)),
		religion = tolower(trimws(as.character(r6$religion))),
		hh_size = as.numeric(r6$adults) + as.numeric(r6$children),
		hh_child_18 = as.numeric(r6$children),
		farmland_owned = as.numeric(r6$own_toland) * unname(ha_map[r6$land_un]),
		electricity = unname(yn_map[trimws(as.character(r6$electricity))])
	)
	d6 <- d6[!duplicated(d6$hhid), ]

	d5 <- data.frame(
		hhid = paste("Nepal", r5$Region_ID, r5$District_ID, r5$VDC_ID, r5$Household_ID, sep="-"),
		field_id = as.character(r5$Plot_ID),
		plot_area_ha = as.numeric(r5$plot_size) * unname(ha_map[r5$unit_plot]),
		plot_size_local_ = as.numeric(r5$plot_size),
		plot_unit_ = as.character(r5$unit_plot),
		land_tenure = clean_tenure(r5$tenure),
		landscape_position = tolower(trimws(as.character(r5$land_type))),
		irrigation_source = parse_irsrc(r5$irrigation_source),
		irrigation_lifting = parse_irlift(r5$irrigation_source),
		irrigated_percent_ = as.numeric(r5$irrigation_percent)
	)
	d5 <- d5[!duplicated(d5[, c("hhid", "field_id")]), ]

	d4 <- data.frame(
		country = "Nepal",
		geo_key = as.character(r4$District_ID),
		hhid = paste("Nepal", r4$Region_ID, r4$District_ID, r4$VDC_ID, r4$Household_ID, sep="-"),
		field_id = as.character(r4$Plot_ID),
		season = "kharif",
		planting_date = "2013",
		crop = unname(crop_map[r4$crop_which]),
		raw_crop = as.character(r4$crop_which),
		variety = clean_var(r4$variety_name_rice, r4$not_coded),
		planting_method = unname(pmeth_map[r4$method_planting]),
		prop_plot_area_ = as.numeric(r4$prop_plot_area),
		prod_kg = as.numeric(r4$proct_total) * unname(kg_map[r4$unit_prod]),
		submergence = unname(yn_map[r4$was_submerged]),
		submergence_damage_ = as.numeric(r4$prop_damage),
		salinity_damage_ = ifelse(r4$salinity_dam %in% "No", 0, as.numeric(r4$salinity_damage)),
		drought = unname(yn_map[r4$drogh_kha]),
		drought_damage_ = as.numeric(r4$prot_dam)
	)
	d4 <- d4[!(d4$raw_crop %in% "Fallow"), ]
	d4$raw_crop <- NULL
	d_np <- merge(d4, d5, by=c("hhid", "field_id"), all.x=TRUE, sort=FALSE)
	d_np <- merge(d_np, d6, by="hhid", all.x=TRUE, sort=FALSE)
	d_np$field_size <- d_np$plot_area_ha * d_np$prop_plot_area_
	d_np$yield <- d_np$prod_kg / d_np$field_size
	d_np$plot_area_ha <- NULL
	d_np$prod_kg <- NULL

	# Bangladesh: household (d10), plot (d9), aman (d7), boro (d8)
	civil_bd <- c("married"="married", "Single"="single", "Divorced/Separated"="divorced", "Widow/widorer"="widowed")
	d10 <- data.frame(
		hhid = paste("Bangladesh", r10$Division_ID, r10$District_ID, r10$Thana_ID, r10$Village_ID, r10$Household_ID, sep="-"),
		interview_date = parse_idate(r10$starting_time),
		sex = tolower(trimws(as.character(r10$sex))),
		age = clean_age(r10$age),
		education = trimws(as.character(r10$Edu)),
		religion = tolower(trimws(as.character(r10$religion))),
		civil_status = unname(civil_bd[trimws(as.character(r10$marriage_status))]),
		hh_size = as.numeric(r10$adults) + as.numeric(r10$children),
		hh_child_18 = as.numeric(r10$children),
		farmland_owned = as.numeric(r10$own_toland) * unname(ha_map[r10$land_un]),
		electricity = unname(yn_map[trimws(as.character(r10$electricity))])
	)
	d10 <- d10[!duplicated(d10$hhid), ]

	d9 <- data.frame(
		hhid = paste("Bangladesh", r9$Division_ID, r9$District_ID, r9$Thana_ID, r9$Village_ID, r9$Household_ID, sep="-"),
		field_id = as.character(r9$Plot_ID),
		land_tenure = clean_tenure(r9$tenure),
		landscape_position = tolower(trimws(as.character(r9$land_type)))
	)
	d9 <- d9[!duplicated(d9[, c("hhid", "field_id")]), ]

	d7 <- data.frame(
		country = "Bangladesh",
		geo_key = trimws(as.character(r7$thana_name)),
		location = carobiner::fix_name(trimws(as.character(r7$village)), "title"),
		hhid = paste("Bangladesh", r7$Division_ID, r7$District_ID, r7$Thana_ID, r7$Village_ID, r7$Household_ID, sep="-"),
		field_id = as.character(r7$Plot_ID),
		season = "aman",
		planting_date = "2013",
		crop = "rice",
		variety = clean_var(r7$variety_name_rice, r7$not_coded),
		planting_method = unname(pmeth_map[r7$method_planting]),
		prop_plot_area_ = as.numeric(r7$prop_plot_area),
		field_size = as.numeric(r7$area_ha) * as.numeric(r7$prop_plot_area),
		yield = as.numeric(r7$proct_total) * unname(kg_map[r7$unit_prod]) / (as.numeric(r7$area_ha) * as.numeric(r7$prop_plot_area)),
		submergence = unname(yn_map[r7$was_submerged]),
		submergence_damage_ = as.numeric(r7$prop_damage),
		salinity_damage_ = ifelse(r7$salinity_dam %in% "No", 0, as.numeric(r7$salinity_damage)),
		drought = unname(yn_map[r7$drogh_kha]),
		drought_damage_ = as.numeric(r7$prot_dam),
		irrigation_source = parse_irsrc(r7$irrigation_source),
		irrigation_lifting = parse_irlift(r7$irrigation_source)
	)

	d8 <- data.frame(
		country = "Bangladesh",
		geo_key = trimws(as.character(r8$thana_name)),
		location = carobiner::fix_name(trimws(as.character(r8$village)), "title"),
		hhid = paste("Bangladesh", r8$Division_ID, r8$District_ID, r8$Thana_ID, r8$Village_ID, r8$Household_ID, sep="-"),
		field_id = as.character(r8$Plot_ID),
		season = "boro",
		planting_date = NA_character_,
		crop = "rice",
		variety = clean_var(r8$avariety_name_rice, r8$anot_coded),
		planting_method = unname(pmeth_map[r8$amethod_planting]),
		prop_plot_area_ = as.numeric(r8$aprop_plot_area),
		field_size = as.numeric(r8$area_ha) * as.numeric(r8$aprop_plot_area),
		yield = as.numeric(r8$aproct_total) * unname(kg_map[r8$aunit_prod]) / (as.numeric(r8$area_ha) * as.numeric(r8$aprop_plot_area)),
		submergence = unname(yn_map[r8$awas_submerged]),
		submergence_damage_ = as.numeric(r8$aprop_damage),
		salinity_damage_ = ifelse(r8$asalinity_dam %in% "No", 0, as.numeric(r8$asalinity_damage)),
		drought = unname(yn_map[r8$adrogh_kha]),
		drought_damage_ = as.numeric(r8$aprot_dam),
		irrigation_source = parse_irsrc(r8$abirrigation_source),
		irrigation_lifting = parse_irlift(r8$abirrigation_source)
	)

	d_bd <- carobiner::bindr(d7, d8)
	d_bd <- merge(d_bd, d9, by=c("hhid", "field_id"), all.x=TRUE, sort=FALSE)
	d_bd <- merge(d_bd, d10, by="hhid", all.x=TRUE, sort=FALSE)

	# GADM v4.1 georeference lookup: 4 Indian states, 10 Nepal CBS districts, 75 Bangladesh thanas
	dgeo <- data.frame(
		country = c(rep("India", 4), rep("Nepal", 10), rep("Bangladesh", 75)),
		geo_key = c(
			"Bihar", "Odisha", "Uttar Pradesh", "West Bengal",
			"4", "15", "16", "17", "33", "34", "49", "56", "57", "71",
			"Amtali", "Bamna", "Betagi", "Patharghata", "Agailjhara", "Babuganj", "Barisal",
			"Gournadi", "Hizla", "Muladi", "Bhola", "Burhanuddin", "Charfasson", "Lalmohan",
			"Monpura", "Tazumuddin", "Dhunat", "Dubchachia", "Kahalu", "Nandigram", "Shariakandi",
			"Faridganj", "Haimchar", "Chandanaish", "Hathazari", "Mirsharai", "Patiya", "Rangunia",
			"Sandwip", "Satkania", "Sitakunda", "Kathalia", "Nalchity", "Rajapur", "Jhenaidah",
			"Kaliganj (Jhenaidaha)", "Kotchandpur", "Moheshpur", "Bhurungamari", "Chilmari",
			"Nageswari", "Razibpur", "Rowmari", "Daulatpur (Manikganj)", "Ghior", "Harirampur",
			"Manikganj", "Singair", "Bagatipara", "Baraigram", "Gurudaspur", "Lalpur", "Bhandaria",
			"Nazirpur", "Nesarabad", "Bagmara", "Charghat", "Durgapur (Rajshahi)", "Godagari",
			"Puthia", "Rajshahi Metro", "Assasuni", "Debhata", "Satkhira", "Shyamnagar", "Tala",
			"Bhedarganj", "Goshairhat", "Naria", "Shariatpur", "Baliadangi", "Haripur",
			"Pirganj (Thakurgaon)", "Ranisonkail", "Thakurgaon"
		),
		adm1 = c(
			"Bihar", "Odisha", "Uttar Pradesh", "West Bengal",
			"East", "East", "East", "Central", "Central", "Central", "West", "Mid-Western", "Mid-Western", "Far-Western",
			rep("Barisal", 16), rep("Rajshahi", 5), rep("Chittagong", 10), rep("Barisal", 3),
			rep("Khulna", 4), rep("Rangpur", 5), rep("Dhaka", 5), rep("Rajshahi", 4),
			rep("Barisal", 3), rep("Rajshahi", 6), rep("Khulna", 5), rep("Dhaka", 4), rep("Rangpur", 5)
		),
		adm2 = c(
			rep(NA_character_, 4),
			"Mechi", "Sagarmatha", "Sagarmatha", "Janakpur", "Narayani", "Narayani", "Lumbini", "Rapti", "Bheri", "Seti",
			rep("Barguna", 4), rep("Barisal", 6), rep("Bhola", 6), rep("Bogra", 5), rep("Chandpur", 2),
			rep("Chittagong", 8), rep("Jhalokati", 3), rep("Jhenaidah", 4), rep("Kurigram", 5),
			rep("Manikganj", 5), rep("Natore", 4), rep("Pirojpur", 3), rep("Rajshahi", 6),
			rep("Satkhira", 5), rep("Shariatpur", 4), rep("Thakurgaon", 5)
		),
		adm3 = c(
			rep(NA_character_, 4),
			"Jhapa", "Saptari", "Siraha", "Dhanusa", "Bara", "Parsa", "Rupandehi", "Dang", "Banke", "Kailali",
			"Amtali", "Bamna", "Betagi", "Patharghata", "Agailjhara", "Babuganj", "Barisal Sadar (Kotwali)",
			"Gaurnadi", "Hizla", "Muladi", "Bhola Sadar", "Burhanuddin", "Char Fasson", "Lalmohan",
			"Manpura", "Tazumuddin", "Dhunat", "Dhupchanchia", "Kahaloo", "Nandigram", "Sariakandi",
			"Faridganj", "Haim Char", "Chandanaish", "Hathazari", "Mirsharai", "Patiya", "Rangunia",
			"Sandwip", "Satkania", "Sitakunda", "Kanthalia", "Nalchity", "Rajapur", "Jhenaidah Sadar",
			"Kaliganj", "Kotchandpur", "Maheshpur", "Bhurungamari", "Chilmari",
			"Nageshwari", "Char Rajibpur", "Raumari", "Daulatpur", "Ghior", "Harirampur",
			"Manikganj Sadar", "Singair", "Bagati Para", "Baraigram", "Gurudaspur", "Lalpur", "Bhandaria",
			"Nazirpur", "Nesarabad (Swarupkati)", "Baghmara", "Charghat", "Durgapur", "Godagari",
			"Puthia", "Boalia", "Assasuni", "Debhata", "Satkhira Sadar", "Shyamnagar", "Tala",
			"Bhedarganj", "Gosairhat", "Naria", "Shariatpur Sadar", "Baliadangi", "Haripur",
			"Pirganj", "Ranisankail", "Thakurgaon Sadar"
		),
		latitude = c(
			25.9035, 20.1832, 27.1428, 24.4160,
			26.5830, 26.6069, 26.7416, 26.8510, 27.1069, 27.2232, 27.5488, 27.9660, 28.0956, 28.7312,
			22.0616, 22.2764, 22.3482, 22.0858, 22.9735, 22.8339, 22.7238,
			22.9777, 22.9550, 22.9246, 22.6712, 22.4792, 22.1306, 22.3108,
			22.2118, 22.4047, 24.6713, 24.8847, 24.8265, 24.6881, 24.8935,
			23.1387, 23.0611, 22.2223, 22.5188, 22.8211, 22.2892, 22.4619,
			22.5018, 22.1092, 22.5333, 22.4243, 22.5953, 22.5557, 23.5146,
			23.3713, 23.4568, 23.3189, 26.1306, 25.5567,
			25.9589, 25.4472, 25.5800, 23.9640, 23.8633, 23.7176,
			23.8167, 23.7879, 24.3048, 24.2576, 24.3732, 24.1966, 22.4580,
			22.7702, 22.7318, 24.5942, 24.2983, 24.4565, 24.4840,
			24.4268, 24.3781, 22.4992, 22.5940, 22.7084, 22.2026, 22.7289,
			23.2696, 23.0843, 23.3122, 23.2158, 26.0968, 25.8873,
			25.8213, 25.9330, 26.0546
		),
		longitude = c(
			86.1184, 84.4491, 80.7725, 88.0500,
			87.8877, 86.7520, 86.3514, 86.0381, 85.0716, 84.8288, 83.4058, 82.4807, 81.7748, 80.9061,
			90.1519, 90.0557, 90.1413, 89.9638, 90.1306, 90.3123, 90.3707,
			90.2090, 90.5178, 90.3896, 90.6519, 90.7497, 90.7176, 90.7622,
			90.9651, 90.8139, 89.5189, 89.1325, 89.2478, 89.2258, 89.5997,
			90.7622, 90.6607, 92.0706, 91.8018, 91.5350, 91.9446, 92.0552,
			91.4826, 92.0807, 91.7109, 90.0936, 90.2811, 90.1262, 89.1425,
			89.1490, 89.0027, 88.8567, 89.6834, 89.7093,
			89.7359, 89.7681, 89.8318, 89.7730, 89.9280, 89.9469,
			90.0169, 90.1498, 88.9585, 89.1661, 89.1832, 88.9921, 90.0211,
			89.9721, 90.1006, 88.8127, 88.7928, 88.7650, 88.4073,
			88.8486, 88.6211, 89.2055, 88.9935, 89.0454, 89.1468, 89.2269,
			90.5273, 90.4330, 90.4410, 90.3156, 88.2526, 88.1513,
			88.3242, 88.2628, 88.4652
		),
		geo_uncertainty = c(
			305000, 410000, 523000, 361000,
			38900, 33300, 29600, 38400, 34900, 30200, 33200, 46000, 49300, 52800,
			31900, 9800, 18400, 19300, 12400, 13100, 18400,
			18600, 19800, 16300, 20300, 13500, 21100, 15400,
			20200, 25600, 19900, 12400, 14800, 16900, 21900,
			15700, 10200, 13500, 15800, 21100, 18900, 20600,
			25100, 14400, 20400, 13700, 14900, 11900, 20700,
			16500, 13100, 21400, 16300, 15000,
			19600, 10600, 16000, 19800, 10600, 13400,
			16200, 13900, 10700, 16400, 15800, 16700, 15600,
			14000, 12700, 18400, 10700, 12600, 19800,
			13100, 4000, 19100, 14300, 18800, 31300, 16100,
			16400, 16100, 13600, 12600, 16600, 15300,
			25100, 16400, 24600
		),
		geo_source = c(
			rep("GADM v4.1 adm1 centroid", 4),
			rep("GADM v4.1 adm3 centroid (CBS district code)", 10),
			rep("GADM v4.1 adm3 centroid", 75)
		)
	)

	d <- carobiner::bindr(d_in, d_np, d_bd)
	n_before <- nrow(d)
	d <- merge(d, dgeo, by=c("country", "geo_key"), all.x=TRUE, sort=FALSE)
	d$geo_key <- NULL
	stopifnot(nrow(d) == n_before, !anyNA(d$latitude))

	# Clean zero areas and derive housekeeping variables
	d$field_size[!is.na(d$field_size) & d$field_size == 0] <- NA_real_
	d$yield[is.na(d$field_size)] <- NA_real_
	d$irrigated <- ifelse(is.na(d$irrigation_source), NA, d$irrigation_source != "none")
	d$irrigation_source[!is.na(d$irrigation_source) & d$irrigation_source == "none"] <- NA_character_
	d$yield_part <- unname(c(rice="grain", maize="grain", "pigeon pea"="grain", sugarcane="stems")[d$crop])
	d$survey_year <- 2014L
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$geo_from_source <- FALSE
	d$trial_id <- as.character(seq_len(nrow(d)))

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
