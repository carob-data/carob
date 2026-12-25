# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# land_type: position in the landscape; upland, medium land, low land or very low land (checked: soil_drainage, aspect)
# residue_burnt: logical, the residue of this crop was burnt after harvest (checked: previous_crop_burnt; that is for the previous crop)
# threshing_method: manual or machine (checked: harvest_method)

carob_script <- function(path) {

"
Landscape diagnostic survey data of wheat production practices and yield of 2018, 2019, 2020, 2021 from Nepal's Terai

The objective of the Landscape Diagnostic Survey (LDS) for wheat is to bridge the existing data-gap around current production practices of wheat, and also to help in evidence-based planning. The LDS is designed in a way that data is collected from randomly selected farmers spread uniformly within the Feed the Future (FtF) districs. The data has been collected from farmers largest wheat plot for 2018, 2019, 2020 and 2021. The surveys for the  year 2020, and 2021 were done via phone surveys due to COVID and can be used as panel data with the hhid. Survey questionnaire captures all production practices applied by farmers from land preparation to harvesting, including detailed sections on fertilizer use, weed control and irrigation application. Data is captured through electronically enabled Open Data Kit (ODK) tool on mobile phone or tablet. The sample size for this survey in 2018 is 1577 households, in 2019 is 1207 households, in 2020 is 1028 households, and 953 households for 2021. The inputs use were asked for largest rice grown plots as farms may have multiple plots and inputs use might be different in different plots.
"

issues <- "
	local_to_ha is 12 kattha per ha for 2018 and 2019, but that is the number of kattha per acre. There are 30 kattha per ha, as is used for 2020 and 2021,
	and with 30 the seed rate (150 kg/ha), urea and yield are similar in the four years. The few other values (e.g. 20 or 38) are also taken as 30,
	and areas in 'bigha', 'acre' or 'guntha' with 12 or 30 per ha as kattha. For bigha with 0.6 (per acre), 1.5 bigha per ha is used.
	The production is in quintal for 2018 and 2019, and in kg for 2020 and 2021. For 20 fields in 2020 and 2021 the yield would be 17 to 70 kg/ha;
	these must also be in quintal and were multiplied by 100.
	The production of the plot gives more than 10 t/ha for 16 fields in 2020 and 2021. The production of the farm was used if that gives
	a yield below 10 t/ha; the other seven (22 to 36 t/ha) are NA.
	Seed rates of more than 500 kg/ha (10 fields; e.g. 5000 kg on 1.5 ha) are set to NA. Rates of 12 to 30 kg/ha (9 fields) are kept.
	1500 kg of DAP on 1.3 ha in 2019 is kept.
	The grade of NPK (12 fields) and NPKS (1) is not given; N, P and K are NA.
	Six household codes (UID) are used twice in 2020. Five are for other farmers; the second has _2 added to hhid.
	Codes are also shared with the rice survey (hdl:11529/10549035), but that is for other farmers (other age, household size, farm size and location).
	There are no coordinates (zero) for 455 fields, and 50 are more than 60 km from the other fields in the district (e.g. latitude 29.94 instead of 26.94).
	Age of 0 and 400 are set to NA.
	Two crop cuts have impossible values (area of 4258 m2; 742 kg in 10 m2; both in 2019), and are not used.
"

notes <- "
	There was no yield for 2018 and 2019 (2784 of 4765 records), and the rates of seed, fertilizer and manure for these years were 2.5 times too low.
	All farms in these years had the same hhid (xxxxxxxxx). They have no code, and hhid is now the key of the record.
	The households in 2020 and 2021 are a panel, and have the same hhid in both years.
	yield is for the largest plot, for which the inputs were asked (it was for all the wheat of the farm).
	627 fields have crop cuts in two quadrats. These are in the long data (rep is the quadrat).
	Burning residue was asked for the previous crop (previous_crop_burnt), and for the wheat if it was harvested with a combine (residue_burnt).
	Coordinates that are missing or wrong have the median of the other fields in the municipality, or else of the district.
	The price of seed is per kg and was divided by the amount of seed.
	NOT PROCESSED: amounts of herbicide, insecticide and fungicide (ml or mg of product per plot), the labor for each activity (no unit),
	costs of tillage, harvest and manure, prices of fertilizer, timing of the top dressings, reasons for late sowing, fuel for irrigation, GPS altitude.
"

	uri <- "hdl:11529/10549036"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIMMYT; IRRI",
		publication = NA,
		project = NA,
		carob_date = "2026-06-01",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		carob_LLM = "Claude Opus 5.6",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 95
	)

	f <- ff[basename(ff) == "Nepal_wheat_LDS_datasets_2018_2019_2020_2021_anonymized.csv"]
	r <- read.csv(f, na.strings=c("", "NA"))

	# local land units per ha
	per_ha <- ifelse(r$llu == "Bigha" & r$local_to_ha < 1, 1.5, 30)
	ha <- r$surveyed_plot / per_ha

	d <- data.frame(
		record_id = 1:nrow(r),
		hhid = ifelse(is.na(r$UID), gsub("uuid:", "", r$key), r$UID),
		country = "Nepal",
		adm1 = c(State_1="Province_1", State_2="Province_2", State_5="Province_5", State_7="Far_western", province_np_1="Province_1",
			province_np_2="Province_2", province_np_5="Province_5", Lumbini="Province_5", Far_Western="Far_western")[r$adm_1],
		adm2 = gsub("Nawalparasi", "Parasi", gsub("Kapilbastu", "Kapilvastu", carobiner::fix_name(r$adm_2, "title"))),
		adm3 = carobiner::fix_name(gsub("-[0-9]+$| Rural Muncipality", "", r$adm_3), "title"),
		latitude = r$latitude,
		longitude = r$longitude,
		survey_year = r$Year,
		on_farm = TRUE,
		is_survey = TRUE,
		farmer_gender = tolower(r$sex),
		age = ifelse(r$age < 10 | r$age > 100, NA, r$age),
		education = tolower(gsub("_", " ", gsub("noSchooling", "no schooling", r$edu))),
		hh_size = as.integer(gsub("> ", "", r$total_members)),
		cropland = r$total_cultivated_land / per_ha,
		field_size = ha,
		market_distance = r$market_distance,
		land_type = c(Upland="upland", "Medium-land"="medium land", MediumLand="medium land", LowLand="low land", Lowland="low land",
			"Very lowland"="very low land", VeryLowLand="very low land")[r$drainage_class],
		soil_texture = c(Hea="clay", Lig="sand", Med="medium")[substr(r$soil_texture, 1, 3)],
		season = "rabi",
		crop = "wheat",
		variety = trimws(gsub("^Others?(_np)?", "", r$variety_name)),
		variety_type = c(Improved="improved", "Improved variety"="improved", Local="landrace", "Local variety"="landrace")[r$variety_type],
		previous_crop = tolower(ifelse(r$previous_crop == "Other", r$name_of_other_previous_crop, r$previous_crop)),
		previous_crop_residue_perc = r$prev_crop_residue_perc,
		previous_crop_burnt = tolower(r$prev_crop_residue) == "yes",
		planting_date = gsub(", ", " ", r$sowing_date),
		harvest_date = gsub(", ", " ", r$harvest_date),
		harvest_method = c(Combine="combine harvester", Manual="manual", Reaper="reaper")[r$harvest_method],
		threshing_method = tolower(r$threshing_method),
		residue_burnt = tolower(r$crop_residue_burnt) == "yes",
		land_prep_times = as.integer(ifelse(r$total_tillage_times > 20, NA, r$total_tillage_times)),
		planting_method = c("Broadcasting"="broadcasting", "SurfaceSeeding"="broadcasting", "Zero tillage"="line sowing", "ZeroTillage"="line sowing",
			"Minimum Tillage"="line sowing", "Line sowing after tillage"="line sowing", "LineSowingAfterTillage"="line sowing")[r$ce_method],
		seed_rate = r$seed_amount / ha,
		seed_price = ifelse(r$seed_cost < 5 | r$seed_cost > 1500, NA, r$seed_cost),
		seed_source = tolower(gsub("_", " ", ifelse(r$seed_source == "Other", r$seed_source_other, r$seed_source))),
		fertilizer_used = tolower(r$apply_minfert) == "yes",
		irrigated = tolower(r$irrigation_done) == "yes",
		irrigation_number = as.integer(r$irrigation_times),
		irrigation_lifting = c(Diesel="diesel pump", Electricity="electric pump", BothElectricDiesel="diesel pump;electric pump",
			"Both electricity and diesel"="diesel pump;electric pump")[r$pump_energy_src],
		drought_stress = tolower(r$drought_severity),
		weed_severity = tolower(r$weed_density),
		pest_severity = tolower(r$insect_severity),
		disease_severity = tolower(r$disease_severity),
		stalk_lodging = ifelse(is.na(r$lodging_perc), NA, paste0(r$lodging_perc, "%")),
		weeding_method = c(Manual="manual", Herbicide="herbicide", "Herbicide Manual"="manual;herbicide", Both_Manual_and_Herbicide="manual;herbicide", None="none")[r$weed_control_method],
		weeding_times = as.integer(r$manual_weeding_times),
		herbicide_times = as.integer(r$herbicide_times_applied),
		herbicide_timing = as.character(r$herbicide_timing_das),
		herbicide_cost = r$herbicide_total_cost / ha,
		herbicide_product = tolower(r$herbicide_name),
		insecticide_used = tolower(r$insecticide_applied) == "yes",
		insecticide_product = tolower(r$insecticide_name),
		insecticide_cost = r$insecticide_cost / ha,
		fungicide_used = tolower(r$fungicide_applied) == "yes",
		fungicide_product = c(Thionate="thiophanate-methyl", "Dont know"="unknown", "Don't know"="unknown", "Ttt"="unknown")[r$fungicide_name],
		fungicide_cost = r$cost_of_fungicide / ha,
		percentage_sold = r$avg_perc_crop_sold,
		# from NPR/quintal to NPR/kg
		crop_price = ifelse(r$current_crop_market_price < 1000, NA, r$current_crop_market_price / 100),
		currency = "NPR",
		yield_part = "grain",
		yield_isfresh = TRUE,
		crop_cut = FALSE
	)
	d$variety <- ifelse(d$variety == "" | r$variety_name %in% c("Other", "Others_np"), r$variety_name_other, d$variety)
	d$seed_rate[d$seed_rate > 500] <- NA
	d$previous_crop <- gsub("^other(?=[a-z])", "", d$previous_crop, perl=TRUE)
	d$previous_crop <- carobiner::replace_values(d$previous_crop,
		c("fallow", "grass", "jai grass", "groundnut + urad", "indianmustard", "masuro", "mungbean", "pigeonpea", "vegetables", "potato", "other"),
		c("none", "unknown", "unknown", "groundnut;black gram", "mustard", "lentil", "mung bean", "pigeon pea", "vegetable", "potato", "unknown"), must_have=FALSE)

	# the second farmer with the same code in the same year
	i <- which(duplicated(d[, c("hhid", "survey_year")]) & r$UID != 1025103)
	d$hhid[i] <- paste0(d$hhid[i], "_2")
	d$trial_id <- paste0(d$hhid, "_", d$survey_year)
	i <- duplicated(d$trial_id)
	d$trial_id[i] <- paste0(d$trial_id[i], "_2")

	# yield
	kg <- ifelse(r$Year < 2020, 100, 1)
	d$yield <- r$total_production_self_reported * kg / ha
	farm <- r$total_production_farm / (r$total_crop_cult_area / per_ha)
	i <- which(d$yield > 0 & d$yield < 100 & r$Year >= 2020 & r$total_production_self_reported < 100)
	d$yield[i] <- d$yield[i] * 100
	i <- which(d$yield > 10000)
	d$yield[i] <- ifelse(farm[i] > 10000, NA, farm[i])

	# Parse mixed planting_date and harvest_date formats
	parse_mixed_date <- function(x) {
		out <- rep(NA_character_, length(x))
		i <- grepl("^\\d{1,2}-[A-Za-z]{3}-\\d{2}$", x)
		out[i] <- as.character(as.Date(carobiner::eng_months_to_nr(x[i]), format = "%d-%m-%y"))
		i <- grepl("^[A-Za-z]{3} \\d{1,2} \\d{4}$", x)
		out[i] <- as.character(as.Date(carobiner::eng_months_to_nr(x[i]), format = "%m %d %Y"))
		i <- grepl("^\\d{1,2}/\\d{1,2}/\\d{4}$", x)
		out[i] <- as.character(as.Date(x[i], "%d/%m/%Y"))
		i <- grepl("00:00", x)
		out[i] <- as.character(as.Date(x[i], "%d/%m/%Y %H:%M"))
		out
	}
	d$planting_date <- parse_mixed_date(d$planting_date)
	d$harvest_date <- parse_mixed_date(d$harvest_date)
	d$harvest_date[d$harvest_date == "2032-03-27"] <- "2021-03-27"
	dur <- as.numeric(as.Date(d$harvest_date) - as.Date(d$planting_date))
	d$harvest_date[which(dur <= 60 | dur >= 250)] <- NA

	# Fertilizer; kg on the largest plot
	k <- r[, c("total_urea_applied", "total_dap_applied", "total_mop_applied", "total_ssp_applied", "total_tsp_applied", "total_znso4_applied",
		"total_gypsum_applied", "total_boron_applied", "total_npk_appled", "total_npks_applied")]
	colnames(k) <- c("urea", "DAP", "KCl", "SSP", "TSP", "ZnSO4", "gypsum", "Borax", "NPK", "NPKS")
	k[is.na(k)] <- 0
	d$fertilizer_type <- apply(k, 1, \(i) paste(colnames(k)[i > 0], collapse=";"))
	d$fertilizer_type[d$fertilizer_type == ""] <- "none"
	d$fertilizer_amount <- rowSums(k) / ha
	d$N_fertilizer <- (k$urea * 0.46 + k$DAP * 0.18) / ha
	d$P_fertilizer <- (k$DAP * 0.201 + k$SSP * 0.07 + k$TSP * 0.201) / ha
	d$K_fertilizer <- k$KCl * 0.498 / ha
	d$S_fertilizer <- (k$SSP * 0.12 + k$ZnSO4 * 0.11 + k$gypsum * 0.18) / ha
	d$Zn_fertilizer <- k$ZnSO4 * 0.21 / ha
	d$B_fertilizer <- k$Borax * 0.11 / ha
	d$gypsum <- k$gypsum / ha
	d[(k$NPK + k$NPKS) > 0, c("N_fertilizer", "P_fertilizer", "K_fertilizer")] <- NA
	d$S_fertilizer[k$NPKS > 0] <- NA
	urea <- r[, c("amt_urea_basal", "td1_amt_urea", "td2_amt_urea", "td3_amt_urea")] > 0
	urea[, 1] <- urea[, 1] | (k$DAP > 0)
	d$N_splits <- as.integer(rowSums(urea, na.rm=TRUE))

	# organic matter, kg on the largest plot
	om <- r[, c("fym_applied_qty", "qty_compost", "qty_om", "qty_cowdung", "vermi_amount")]
	om[is.na(om)] <- 0
	colnames(om) <- c("farmyard manure", "compost", "farmyard manure", "cattle dung", "vermicompost")
	d$OM_amount <- rowSums(om) / ha
	d$OM_used <- d$OM_amount > 0
	d$OM_type <- apply(om, 1, \(i) paste(unique(colnames(om)[i > 0]), collapse=";"))
	i <- grepl("Poultry|Broiler", r$type_om)
	d$OM_type[i] <- ifelse(grepl("Cattle|Pig", r$type_om[i]), "farmyard manure;poultry manure", "poultry manure")
	d$OM_type[!d$OM_used] <- "none"

	src <- tolower(paste(r$source_of_irrigation, r$source_irrigation_others))
	src <- cbind(ifelse(grepl("canal", src), "canal", ""), ifelse(grepl("river|stream", src), "river", ""), ifelse(grepl("pond", src), "pond", ""),
		ifelse(grepl("tube|well|bor|pump", src), "groundwater", ""), ifelse(grepl("rain", src), "harvested rainwater", ""))
	d$irrigation_source <- apply(src, 1, \(i) paste(i[i != ""], collapse=";"))
	d$irrigation_source[d$irrigation_source == ""] <- "unknown"
	d$irrigation_source[!d$irrigated] <- "none"
	d$well_type <- ifelse(grepl("tube", tolower(r$source_of_irrigation)), "tube well", NA)

	# tillage
	till <- r$tillage_method
	implement <- cbind(ifelse(grepl("Disc", till), "disc harrow", ""), ifelse(grepl("Tyne", till), "cultivator", ""), ifelse(grepl("rotavator", till), "rotovator", ""),
		ifelse(grepl("Bullock", till), "animal", ""))
	d$land_prep_implement <- apply(implement, 1, \(i) paste(i[i != ""], collapse=";"))
	d$land_prep_implement[d$land_prep_implement == ""] <- NA
	method <- cbind(ifelse(grepl("Disc|Tyne", till), "harrowing", ""), ifelse(grepl("rotavator", till), "rotovating", ""), ifelse(grepl("plough", till), "ploughing", ""),
		ifelse(grepl("Strip", till), "strip tillage", ""))
	d$land_prep_method <- apply(method, 1, \(i) paste(i[i != ""], collapse=";"))
	d$land_prep_method[d$land_prep_method == ""] <- NA
	i <- grepl("Zero|Surface", r$ce_method) | (till %in% "No_tillage")
	d$land_prep_method[i & is.na(d$land_prep_method)] <- "none"
	d$land_prep_method[r$ce_method == "Minimum Tillage"] <- "minimum tillage"

	# Herbicides. There can be more than one product
	h <- d$herbicide_product
	known <- c("2,4-D"="2[ ,.4-]*4[ ,-]*d|^24|^2$|^2,?45|^25d|w4d|cutter|weedmar", sulfosulfuron="s[uo][lk][a-z]*[ -]*s[uo][lk]?[pf]|sulpho|sulfox|sukpho|leader|lehar|brentis|fateh|fate ", 
		"bispyribac-sodium"="n[aeiou][a-z]*[ ]?gold|nominee|knonimy|adora", "metsulfuron"="metsul|metasul", pendimethalin="pend[iy]?m|pednym", atrazine="at?l?trazin", 
		glyphosate="glyph|total", butachlor="butachlor", pretilachlor="tilachlor", isoproturon="isoprot", "chlorimuron-ethyl;metsulfuron"="almix|all ?mix")
	m <- sapply(names(known), \(i) ifelse(grepl(known[i], h), i, ""))
	d$herbicide_product <- apply(m, 1, \(i) paste(i[i != ""], collapse=";"))
	d$herbicide_product[d$herbicide_product == ""] <- "unknown"
	d$herbicide_product[h %in% "carbofuran"] <- "unknown"
	d$herbicide_used <- !is.na(h) | (d$herbicide_times > 0) | grepl("herbicide", d$weeding_method)
	d$herbicide_used[is.na(d$herbicide_used) & r$weed_control %in% "No"] <- FALSE
	d$herbicide_product[is.na(h)] <- NA
	d$herbicide_product[d$herbicide_used %in% FALSE] <- "none"
	d$weeding_done <- d$herbicide_used | (d$weeding_times > 0)
	i <- is.na(d$weeding_method)
	d$weeding_method[i] <- paste0(ifelse(d$weeding_times[i] %in% 1:3, "manual;", ""), ifelse(d$herbicide_used[i] %in% TRUE, "herbicide", ""))
	d$weeding_method <- gsub(";$", "", d$weeding_method)
	d$weeding_method[d$weeding_method == ""] <- "none"

	h <- d$insecticide_product
	known <- c(imidacloprid="imida|amida", chlorpyrifos="chlorop", cypermethrin="cyper", phorate="^th[iy]m|phorate", dimethoate="^rog", carbofuran="feradon|furadan",
		malathion="malathion", monocrotophos="monocil", "oxydemeton-methyl"="metasystox")
	m <- sapply(names(known), \(i) ifelse(grepl(known[i], h), i, ""))
	d$insecticide_product <- apply(m, 1, \(i) paste(i[i != ""], collapse=";"))
	d$insecticide_product[d$insecticide_product == ""] <- "unknown"
	d$insecticide_product[is.na(h)] <- NA
	d$insecticide_product[d$insecticide_used %in% FALSE] <- "none"
	d$fungicide_product[d$fungicide_used %in% FALSE] <- "none"

	# Coordinates. Missing if zero. Remove if more than about 60 km from the median of the district
	d$latitude[d$latitude < 26 | d$latitude > 31] <- NA
	d$longitude[is.na(d$latitude)] <- NA
	far <- function(x, g, km) abs(x - ave(x, g, FUN=\(i) median(i, na.rm=TRUE))) * km
	i <- which(sqrt(far(d$latitude, d$adm2, 111)^2 + far(d$longitude, d$adm2, 98)^2) > 60)
	d$latitude[i] <- NA
	d$longitude[i] <- NA
	d$geo_from_source <- !is.na(d$latitude)
	# two decimals
	d$geo_uncertainty <- ifelse(d$geo_from_source, 800, 10000)
	d$geo_source <- ifelse(d$geo_from_source, NA, "median of the fields in the municipality")
	adm3 <- paste(d$adm2, d$adm3)
	i <- is.na(d$latitude)
	d$latitude[i] <- ave(d$latitude, adm3, FUN=\(i) median(i, na.rm=TRUE))[i]
	d$longitude[i] <- ave(d$longitude, adm3, FUN=\(i) median(i, na.rm=TRUE))[i]
	i <- is.na(d$latitude)
	d$latitude[i] <- ave(d$latitude, d$adm2, FUN=\(i) median(i, na.rm=TRUE))[i]
	d$longitude[i] <- ave(d$longitude, d$adm2, FUN=\(i) median(i, na.rm=TRUE))[i]
	d$geo_source[i] <- "median of the fields in the district"
	d$geo_uncertainty[i] <- 30000
	d$latitude <- round(d$latitude, 3)
	d$longitude <- round(d$longitude, 3)

	# crop cuts; weight in kg and area in m2
	dlong <- data.frame(
		record_id = d$record_id,
		rep = rep(1:2, each=nrow(r)),
		plot_area = c(r$area_quad_1, r$area_quad_2),
		yield = c(r$grain_weight_quad_1, r$grain_weight_quad_2),
		yield_moisture = c(r$moist_quad_1, r$moist_quad_2),
		fwy_total = c(r$tagb_quad_1, r$tagb_quad_2),
		crop_cut = TRUE
	)
	dlong$yield[which(dlong$yield == 742 | dlong$plot_area > 100)] <- NA
	dlong$yield <- dlong$yield * 10000 / dlong$plot_area
	dlong$fwy_total <- dlong$fwy_total * 10000 / dlong$plot_area
	dlong$fwy_total[which(dlong$fwy_total > 60000)] <- NA
	dlong <- dlong[!is.na(dlong$yield), ]

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
