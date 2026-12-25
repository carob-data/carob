# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# crop_amount_consumed: amount of the crop stored for food by the household (kg)
# crop_loss: amount of the crop lost due to stress (kg)
# farm_equipment: farm machinery owned by the household
# parcel_area: area of the parcel that the field is part of (ha)
# farmer_group: is a household member a member of a farmers' organization?
# training: did a household member have training on rice production?
# wealth_class: self-assessed economic condition
# input_distance: distance from the household to the nearest dealer of agro-chemicals and other inputs (km)
# soil_fertility_class: soil fertility according to the farmer
# literacy: literacy of the household head

## NEW VALUES
# fertilizer_type: NK (17-0-17)
# land_prep_method: levelling
# fungicide_product: bronopol, isoprothiolane, propineb


carob_script <- function(path) {

"
Area-Based Farm Household Survey in the Mekong Delta, Vietnam (2014)

Datasets from the Area-Based Farm Household Survey in 11 provinces from the Mekong Delta River in Vietnam. The Metrics and Indicators for Tracking in GRiSP (MISTIG) main objective is to collect quantitative data from rice farm households in South and South East Asia for the purpose of monitoring progress towards Global Rice Science Partnership (GRiSP) intermediate development outcomes (IDOs). Other objectives: To provide insight into constraints to adoption, adoption, technology targeting, evaluation, and impact assessment. To make data available for scientists at social sciences and other departments of IRRI for research and publication purposes (2024-07-02)
"

	issues <- "
	The abstract mentions 11 provinces, but there are data for 9 provinces.
	Rice yields above 12 t/ha (70 records, up to 14.3 t/ha) are very high; they are kept as reported.
	Low fertilizer rates (< 60 kg/ha, 12 household-seasons) may be for a part of the parcel.
	Active ingredients of pesticide brands were not checked with product labels; most brands with few records are 'unknown'.
	Moisture content is not reported; the manual asks for the fresh weight of paddy.
"

	notes <- "
	One record per household, parcel, season and variety (D2&D3).
	Modules F and G (labour, costs, fertilizer, pesticides, irrigation) are for the largest rice parcel of the household only.
	Inputs were divided by the rice area of that parcel, and are NA for other parcels.
	Labour is in person-days (persons x days x hours / 8); household labour includes exchange labour.
	Pesticides that were recorded with the wrong type (e.g. a fungicide as insecticide) were moved to the correct type.
	Costs were converted from 1000 VND to VND.
	N, P and K are NA if a compound fertilizer without a grade ('NPK', 'complete', 'others') was used.
	'di ammonium sulfate' in the data is DAP (18-46-0).
	Planting and harvest years are from the survey period (November 2013 to October 2014).
	Yield is NA if below 1.5 t/ha for rice (2 records), and for one maize record (17 t/ha).
	Records without an identified crop ('Others', or missing) were removed (176 records).
	Fertilizer amounts above 2000 kg/ha are NA (4 household-seasons).
	Area, production and seed were off by a factor of 10 for one parcel of HH 10013, 10134, 10874 and 11675; corrected.
	Two duplicate records of HH 11750 were removed.
	Fourteen coordinates more than 15 km from the other households in the commune were replaced by the commune median.
	The commune median was also used for 14 households without coordinates.
	NOT PROCESSED
	C1, C4, C3 (tools, assets, draft animals), D4, E, F3.2, F7, F8, G8, G9 (adoption and preferences), F5 (post-harvest).
	G6 and G7 (rodenticides and other chemicals), I to L (disposal, marketing, consumption, income), N, O, Q, T, U.
	Quantities of pesticides, because the concentration of the active ingredients is not known.
"

	uri <- "doi:10.7910/DVN/6LSM9X"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "IRRI;IITA",
		publication = NA,
		project = "GRiSP",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_completion = 80,
		carob_contributor = "Blessing Dzuda",
		carob_LLM = "Claude Opus 5.6",
		carob_date = "2026-05-22",
		carob_effort = NA,
		design = NA
	)

	get_dta <- function(name) {
		carobiner::read.dta(ff[basename(ff) == paste0(name, "_VN_final.dta")], FALSE)
	}
	r1 <- carobiner::read.dta(ff[basename(ff) == "A1toA3-Household_information_VN_final-non sensitive data.dta"], FALSE)
	r2 <- get_dta("A4-GPS")
	r3 <- carobiner::read.dta(ff[basename(ff) == "B-Household_characteristics_VN_final-non sensitive data.dta"], FALSE)
	r4 <- get_dta("C2-Farm_machinery")
	r5 <- get_dta("D1-Landholding_information")
	r6 <- get_dta("D2&D3-Plot_list_&_Rice_varieties_and_seeds")
	r7 <- get_dta("F1-Seedbed_establishment")
	r8 <- get_dta("F2-Land_preparation")
	r9 <- get_dta("F3.1-Crop_establishment")
	r10 <- get_dta("F4-Harvesting_and_threshing")
	r11 <- get_dta("F6.1-Water_management")
	r12 <- get_dta("G1.1-Fertilizer_application")
	r13 <- get_dta("G1.2-Fertilizer_use")
	r14 <- get_dta("G2.1-Insecticide_application")
	r15 <- get_dta("G2.2-Insecticide_use")
	r16 <- get_dta("G3.1-Herbicide_application")
	r17 <- get_dta("G3.2-Herbicide_use")
	r18 <- get_dta("G4.1-Fungicide_application")
	r19 <- get_dta("G4.2-Fungicide_use")
	r20 <- get_dta("G5.1-Molluscicide_application")
	r21 <- get_dta("G5.2-Molluscicide_use")
	r22 <- get_dta("H-Prod_&_sale_of_rice_products")
	r23 <- get_dta("M-Economic_condition")
	r24 <- get_dta("P-Access_facilities_&_services")
	r25 <- get_dta("R-Membership_in_organizations")
	r26 <- get_dta("S-Capacity_building")

	seasons <- c("4"="summer", "5"="winter")
	get_season <- function(x) unname(seasons[as.character(x)])
	paste_na <- function(x) {
		x <- sort(unique(x[!is.na(x)]))
		if (length(x) == 0) NA else paste(x, collapse=";")
	}
	hs <- c("hhid", "season")

	## location
	provinces <- c("Kien Giang", "An Giang", "Long An", "Dong Thap", "Soc Trang", "Tien Giang", "Can Tho", "Tra Vinh", "Hau Giang")
	proper <- function(x) carobiner::fix_name(trimws(x), "title")
	d1 <- data.frame(
		hhid = as.character(r1$HHID),
		adm1 = provinces[r1$vietnam_state],
		adm2 = proper(r1$vietnam_District),
		adm3 = proper(r1$vietnam_commune),
		location = proper(r1$vietnam_village),
		interview_date = as.character(as.Date(substr(r1$Interview_Date, 1, 10), format="%d/%m/%Y"))
	)
	d1$adm3[d1$adm3 == "Heip Hung"] <- "Hiep Hung"
	d2 <- data.frame(
		hhid = as.character(r2$HHID),
		longitude = r2$Longitude,
		latitude = r2$Latitude
	)
	d1 <- merge(d1, d2, by="hhid", all.x=TRUE)
	com <- stats::aggregate(cbind(mlon=longitude, mlat=latitude) ~ adm1 + adm2 + adm3, data=d1, stats::median)
	d1 <- merge(d1, com, by=c("adm1", "adm2", "adm3"), all.x=TRUE)
	dst <- sqrt((d1$longitude - d1$mlon)^2 + (d1$latitude - d1$mlat)^2) * 111
	i <- is.na(dst) | (dst > 15)
	d1$longitude[i] <- d1$mlon[i]
	d1$latitude[i] <- d1$mlat[i]
	d1$geo_from_source <- !i
	d1$geo_uncertainty <- ifelse(i, 5000, NA)
	d1$mlon <- d1$mlat <- NULL

	## household
	size <- data.frame(
		hhid = as.character(r3$HHID),
		hh_size = 1L,
		hh_adult_women = as.integer(r3$Gender == 2 & r3$year_birth <= 1996),
		hh_adult_men = as.integer(r3$Gender == 1 & r3$year_birth <= 1996),
		hh_child_18 = as.integer(r3$year_birth > 1996)
	)
	size <- stats::aggregate(size[-1], size["hhid"], sum)
	head <- r3[r3$Relation == 1, ]
	occupation <- c("0"="none", "1"="farmer", "3"="agricultural laborer", "4"="carpentry or masonry", "5"="driver", 
			"6"="village officer", "7"="teacher")
	head <- data.frame(
		hhid = as.character(head$HHID),
		is_head = TRUE,
		sex = c("male", "female")[head$Gender],
		age = 2014 - head$year_birth,
		civil_status = c("single", "married", "divorced", "widowed")[head$Marital_status],
		literacy = c("cannot read and write", "can sign only", "can read only", "can read and write")[head$Literacy],
		education_years = head$Education,
		occupation = occupation[as.character(head$Occupation_Primary)],
		# recorded as the first year in farming
		farming_experience = 2014 - head$Years_in_farming
	)
	tools <- c("1"="four-wheel tractor", "2"="two-wheel tractor", "3"="truck", "4"="blade harrow", "5"="treadle pump", "6"="rower pump", 
		"7"="sprinkler", "8"="submersible pump", "9"="electric pump", "10"="electric pump", "11"="electric pump", "12"="diesel pump", 
		"13"="diesel pump", "14"="diesel pump", "15"="transplanter", "16"="seed drill", "17"="drum seeder", "18"="rotavator", "19"="weeder", 
		"20"="power sprayer", "21"="harvester", "23"="thresher", "24"="combine harvester", "26"="dryer", "27"="chaff cutter", 
		"29"="rice mill", "30"="none")
	equip <- data.frame(hhid=as.character(r4$HHID), farm_equipment=tools[as.character(r4$machineries)])
	equip <- stats::aggregate(equip["farm_equipment"], equip["hhid"], paste_na)
	eco <- data.frame(hhid=as.character(r23$HHID), wealth_class=c("rich", "average", "poor", "very poor")[r23$economic_condition])
	org <- stats::aggregate(list(farmer_group=r25$Organizations_type %in% 3), list(hhid=as.character(r25$HHID)), any)
	train <- stats::aggregate(list(training=r26$Yes_no_training %in% 1), list(hhid=as.character(r26$HHID)), any)
	r24$hhid <- as.character(r24$HHID)
	x <- r24[r24$Facilities %in% 2, ]
	market <- stats::aggregate(list(market_distance=x$distance_from_residence), x["hhid"], min)
	x <- r24[r24$Facilities %in% 3, ]
	input <- stats::aggregate(list(input_distance=x$distance_from_residence), x["hhid"], min)

	## land
	soils <- c("1"="sand", "2"="clay", "3"="loam", "4"="clay loam", "5"="sandy loam", "6"="silt")
	tenure <- c("owned", "rented in", "sharecropped in", "rented out", "sharecropped out", "mortgaged in", "mortgaged out")
	d5 <- data.frame(
		hhid = as.character(r5$HHID),
		plot_id = as.character(r5$Plot_ID),
		survey_parcel = r5$survey_parcel == 1,
		parcel_type = r5$Plot_type,
		area = r5$Area_ / 10000,
		land_tenure = tenure[r5$Ownership_status],
		soil_texture = unname(soils[as.character(r5$Soil_type)]),
		soil_fertility_class = c("high", "average", "low")[r5$soil_fertile],
		soil_constraint = c("1"="drought", "2"="submergence", "3"="salinity", "4"="acidity", "5"="none")[as.character(r5$serious_soil_constraints)],
		irrigation_source = c("canal", "groundwater", "groundwater", "surface water", "none")[r5$Source_irrig_W],
		irrigated = r5$Source_irrig_W != 5,
		irrigation_lifting = c("manual", "electric pump", "diesel pump")[r5$Energy_irrig]
	)
	d5$irrigation_lifting[!(d5$irrigated %in% TRUE)] <- NA
	
	out <- d5$land_tenure %in% c("rented out", "sharecropped out", "mortgaged out")
	own <- d5$land_tenure == "owned"
	land <- data.frame(
		farmland = d5$area * (!out),
		farmland_owned = d5$area * (own | out),
		farmland_rentedin = d5$area * (!own & !out),
		farmland_rentedout = d5$area * out
	)
	land <- stats::aggregate(land, d5["hhid"], sum)
	names(d5)[names(d5) == "area"] <- "parcel_area"
	d5$parcel_type <- NULL

	## crops
	# the parcel was entered twice in both seasons
	v <- c("HHID", "Plot_ID", "season_plot", "Variety_Name", "Area", "Quantity_")
	r6 <- r6[!((r6$HHID == 11750) & duplicated(r6[v])), ]

	d6 <- data.frame(
		hhid = as.character(r6$HHID),
		plot_id = as.character(r6$Plot_ID),
		season = get_season(r6$season_plot),
		crop = c("1"="rice", "4"="maize", "6"="vegetable")[as.character(r6$Name_Crop)],
		variety = trimws(r6$Variety_Name),
		planting_method = c("1"="transplanting", "2"="broadcasting", "3"="broadcasting", "4"="line sowing", "5"="line sowing")[as.character(r6$method_crop_est)],
		transplanting_days = as.numeric(trimws(r6$no_days_seedbed)),
		field_size = r6$Area / 10000,
		production = ifelse(r6$unit_production == 3, r6$Quantity_, NA),
		seed_rate = r6$Seed_rate,
		crop_price = r6$Farm_Gate_Price,
		seed_price = ifelse(r6$Price_of_seeds > 0, r6$Price_of_seeds * 1000, NA),
		seed_source = c("1"="own", "2"="neighbour", "3"="trader", "4"="input dealer", "5"="government", "6"="private seed grower", "7"="NGO")[as.character(r6$Source_seed)],
		plant_month = r6$date_tpr_month,
		harvest_month = r6$harvesting_date_month,
		stress = c("1"="drought", "2"="drought", "3"="flood", "4"="flood", "5"="soil salinity", "6"="cold", "7"="pests", "8"="disease", 
				"9"="rodents", "10"="pests", "11"="weeds", "12"="none", "90"="other")[as.character(r6$stresses)],
		crop_loss = r6$prod_loss_crop
	)
	d6$transplanting_days[d6$transplanting_days > 60 | !(d6$planting_method %in% "transplanting")] <- NA
	# to match with the disposal data
	d6$key <- paste(gsub(" ", "", toupper(d6$variety)), d6$production)
	d6$variety[d6$variety == ""] <- NA

	# remove unidentified crops. The rows of r6 have the same order
	i <- !is.na(d6$crop)
	d6 <- d6[i, ]
	r6 <- r6[i, ]

	# price is in 1000 VND/kg, or VND/kg for a few records. It is zero if nothing was sold 
	unit <- is.na(r6$plot_unit) | (r6$plot_unit == 1) | (r6$Name_Crop %in% 1)
	p <- d6$crop_price
	p[p == 0 | !unit] <- NA
	d6$crop_price <- ifelse(p > 100, p, p * 1000)

	# not possible
	d6$crop_loss[d6$crop_loss > 20000] <- NA
	d6$variety[d6$crop != "rice" & d6$variety == "IR 50404"] <- NA

	# area, production and seed are ten times too low or too high. See D1, and the fertilizer rates 
	f <- rep(1, nrow(d6))
	f[d6$hhid == "10013" & d6$plot_id == "2"] <- 10
	f[d6$hhid %in% c("10134", "11675") & d6$season %in% "winter"] <- 10
	f[d6$hhid == "10874" & d6$season %in% "summer"] <- 0.1
	d6$field_size <- d6$field_size * f
	d6$production <- d6$production * f
	d6$seed_rate <- d6$seed_rate * f / d6$field_size

	d6$field_size[d6$field_size == 0] <- NA
	d6$yield <- d6$production / d6$field_size
	rice <- d6$crop %in% "rice"
	d6$yield[which((rice & (d6$yield < 1500)) | (d6$crop == "maize" & d6$yield > 15000))] <- NA

	pyear <- ifelse(d6$season == "winter" & d6$plant_month > 8, 2013, 2014)
	hyear <- pyear + (d6$harvest_month < d6$plant_month)
	duration <- (d6$harvest_month - d6$plant_month) %% 12
	d6$planting_date <- ifelse(is.na(d6$plant_month), "2014", paste0(pyear, "-", formatC(d6$plant_month, width=2, flag="0")))
	d6$harvest_date <- ifelse(is.na(d6$harvest_month) | (duration > 6) | (duration < 2), NA, 
			paste0(hyear, "-", formatC(d6$harvest_month, width=2, flag="0")))
	d6$plant_month <- d6$harvest_month <- NULL

	## disposal, for records that are unique by season, variety and production
	d7 <- data.frame(
		hhid = as.character(r22$HHID),
		season = get_season(r22$sale_season),
		key = paste(gsub(" ", "", toupper(r22$variety_sale)), r22$Total_Qty_harvested),
		crop_amount_sold = r22$Qty_sold + r22$Quantity_Stored,
		crop_amount_consumed = r22$Qty_consumption
	)
	k <- c(hs, "key")
	dup <- function(x) duplicated(x) | duplicated(x, fromLast=TRUE)
	d7 <- d7[!dup(d7[k]), ]
	d6$n <- dup(d6[k])
	d6 <- merge(d6, d7, by=k, all.x=TRUE)
	v <- c("crop_amount_sold", "crop_amount_consumed")
	d6[d6$n, v] <- NA
	# production was corrected for these households, see above
	d6[d6$hhid %in% c("10013", "10134", "10874", "11675"), v] <- NA
	d6$key <- d6$n <- d6$production <- NULL
	
	## area of the largest rice parcel, by season
	d <- merge(d6, d5, by=c("hhid", "plot_id"), all.x=TRUE)
	main <- d[d$survey_parcel & (d$crop %in% "rice") & !is.na(d$season), ]
	area <- stats::aggregate(list(area=main$field_size), main[c(hs, "parcel_area")], sum)
	# the area of the varieties exceeds that of the parcel for three households 
	area$area <- pmin(area$area, area$parcel_area)
	area$parcel_area <- NULL
	
	## labour and costs of the operations. The modules have the same variables, with a different prefix
	get_labour <- function(r, operation, prefix, amount="amount") {
		r <- as.data.frame(r)
		names(r) <- tolower(names(r))
		get <- function(x) as.numeric(r[[grep(paste0("^", prefix, x, "$"), names(r))]])
		data.frame(
			hhid = as.character(r$hhid),
			season = get_season(r$season_plot),
			operation = operation,
			plot_labour_hh = get("ofe_person") * get("ofe_day") * get("ofe_hours") / 8,
			plot_labour_hired = get("hired_person") * get("hired_day") * get("hired_hours") / 8,
			cost = get(amount) * 1000
		)
	}
	labour <- rbind(
		get_labour(r7, "planting", ""),
		get_labour(r8, "land_prep", "land_prep_"),
		get_labour(r9, "planting", "crop_estab_"),
		get_labour(r10, "harvest", "harv_thresh_"),
		get_labour(r11, "irrigation", "wm_"),
		get_labour(r12, "fertilizer_app", "fertilizers_"),
		get_labour(r14, "insecticide_app", "insecticides_"),
		get_labour(r16, "herbicide_app", "herbicides?_"),
		get_labour(r18, "fungicide_app", "fungicide_"),
		get_labour(r20, "molluscicide_app", "molluscicide_")
	)
	# not possible
	labour$cost[labour$cost < 0] <- NA
	lab <- stats::aggregate(labour[c("plot_labour_hh", "plot_labour_hired")], labour[hs], sum)
	lab$plot_labour <- lab$plot_labour_hh + lab$plot_labour_hired
	inputs <- merge(area, lab, by=hs, all.x=TRUE)
	inputs$labour <- inputs$plot_labour / inputs$area
	for (op in c("land_prep", "planting", "harvest", "irrigation")) {
		x <- labour[labour$operation == op, ]
		x <- stats::aggregate(x["cost"], x[hs], sum)
		names(x)[3] <- paste0(op, "_cost")
		inputs <- merge(inputs, x, by=hs, all.x=TRUE)
		inputs[[paste0(op, "_cost")]] <- inputs[[paste0(op, "_cost")]] / inputs$area
	}

	power <- c("1"="manual", "2"="animal", "3"="2 wheel tractor", "4"="4 wheel tractor", "5"="floating tiller")
	d8 <- data.frame(
		hhid = as.character(r8$HHID),
		season = get_season(r8$season_plot),
		land_prep_method = c("2"="ploughing", "3"="harrowing", "4"="rotovating", "5"="levelling")[as.character(r8$land_prep_Activity)],
		land_prep_implement = power[as.character(r8$land_prep_power_used)]
	)
	d8 <- d8[!is.na(d8$land_prep_method), ]
	d8 <- stats::aggregate(d8[-(1:2)], d8[hs], paste_na)
	inputs <- merge(inputs, d8, by=hs, all.x=TRUE)

	d10 <- data.frame(
		hhid = as.character(r10$HHID),
		season = get_season(r10$season_plot),
		harvest_method = c("1"="manual", "8"="reaper", "11"="combine harvester")[as.character(r10$harv_thresh_power_used)]
	)
	d10 <- d10[r10$harv_thresh_Activity %in% c(1, 3), ]
	d10 <- stats::aggregate(d10["harvest_method"], d10[hs], paste_na)
	inputs <- merge(inputs, d10, by=hs, all.x=TRUE)

	d11 <- data.frame(
		hhid = as.character(r11$HHID),
		season = get_season(r11$season_plot),
		awd = r11$Water_mgt %in% 1
	)
	d11 <- stats::aggregate(d11["awd"], d11[hs], any)
	d11$irrigation_scheduling <- ifelse(d11$awd, "alternate wetting and drying", NA)
	d11$awd <- NULL
	inputs <- merge(inputs, d11, by=hs, all.x=TRUE)

	## fertilizer
	ferts <- data.frame(
		code = c(1:10, 90),
		fertilizer_type = c("urea", "NP", "DAS", "NPK", "KCl", "DAP", "SSP", "NPK", "ZnSO4", "NK", "unknown"),
		N = c(46, 16, 21, NA, 0, 18, 0, NA, 0, 17, NA),
		P = c(0, 20, 0, NA, 0, 46, 18, NA, 0, 0, NA),
		K = c(0, 0, 0, NA, 60, 0, 0, NA, 0, 17, NA)
	)
	d13 <- data.frame(
		hhid = as.character(r13$HHID),
		season = get_season(r13$season_plot),
		code = ifelse(is.na(r13$fertilizer_use_fertilizers_appli), 90, r13$fertilizer_use_fertilizers_appli),
		# the date is relative to sowing or transplanting
		DAP = as.integer(ifelse(r13$fertilizer_use_dat_das > 120, NA, r13$fertilizer_use_dat_das)),
		application = r13$fertilizer_use_no_application,
		fertilizer_amount = r13$fertilizer_use_quantity,
		fertilizer_cost = r13$fertilizer_use_quantity * r13$fertilizer_use_price * 1000
	)
	d13 <- merge(d13, ferts, by="code") |> merge(area, by=hs)
	d13$fertilizer_amount <- d13$fertilizer_amount / d13$area
	d13$fertilizer_cost <- d13$fertilizer_cost / d13$area
	d13$N_fertilizer <- d13$fertilizer_amount * d13$N / 100
	d13$P_fertilizer <- d13$fertilizer_amount * d13$P / 229
	d13$K_fertilizer <- d13$fertilizer_amount * d13$K / 120.51
	fv <- c("fertilizer_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer")
	fert <- merge(stats::aggregate(d13[c(fv, "fertilizer_cost")], d13[hs], sum), 
				stats::aggregate(d13["fertilizer_type"], d13[hs], paste_na), by=hs)
	x <- d13[!(d13$N %in% 0), ]
	x <- stats::aggregate(list(N_splits=x$application), x[hs], \(i) length(unique(i)))
	fert <- merge(fert, x, by=hs, all.x=TRUE)
	# implausible, perhaps because of a wrong area 
	fert[which(fert$fertilizer_amount > 2000), c(fv, "fertilizer_cost")] <- NA
	fert$fertilizer_used <- TRUE
	inputs <- merge(inputs, fert, by=hs, all.x=TRUE)

	## pesticides
	ai <- function(product, ...) data.frame(brand=c(...), product=product)
	insecticides <- rbind(
		ai("chlorantraniliprole;thiamethoxam", "VIRTAKO", "VIRTAKO 40WG", "VOLIAM"),
		ai("flubendiamide", "TAKUMI"),
		ai("pymetrozine", "CHESS", "CHESS 50WG", "NEWCHESS", "CHEES", "SIEU CHESS"),
		ai("quinalphos", "KINALUX", "KINALUX 25EC", "KINANLUX"),
		ai("indoxacarb", "INDO SUPER", "INDOXACARB", "AMMATE"),
		ai("fipronil", "REGENT", "GERENT", "REGEN", "CAGENT", "CAGENT 3G"),
		ai("cartab", "PADAN", "BADAN", "BADANG"),
		ai("chlorantraniliprole", "PREVATHON", "REVATHON", "REVARTHON"),
		ai("chlorpyrifos;cypermethrin", "TUNGCYDAN"),
		ai("emamectin benzoate", "ANGUN", "AMAMECTIN", "EMAMECTIN", "EMAPLANT", "EMAK"),
		ai("abamectin", "ABAMECTIN", "TIK ABAMEC", "AGBAMEC", "VIBAMEC", "ABA SUPER", "ABACOL", "AMECTINAIC", "TUNGMECTIN"),
		ai("fenobucarb", "BASSA", "BASA"),
		ai("diazinon", "BASUDIN", "BUSUDIN", "DIAZAN"),
		ai("dinotefuran", "OSHIN", "OSIN"),
		ai("thiamethoxam", "ACTARA"),
		ai("lambda-cyhalothrin", "KARATE"),
		ai("cypermethrin", "SHERPA", "CYPERAN"),
		ai("cypermethrin;alpha-cypermethrin", "CYPER ALPHA"),
		ai("alpha-cypermethrin", "SITEXALPHA"),
		ai("buprofezin", "APPLAUD"),
		ai("chlorpyrifos", "DIOPHOS", "DIAPHOS"),
		ai("ethoprop", "MOCAP"),
		ai("fenpropathrin", "DANITOL"),
		ai("imidacloprid", "ADMIRE O-TED"),
		ai("carbosulfan", "MARSHAL")
	)
	herbicides <- rbind(
		ai("pretilachlor", "SOFIT", "CANTACHLOR", "SONATO"),
		ai("cyhalofop-butyl;penoxsulam", "TOPSHOT"),
		ai("butachlor", "DIBOTA", "DIBUTA", "MECO 60EC", "BUTADI"),
		ai("bispyribac-sodium", "NOMINEE"),
		ai("pyrazosulfuron", "SIRIUS"),
		ai("pyribenzoxim", "PYANCHOR"),
		ai("quinclorac", "FACET", "PHACET"),
		ai("2,4-D", "2,4 D AMINE", "CO 2.4 D"),
		ai("cyhalofop-butyl", "CLINCHER", "CLIPER", "LINCHOR", "CYBU"),
		ai("glyphosate", "GLYPHOSAN", "KAPHOSAT"),
		ai("metolachlor", "DUAL"),
		ai("fenoxaprop-p-ethyl", "WHIP'S"),
		ai("paraquat dichloride", "GRAMOXONE", "GFAXONE")
	)
	fungicides <- rbind(
		ai("tricyclazole;propiconazole", "FILIA", "FILLIA"),
		ai("azoxystrobin;difenoconazole", "AMISTAR TOP", "AMISTARTOP", "AMISTATOP", "AMISTA TOP"),
		ai("propiconazole;difenoconazole", "TILT SUPER", "TILTSUPER", "TILT SUPPER", "TITL SUPER"),
		ai("propiconazole", "TILT"),
		ai("isoprothiolane", "FUAN", "FUJI ONE", "FUJI-ONE", "FUEL ONE"),
		ai("tricyclazole", "BEAM", "TRIZOLE", "TRIZOL", "TRIDOZOLE", "BIM"),
		ai("hexaconazole", "ANVIL", "ANVILL"),
		ai("bronopol", "TOTAN", "XANTOCIN"),
		ai("trifloxystrobin;tebuconazole", "NATIVO", "NAVITO"),
		ai("validamycin", "VALI", "VALIDAN", "VALIDACIN"),
		ai("kasugamycin", "KASUMIN", "KASUMI"),
		ai("propineb", "ANTRACOL"),
		ai("fosetyl-al", "ALIETTE")
	)
	molluscicides <- rbind(
		ai("metaldehyde", "TOXBAIT", "TOXBAIL", "TOXPAIT", "TOCBAIT", "TONBAIT", "TOXBAI", "BOLIS", "BOLIX", "POLIS", "BOLISH", "ANHEAD", "ANHAED", "ANHEAD 12GR", "HELIX"),
		ai("niclosamide", "SNAIL", "SNAIL CIDE", "SNAILICIDE", "SNIAL", "SANIL")
	)
	insecticides$type <- "insecticide"
	herbicides$type <- "herbicide"
	fungicides$type <- "fungicide"
	molluscicides$type <- "molluscicide"
	brands <- rbind(insecticides, herbicides, fungicides, molluscicides)
	get_pest <- function(r, class) {
		r <- as.data.frame(r)
		names(r) <- tolower(names(r))
		get <- function(x) r[[grep(x, names(r))]]
		data.frame(
			hhid = as.character(r$hhid),
			season = get_season(r$season_plot),
			class = class,
			DAP = as.integer(get("_dat_das$")),
			application = paste(class, get("_no_application$")),
			brand = toupper(trimws(get("_applied$")))
		)
	}
	pest <- rbind(get_pest(r15, "insecticide"), get_pest(r17, "herbicide"), get_pest(r19, "fungicide"), get_pest(r21, "molluscicide"))
	pest$DAP[pest$DAP > 120] <- NA
	pest <- merge(pest, brands, by="brand", all.x=TRUE)
	pest$product[is.na(pest$product)] <- "unknown"
	# some products were recorded in the module of another type of pesticide
	i <- !is.na(pest$type)
	pest$class[i] <- pest$type[i]
	types <- c("herbicide", "insecticide", "fungicide", "molluscicide")
	for (cl in types) {
		x <- pest[pest$class == cl, ]
		a <- merge(stats::aggregate(list(times=x$application), x[hs], \(i) length(unique(i))),
				stats::aggregate(x["product"], x[hs], \(i) paste_na(unlist(strsplit(i, ";")))), by=hs)
		names(a)[3:4] <- paste0(cl, c("_times", "_product"))
		inputs <- merge(inputs, a, by=hs, all.x=TRUE)
		used <- !is.na(inputs[[paste0(cl, "_times")]])
		inputs[[paste0(cl, "_used")]] <- used
		inputs[[paste0(cl, "_times")]][!used] <- 0L
	}
	# no labour, fertilizer or pesticide data
	inputs <- inputs[!(is.na(inputs$plot_labour) & is.na(inputs$fertilizer_used)), ]

	## combine
	inputs$area <- NULL
	inputs$survey_parcel <- TRUE
	inputs$crop <- "rice"
	d <- merge(d, inputs, by=c(hs, "crop", "survey_parcel"), all.x=TRUE)
	# labour per parcel can't be assigned to a single variety
	k <- d[c(hs, "plot_id")]
	d[dup(k), c("plot_labour", "plot_labour_hh", "plot_labour_hired")] <- NA
	d$survey_parcel <- NULL
	
	d <- merge(d, d1, by="hhid", all.x=TRUE) |> merge(size, by="hhid", all.x=TRUE) |> merge(head, by="hhid", all.x=TRUE) |>
		merge(land, by="hhid", all.x=TRUE) |> merge(equip, by="hhid", all.x=TRUE) |> merge(eco, by="hhid", all.x=TRUE) |> 
		merge(org, by="hhid", all.x=TRUE) |> merge(train, by="hhid", all.x=TRUE) |> 
		merge(market, by="hhid", all.x=TRUE) |> merge(input, by="hhid", all.x=TRUE)

	d$country <- "Vietnam"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$currency <- "VND"
	d$yield_isfresh <- ifelse(is.na(d$yield), NA, TRUE)
	d$yield_part <- ifelse(d$crop %in% c("rice", "maize"), "grain", NA)
	d$trial_id <- d$hhid

	## separate applications
	x6 <- d13[c(hs, "DAP", "fertilizer_type", fv)]
	x7 <- pest[c(hs, "DAP")]
	for (cl in types) {
		x7[[paste0(cl, "_product")]] <- ifelse(pest$class == cl, pest$product, NA)
	}
	dlong <- carobiner::bindr(x6, x7)
	id <- unique(d[!is.na(d$fertilizer_used), c(hs, "plot_id")])
	dlong <- merge(dlong[!is.na(dlong$DAP), ], id, by=hs)

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
