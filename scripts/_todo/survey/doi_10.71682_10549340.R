# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# planting_implement: happy seeder, super seeder
# fertilizer_type: nano urea

carob_script <- function(path) {

"
From farms to carbon markets: Farmers’ awareness, motivation, determinants, and impact of participating in carbon farming in India

This dataset was collected using two questionnaires developed by CIMMYT: the \"Household Survey Questionnaire\" and the \"Lead Farmer Survey Questionnaire\". The dataset includes comprehensive household-level, farm-level, plot-level, and village-level information related to carbon farming in India.
"

issues <- "
	The herbicides listed for the kharif season are wheat herbicides (metribuzin, clodinafop), and those listed for the rabi season are rice herbicides (pretilachlor, butachlor, bispyribac). The two tables were most likely swapped, and were used that way.
	The machines used in the kharif season only have a number. The numbers were assumed to be the same as for the rabi season, which has the names.
	Sugarcane yields of up to 185 t/ha are high, but not impossible, and were kept.
	For cotton and sugarcane, fertilizer is reported for both seasons. The amounts were added up, but it is possible that the same applications were reported twice.
	Wheat in the kharif season, and rice or soybean in the rabi season, are unlikely, but are reported for a few of the second plots. These may be errors.
	It is not clear if the groundnut yield is for grain or pods; pods were assumed.
"

notes <- "
	Survey of 841 households with 983 plots in Haryana and Madhya Pradesh, India, from July to October 2023. The data are for the kharif season of 2022 and the rabi season of 2022-23, with one record per plot and season.
	Yield, price, variety, dates and inputs were only asked for the first plot of each household. The second plot (142 households) has its area, crop, soil, tenure, irrigation and herbicide use.
	For 45 first plots, the crop in the plot table is not the same as the crop in the main table. The crop in the main table was used, as it is the one that the yield and inputs refer to.
	Cotton, sugarcane and ginger that were reported for both seasons are one crop, with one record and season \"kharif;rabi\".
	Crops reported as \"other\", or as other vegetables or pulses, were identified with the names in the plot table. Crops without a name, and fallow, were removed; fallow is in previous_crop as \"none\".
	Areas were converted to hectares with the number of local units per acre that each household reported. Production was reported in quintals (100 kg).
	Harvests of zero have yield NA. One maize crop was not harvested because of an accident; it had been entered as chickpea.
	N, P and K are NA if a compound fertilizer without a formula was used. \"Potash\" is KCl, and \"Super\" is SSP. Zinc, sulphur, micronutrients and growth stimulants do not affect N, P and K, and are not in fertilizer_type.
	The fertilizer rates of one plot are NA, as the amount of urea (300 quintal on 6 acres) is impossible. N rates above 600 kg/ha are NA. Seed rates of sugarcane are NA (units not clear), as is one of wheat (19.8 t/ha).
	previous_crop_burnt is only known for the rabi season. Prices below 1 INR/kg are NA, and so are household sizes of 57 and 63 (three households) and more than 50 irrigations.
	sex is that of the respondent. The number of animals of the household is in long, linked by hhid; it does not separate goats and sheep, and chickens and ducks (poultry).
	NOT PROCESSED: names and amounts of herbicides, pesticides, zinc, sulphur and biofertilizer; hours of irrigation and pumping cost; laser levelling; use of the residues.
	NOT PROCESSED: participation in, and opinions about carbon farming; climate change; adoption of technologies; assets and income; survey of lead farmers.
"

	uri <- "doi:10.71682/10549340"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT",
		publication = "doi:10.1080/14693062.2024.2416497",
		project = "TAFSSA",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_completion = 75
	)

	f1 <- ff[basename(ff) == "Carbon Farming HH 2023 CIMMYT Survey Data_1.xlsx"]

	# r1: plots (one or two per household)
	r1 <- carobiner::read.excel(f1, sheet="Plot_inf_details", col_types="text")
	# r2: household, and production of the first plot
	r2 <- carobiner::read.excel(f1, sheet="Carbon_farming_Main_sheet", col_types="text")
	# r3, r4: mineral fertilizer
	r3 <- carobiner::read.excel(f1, sheet="Chem_fert_kh_details", col_types="text")
	r4 <- carobiner::read.excel(f1, sheet="Chem_fert_rb_details", col_types="text")
	# r5: livestock
	r5 <- carobiner::read.excel(f1, sheet="Amenities_livestock_details", col_types="text")
	# r6, r7: seed
	r6 <- carobiner::read.excel(f1, sheet="Planting_material_kh_details", col_types="text")
	r7 <- carobiner::read.excel(f1, sheet="Planting_material_rb_details", col_types="text")
	# r8, r9: machines
	r8 <- carobiner::read.excel(f1, sheet="Machinea_kh_details", col_types="text")
	r9 <- carobiner::read.excel(f1, sheet="Machine_rb_details", col_types="text")
	# r10: herbicides for wheat (in the table for the kharif season)
	r10 <- carobiner::read.excel(f1, sheet="Herbicides_kh_details", col_types="text")
	# r11, r12: insecticides and fungicides
	r11 <- carobiner::read.excel(f1, sheet="Pesticides_kh_details", col_types="text")
	r12 <- carobiner::read.excel(f1, sheet="Pesticides_rb_details", col_types="text")

	# the household table has the factor to convert local units to hectares
	r2$ha_unit <- 0.4046863 / ifelse(r2$Land_unit == "Acre", 1, as.numeric(r2$Land_unit_convertion))

	cropnames <- c(
		Cotton = "cotton", Soybean = "soybean", Maize = "maize", Wheat = "wheat",
		Groundnut = "groundnut", Sorghum = "sorghum", Basmati_Rice = "rice",
		Course_Rice = "rice", Sugarcane = "sugarcane", Chillies = "chili pepper",
		Bengal_gram = "chickpea", "Mustard/Rapeseed" = "mustard", Pearl_millet = "pearl millet",
		"Brinjal"="eggplant", "GINGER"="ginger", "Broad bean"="faba bean", "Cucumber"="cucumber",
		"Flax"="flax", "Flax seed"="flax", "Garlic"="garlic", "Green peas"="pea", "India  peas"="pea",
		"Indian pea"="pea", "Indian peas"="pea", "Kheshari"="grass pea",
		"\u0932\u0939\u0938\u0941\u0928 \u0915\u0940 \u0916\u0947\u0924\u0940 \u0915\u093f\u092f\u093e \u0925\u093e"="garlic", "\u0932\u0939\u0938\u0942\u0928"="garlic",
		Fallow = "none"
	)

	# plots: general information
	i <- match(r1$HH_ID, r2$HH_ID)
	first <- !duplicated(r1$HH_ID)
	p <- data.frame(
		hhid = r1$HH_ID,
		field_id = r1$Index,
		first = first,
		soil_type = r1$Soil_type,
		soil_quality = unname(c(high_fertile="high", medium_fertile="medium", low_fertile="low")[r1$Soil_fert]),
		land_tenure = unname(c(owned="owned", leased_in="leased", shared_in="sharecropped", others="other")[r1$Plot_tenure]),
		irrigated = r1$Plot_irr %in% c("always", "sometimes")
	)
	src <- unname(c("open-well"="groundwater", "Canal"="canal", "River"="river", "Pond/tank"="pond")[r1$Plot_irr_source_other])
	tube <- r1$Plot_irr_source_tw_gw %in% "Yes"
	p$irrigation_source <- ifelse(tube & !is.na(src) & (src != "groundwater"), paste0("groundwater;", src), ifelse(tube, "groundwater", src))
	p$irrigation_source[!p$irrigated] <- "none"

	# crop groups (e.g. "Other") for which there is a name in the plot table
	groups <- c("Other", "Oth_vegetables", "oth_Pulses/legumes", "Oth_oil-crops")

	# kharif 2022
	kh <- data.frame(p,
		season = "kharif",
		group = ifelse(first, r2$Plot_kh_crp_2022[i], r1$Plot_crop_kh),
		field_size = as.numeric(ifelse(first, r2$Plot_area_kh[i], r1$Plot_area)) * r2$ha_unit[i],
		irrigation_number = as.integer(r1$Plot_irr_nr_kh),
		herbicide_times = as.integer(r1$Plot_herb_nr_kh)
	)
	kh$herbicide_used <- kh$herbicide_times > 0
	j <- kh$group %in% groups
	kh$group[j] <- r1$Plot_crop_kh_others[j]
	# maize that could not be harvested, according to the comments and the plot table
	kh$group[kh$first & (kh$group %in% "Bengal_gram") & (r1$Plot_crop_kh == "Maize")] <- "Maize"
	kh$crop <- unname(cropnames[kh$group])

	# rabi 2022-23
	rb <- data.frame(p,
		season = "rabi",
		group = ifelse(first, r2$Plot_crp_rb[i], r1$Plot_crop_rb),
		field_size = as.numeric(ifelse(first, r2$Plot_area_rb[i], r1$Plot_area)) * r2$ha_unit[i],
		irrigation_number = as.integer(r1$Plot_irr_nr__rb),
		herbicide_times = NA_integer_,
		herbicide_used = NA
	)
	j <- rb$group %in% groups
	rb$group[j] <- r1$Plot_crop_rb_other[j]
	rb$crop <- unname(cropnames[rb$group])
	# herbicide for wheat, only known for the first plot
	hb <- r10$HH_ID[!(tolower(r10$Inp_herbicide_nm_kh) %in% c("ni", "na"))]
	rb$herbicide_used[rb$first] <- rb$hhid[rb$first] %in% hb
	kh$previous_crop_burnt <- NA
	rb$previous_crop_burnt <- unname(c("No"=FALSE, "Yes-fully"=TRUE, "Yes-partly"=TRUE)[r1$Plot_crp_res_burn_kh])
	kh$previous_crop <- NA
	rb$previous_crop <- kh$crop

	# the second plot has no information on yield, seed, dates, etc.
	months <- c(Jan="01", Feb="02", Mar="03", Apr="04", May="05", Jun="06", Jul="07", Aug="08", Sep="09", Oct="10", Nov="11", Dec="12")
	kh2 <- data.frame(
		hhid = r2$HH_ID,
		first = TRUE,
		harvest = as.numeric(r2$Crp_prdtn_ql_2022_kh) * 100,
		crop_price = as.numeric(r2$Price_kh_rs_ql) / 100,
		percentage_sold = as.numeric(r2$Grain_share_mktd_2022_kh),
		variety = r2$Pltng_mat_inp_nm,
		seed_source = r2$Plot_seed_source_kh,
		planting_date = paste0("2022-", months[r2$Plot_rice_sow_2022_month]),
		harvest_date = paste0("2022-", months[r2$Plot_kh_crp_harv_month_2022]),
		harvest_method = ifelse(r2$Plot_kh_crp_ch_2022 == "Yes", "combine harvester", NA),
		OM_used = r2$Ani_mnr_kh == "used" | r2$Grn_mnr_kh == "used",
		manure = r2$Inp_ani_mnr_nm_kh,
		green_manure = r2$Grn_mnr_kh == "used",
		OM_harvest = as.numeric(r2$Qty_inp_season_ani_mnr_kh) * 100
	)
	rb2 <- data.frame(
		hhid = r2$HH_ID,
		first = TRUE,
		harvest = as.numeric(r2$Crp_prdtn_ql_rb) * 100,
		crop_price = as.numeric(r2$Price_rb_rs_ql) / 100,
		percentage_sold = as.numeric(r2$Grain_share_mktd_rb),
		variety = r2$Rb_crp_var,
		seed_source = NA,
		# long duration crops (cotton, sugarcane) were planted in the first half of 2022
		planting_date = paste0(ifelse((r2$Crop_sow_month_rb %in% c("Jan", "Feb", "Mar")) & !(r2$Plot_crp_rb %in% c("Cotton", "Sugarcane")), "2023-", "2022-"), months[r2$Crop_sow_month_rb]),
		harvest_date = paste0(ifelse(r2$Crop_harv_month_rb %in% c("Oct", "Nov", "Dec"), "2022-", "2023-"), months[r2$Crop_harv_month_rb]),
		harvest_method = NA,
		OM_used = r2$Ani_mnr_rb == "used" | r2$Grn_mnr_rb == "used",
		manure = r2$Inp_ani_mnr_nm_rb,
		green_manure = r2$Grn_mnr_rb == "used",
		OM_harvest = as.numeric(r2$Qty_inp_season_ani_mnr_rb) * 100
	)

	# seed (kg)
	s1 <- data.frame(hhid=r6$HH_ID, unit=r6$Pltng_mat_inp_unit_kh, qty=as.numeric(r6$Qty_inp_season_pltng_mat_kh))
	s2 <- data.frame(hhid=r7$HH_ID, unit=r7$Pltng_mat_inp_unit_rb, qty=as.numeric(r7$Qty_inp_season_pltng_mat_rb))
	s1$seed <- s1$qty * ifelse(s1$unit == "Quintal", 100, 1)
	s2$seed <- s2$qty * ifelse(s2$unit == "Quintal", 100, 1)
	kh2 <- merge(kh2, stats::aggregate(seed ~ hhid, s1, sum), by="hhid", all.x=TRUE)
	rb2 <- merge(rb2, stats::aggregate(seed ~ hhid, s2, sum), by="hhid", all.x=TRUE)

	# mineral fertilizer (kg), with the fractions of N, P and K
	comp <- data.frame(
		product = c("Urea", "DAP", "SSP", "Super", "Potash", "MOP", "NPK", "NPK (19:19:19)", "NPK (12:32:16)", "MKP (00:52:34)", "NOP (13:00:45)", "Nano urea"),
		type = c("urea", "DAP", "SSP", "SSP", "KCl", "KCl", "NPK", "NPK", "NPK", "MKP", "KNO", "nano urea"),
		N = c(46, 18, 0, 0, 0, 0, NA, 19, 12, 0, 13, 0) / 100,
		P = c(0, 46, 16, 16, 0, 0, NA, 19, 32, 52, 0, 0) / 229,
		K = c(0, 0, 0, 0, 60, 60, NA, 19, 16, 34, 45, 0) / 120.51
	)
	z1 <- data.frame(hhid=r3$HH_ID, season="kharif", product=r3$Chem_fert_nm_kh, unit=r3$Chem_fert_inp_unit_kh, qty=as.numeric(r3$Qty_inp_season_chem_fert_kh))
	z2 <- data.frame(hhid=r4$HH_ID, season="rabi", product=r4$Inp_chem_fert_nm_rb, unit=r4$Inp_chem_fert_rb_unit, qty=as.numeric(r4$Qty_inp_season_chem_fert_rb))
	z <- merge(rbind(z1, z2), comp, by="product")
	z$qty <- z$qty * ifelse(z$unit == "Quintal", 100, 1)
	# impossible amount: 30 t of urea on 2.4 ha
	z$qty[z$product == "Urea" & z$qty == 30000] <- NA
	z[, c("N", "P", "K")] <- z[, c("N", "P", "K")] * z$qty
	nutr <- stats::aggregate(z[, c("N", "P", "K")], z[, c("hhid", "season")], sum)
	ftype <- stats::aggregate(list(fertilizer_type=z$type), z[, c("hhid", "season")], \(x) paste(sort(unique(x)), collapse=";"))
	fert <- merge(nutr, ftype, by=c("hhid", "season"))

	# machines, with the same numbers in both tables
	r8 <- r8[as.numeric(r8$Nr_operations_kh) > 0, ]
	r9 <- r9[as.numeric(r9$Nr_operations_rb) > 0, ]
	mach <- rbind(
		data.frame(hhid=r8$HH_ID, season="kharif", nr=r8$Machine_list_kh),
		data.frame(hhid=r9$HH_ID, season="rabi", nr=r9$Machine_list_rb),
		data.frame(hhid=r2$HH_ID, season="kharif", nr=r2$Other_machine_nm_kh),
		data.frame(hhid=r2$HH_ID, season="rabi", nr=r2$Other_machines_nm_rb)
	)
	mach$nr <- tolower(mach$nr)
	mach$tillage <- unname(c("1"="rotovator", "5"="cultivator", "6"="mouldboard plough", "disc harrow"="disc harrow", "plowed with oxen"="animal")[mach$nr])
	mach$seeder <- unname(c("2"="super seeder", "3"="happy seeder", "4"="seed drill", "seed drill"="seed drill")[mach$nr])
	till <- stats::aggregate(list(land_prep_implement=mach$tillage), mach[, c("hhid", "season")], \(x) paste(sort(unique(x)), collapse=";"))
	seeder <- stats::aggregate(list(planting_implement=mach$seeder), mach[, c("hhid", "season")], \(x) paste(sort(unique(x)), collapse=";"))
	till$land_prep_implement[till$land_prep_implement == ""] <- NA
	seeder$planting_implement[seeder$planting_implement == ""] <- NA

	pest <- rbind(
		data.frame(hhid=r11$HH_ID, season="kharif", name=r11$Pesticide_nm_kh),
		data.frame(hhid=r12$HH_ID, season="rabi", name=r12$Inp_pesticides_nm_rb)
	)
	pest <- unique(pest[!(tolower(pest$name) %in% c("ni", "na")), c("hhid", "season")])
	pest$pesticide_used <- TRUE

	kh <- merge(kh, kh2, by=c("hhid", "first"), all.x=TRUE)
	rb <- merge(rb, rb2, by=c("hhid", "first"), all.x=TRUE)
	d <- rbind(kh, rb)
	inp <- merge(fert, till, by=c("hhid", "season"), all=TRUE)
	inp <- merge(inp, seeder, by=c("hhid", "season"), all=TRUE)
	inp <- merge(inp, pest, by=c("hhid", "season"), all=TRUE)
	inp$first <- TRUE
	d <- merge(d, inp, by=c("hhid", "season", "first"), all.x=TRUE)

	# inputs that are not listed for the first plot were not used
	d$fertilizer_used <- ifelse(d$first, !is.na(d$fertilizer_type), NA)
	d$pesticide_used[d$first & is.na(d$pesticide_used)] <- FALSE
	i <- d$fertilizer_used %in% FALSE
	d$fertilizer_type[i] <- "none"
	d[i, c("N", "P", "K")] <- 0

	# one record for cotton, sugarcane and ginger that were in the field in both seasons
	d$seed_source <- unname(c("local_market"="market", "agro-input_dealer"="agro-dealer", "farm-saved"="own", "cooperatives"="cooperative", "friends-neighbors"="neighbor", "contract_growers"="contract", "Gov_agency"="government", "other"="other")[d$seed_source])
	d$harvest[d$harvest %in% 0] <- NA
	d$crop_price[d$crop_price < 1] <- NA
	d$planting_date[!grepl("[0-9]{4}-[0-9]{2}", d$planting_date)] <- NA
	d$harvest_date[!grepl("[0-9]{4}-[0-9]{2}", d$harvest_date)] <- NA
	d <- d[order(d$hhid, d$field_id, d$season), ]
	long_crops <- c("cotton", "sugarcane", "ginger")
	k <- which(d$season == "kharif" & (d$crop %in% long_crops))
	r <- match(paste(d$hhid[k], d$field_id[k], d$crop[k], "rabi"), paste(d$hhid, d$field_id, d$crop, d$season))
	k <- k[!is.na(r)]
	r <- r[!is.na(r)]
	# the harvest is reported in one season, or in parts in both
	total <- rowSums(cbind(d$harvest[k], d$harvest[r]), na.rm=TRUE)
	total[total == 0] <- NA
	for (v in c("crop_price", "variety", "seed_source", "planting_date", "harvest_date", "harvest_method", "OM_harvest", "manure", "seed", "land_prep_implement", "planting_implement")) {
		d[[v]][k] <- ifelse(is.na(d[[v]][k]), d[[v]][r], d[[v]][k])
	}
	sold <- !is.na(d$harvest[r])
	d$percentage_sold[k][sold] <- d$percentage_sold[r][sold]
	d$harvest[k] <- total
	for (v in c("N", "P", "K", "irrigation_number")) d[[v]][k] <- d[[v]][k] + d[[v]][r]
	for (v in c("OM_used", "fertilizer_used", "pesticide_used", "herbicide_used", "green_manure")) d[[v]][k] <- d[[v]][k] | d[[v]][r]
	d$fertilizer_type[k] <- mapply(\(a, b) {
		x <- setdiff(unlist(strsplit(c(a, b), ";")), c("none", NA))
		if (length(x) == 0) a else paste(sort(unique(x)), collapse=";")
	}, d$fertilizer_type[k], d$fertilizer_type[r])
	d$season[k] <- "kharif;rabi"
	d <- d[-r, ]

	# fallow, and crops without a name
	d <- d[!is.na(d$crop) & d$crop != "none", ]

	d$yield <- d$harvest / d$field_size
	d$percentage_sold[is.na(d$yield)] <- NA
	d$N_fertilizer <- d$N / d$field_size
	d$P_fertilizer <- d$P / d$field_size
	d$K_fertilizer <- d$K / d$field_size
	# unlikely amounts of urea on two small plots of cotton
	d$N_fertilizer[d$N_fertilizer > 600] <- NA
	d$OM_amount <- d$OM_harvest / d$field_size
	d$OM_amount[d$OM_used %in% FALSE] <- 0
	d$seed_rate <- d$seed / d$field_size
	d$seed_rate[d$crop == "sugarcane" | (d$seed_rate > 1000 & d$crop == "wheat")] <- NA
	d$OM_type <- unname(c("Cow dung"="cattle dung", "FYM"="farmyard manure", "Buffalo dung"="animal dung")[d$manure])
	d$OM_type <- ifelse(d$green_manure %in% TRUE, ifelse(is.na(d$OM_type), "green manure", paste0(d$OM_type, ";green manure")), d$OM_type)
	d$OM_type[d$OM_used %in% FALSE] <- "none"
	# the amount of green manure is not included
	d$OM_amount[d$green_manure %in% TRUE] <- NA
	d$irrigation_number[d$irrigation_number > 50] <- NA
	d$irrigation_number[!d$irrigated] <- 0L

	parts <- c("sugarcane"="stems", "cotton"="bolls", "chili pepper"="fruit", "eggplant"="fruit", "cucumber"="fruit", "ginger"="rhizome", "garlic"="bulbs", "groundnut"="pod", "soybean"="seed", "chickpea"="seed", "mustard"="seed", "flax"="seed", "pea"="seed", "grass pea"="seed", "faba bean"="seed")
	d$yield_part <- unname(parts[d$crop])
	d$yield_part[is.na(d$yield_part)] <- "grain"
	d$yield_part[d$group == "Green peas"] <- "pod"
	d$yield_isfresh <- TRUE
	d$currency <- "INR"

	# spelling of the varieties
	v <- gsub(" *- *", "-", trimws(d$variety))
	v[toupper(v) %in% c("NI", "NA", "MUSTARD", "INDIAN PEAS", "GINGER")] <- NA
	v <- gsub("^MUT-", "MTU-", v)
	v <- gsub("^(PB|Pb|PR|DBW|RVG|HD|GW|JS|WH|PBW) ?([0-9])", "\\1-\\2", v)
	v <- gsub("^Pb-", "PB-", v)
	v <- gsub("^PIONEER-", "Pioneer ", v)
	v <- gsub("^sujata", "Sujata", v)
	v <- gsub("^Sujata gold", "Sujata Gold", v)
	v <- gsub("^ARIZE-6444 GOLD", "Arize 6444 Gold", v)
	v <- gsub("^ARIZE-6129 Gold", "Arize 6129 Gold", v)
	d$variety <- gsub("^ARIZE BOLD", "Arize Bold", v)
	d$variety_type <- unname(c("Basmati_Rice"="basmati", "Course_Rice"="coarse")[d$group])

	hh <- data.frame(
		hhid = r2$HH_ID,
		country = "India",
		adm1 = unname(c(MP="Madhya Pradesh", HR="Haryana")[r2$State]),
		adm2 = r2$District,
		adm3 = gsub(" *-", " ", carobiner::fix_name(r2$Block, "title")),
		location = r2$Village,
		latitude = as.numeric(r2$Latitude),
		longitude = as.numeric(r2$Longitude),
		elevation = as.numeric(r2$Altitude),
		geo_uncertainty = as.numeric(r2$Precision),
		sex = tolower(ifelse(r2$HHd_avail_yn == "No", r2$HHd_alt_gen, r2$HHd_gender)),
		age = as.numeric(r2$Age),
		education_years = as.numeric(r2$Education),
		farming_experience = as.numeric(r2$Farm_engage_years),
		hh_size = as.integer(r2$HH_size),
		credit_access = tolower(r2$Acc_agri_credit) == "yes",
		cropland_used = as.numeric(r2$Total_land_cultvtd) * r2$ha_unit,
		interview_date = as.character(as.Date(as.numeric(r2$Interview_date), origin="1899-12-30"))
	)
	hh$elevation[hh$elevation == 0] <- NA
	hh$education_years[hh$education_years > 30] <- NA
	hh$farming_experience[hh$farming_experience > 80] <- NA
	hh$hh_size[hh$hh_size > 50] <- NA

	d <- merge(d, hh, by="hhid", all.x=TRUE)
	d$trial_id <- paste(d$hhid, d$field_id, d$season)
	d$geo_source <- "survey GPS"
	d$geo_from_source <- TRUE
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$survey_year <- 2023L
	d$date <- ifelse(is.na(d$harvest_date), ifelse(d$season == "kharif", "2022", "2023"), d$harvest_date)
	d[, c("first", "group", "harvest", "manure", "green_manure", "OM_harvest", "seed", "N", "P", "K")] <- NULL

	# animals of the household
	animals <- c(
		Buffalo_above_2_yr = "buffalo", Buffalo_below_2_yr = "buffalo",
		Desi_dairy_cattle_above_2_yr = "cattle", Desi_dairy_cattle_below_2_yr = "cattle",
		Exotic_dairy_cattle_over_2_yr = "cattle", Exotic_dairy_cattle_below_2_yr = "cattle",
		Goats_sheeps = "goat;sheep", Chicken_Ducks = "poultry", Pigs = "pig"
	)
	long <- data.frame(
		hhid = r5$HH_ID,
		animal = unname(animals[r5$Livestock_nm]),
		heads = as.numeric(r5$Nr_livestock_owned)
	)
	long <- stats::aggregate(heads ~ hhid + animal, data=long, FUN=sum)
	long <- long[long$heads > 0 & long$hhid %in% d$hhid, ]

	carobiner::write_files(path, meta, d, long=long, issues = issues, notes = notes)
}
