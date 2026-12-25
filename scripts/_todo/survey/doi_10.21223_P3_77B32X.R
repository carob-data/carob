# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# survey_group: "participant" (project), "non-participant" (in a project village) or "counterfactual" (other village)
# variety_preferred: sweetpotato variety that the household prefers
# crop_sold: was (part of) the crop sold?

carob_script <- function(path) {

"
Dataset for: Endline Survey: Jumpstarting Orange-fleshed Sweetpotato in West Africa through Diversified Markets
"

issues <- "
	The number of harvests was asked per day, week or month; the period is ignored, else sales are far below harvests.
	Yields are farmer estimates that decline strongly with plot size; those of the small plots in Ghana are not reliable.
	Harvests recorded in tons (51 plots in Ghana, 7 in Nigeria) give impossible yields and are not used.
	Harvests in basins in Nigeria are not converted, as there is no weight for these.
	The metadata name Burkina Faso, but there are no files for that country.
	Plot areas differ between files (0 became 0.0625 to 0.25 acre); the unedited areas of Part 4.4.3 are used.
"

notes <- "
	One record per household and crop, and for sweetpotato one per plot (sweetpotato of 2016, other crops of 2015/16).
	Only sweetpotato has areas and harvests; for the other crops it is only known that these were grown or sold.
	Production is number of harvests x quantity per harvest, for major plus minor harvests.
	Maize bags and basins filled with sweetpotato roots are converted with the weights in doi:10.21223/P3/P9TJCO.
	Values per ha are NA for plots below 0.02 ha. Yields above 60 or below 0.1 t/ha are NA.
	crop_price is NA if more was sold than harvested, as the unit is then wrong.
	Costs are for the plot, divided by the area. The fertilizer type was not asked.
	harvest_date is the first month with a major harvest, else with a minor harvest.
	'Beans', 'millet' and 'cocoyam' are taken to be cowpea, pearl millet and taro. 'Bananas/Plantain' is banana.
	seed_source has up to three sources of vines.
	age, sex and education are of the household head.
	cropland_used is land cultivated in the last season; land ownership data are inconsistent.
	Coordinates are of the main town of the district or local government area.
	Livestock numbers are converted to TLU (cattle 0.7, donkeys 0.5, pigs 0.2, sheep and goats 0.1, rabbits 0.02, poultry 0.01).
	The households cannot be linked to the baseline (doi:10.21223/HISNEE), which has other communities.
	NOT PROCESSED
	Varieties by plot are not in the data; only the flesh colors and the preferred variety are.
	Amounts of vines, fertilizer, manure and pesticide: the unit labels are wrong (all are vine units).
	Washing, bagging and manure application costs, spacing, land tenure, training, attitudes and knowledge.
	Diet, food security, marketing, financial assets and constraints.
"

	uri <- "doi:10.21223/P3/77B32X"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		data_organization = "CIP",
		publication = NA,
		project = "Jumpstarting OFSP in West Africa",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 75
	)

	# read the files for Ghana and Nigeria, with labels as text; num_iid is unique by country
	rd <- function(part) {
		r <- lapply(c("Ghana", "Nigeria"), function(country) {
			f <- ff[basename(ff) == paste0(part, " (", country, ").sav")]
			x <- as.data.frame(haven::zap_formats(haven::as_factor(haven::read_sav(f, encoding = "latin1"))))
			i <- sapply(x, is.factor)
			x[i] <- lapply(x[i], as.character)
			x$hhid <- paste(country, x$num_iid, sep = "_")
			x$country <- country
			x
		})
		v <- intersect(names(r[[1]]), names(r[[2]]))
		rbind(r[[1]][v], r[[2]][v])
	}
	# household
	r1 <- rd("Part 1 - Household Identication")
	r2 <- rd("Part 2.1 - Household Demographics")
	r3 <- rd("Part 3 - Farmer's membership to Farmers Associations")
	# varieties and season
	r4a <- rd("Part 4.1A - Trends in Using SP")
	# crops
	r42 <- rd("Part 4.2 - Crops Produced")
	r426 <- rd("Part 4.2.6 - Other Crops Produced")
	# sweetpotato plots: vines, inputs, labour, production
	r443 <- rd("Part 4.4.3  Sources , Access to, and Quality of SP Vines")
	r4441 <- rd("Part 4.4.4.1 Non-Labour Input use in SP")
	r4442 <- rd("Part 4.4.4.2 Labour Input use in SP")
	r445 <- rd("Part 4.4.5B - SP Production and Sales (Roster)")
	# livestock
	r7 <- rd("Part 7.1 - Livestock Assets")

	acre <- 0.4046863

### household
	loc <- trimws(sub("^[0-9]+ *-", "", r1$admin3cd))
	i <- loc == "Other"
	loc[i] <- r1$admin3cd_other[i]
	loc[loc %in% c("1", "None", "")] <- NA
	adm2 <- trimws(sub("^[0-9]+ *-", "", r1$admin2cd))
	adm2 <- carobiner::replace_values(adm2, c("Ifedlodun", "Other"), c("Ifelodun", "Osogbo"))
	adm2[grepl("West", r1$admin2cd_other)] <- "Bawku West"
	# km, miles or meters
	km <- c("1-KM" = 1, "2-MILES" = 1.609344, "3-METRES" = 0.001)
	transport <- c("1-On foot" = "foot", "2-Bicycle" = "bicycle", "3-Motorbike" = "motorcycle", "4-Bus/small Van" = "bus", "5-Car/Truck" = "car", "6-Ox/Donkey carts" = "animal cart")

	d1 <- data.frame(
		hhid = r1$hhid,
		country = r1$country,
		adm1 = trimws(sub("^[0-9]+ *-", "", r1$admin1cd)),
		adm2 = adm2,
		location = carobiner::fix_name(loc, "title"),
		survey_group = c("0" = "non-participant", "1" = "participant", "2" = "counterfactual")[substr(r1$m02_10, 1, 1)],
		interview_date = sprintf("%d-%02d-%02d", as.integer(r1$m02_08c), as.integer(r1$m02_08b), as.integer(r1$m02_08a)),
		market_distance = r1$near_mkt_centre_dist * km[r1$near_mkt_centre_dist_unit],
		market_timeto = as.numeric(r1$near_mkt_walking_min),
		market_transport = transport[r1$main_trasnsport_mode],
		extension_visits = as.integer(r1$no_times_interact_aea)
	)

	geo <- data.frame(
		country = c(rep("Ghana", 8), rep("Nigeria", 20)),
		adm2 = c("Tolon", "Kumbungu", "Bolgatanga Municipal", "Bawku", "Bawku West", "Binduri", "Pusiga", "Garu-Tempane",
			"Atakumosa East", "Atakumosa West", "Boluwaduro", "Boripe", "Ede North", "Ede South", "Egbedore", "Ejigbo", "Ife North", "Ifelodun",
			"Ila", "Irepodun", "Iwo", "Obokun", "Odo Otin", "Olaoluwa", "Oriade", "Orolu", "Osogbo", "Ilesa East"),
		longitude = c(-1.0667, -0.95, -0.8514, -0.2417, -0.5167, -0.3083, -0.15, -0.1806,
			4.8248, 4.6226, 4.7884, 4.6871, 4.4354, 4.4354, 4.3952, 4.3142, 4.4448, 4.6674,
			4.9042, 4.4856, 4.1816, 4.7265, 4.6725, 4.2298, 4.8144, 4.4762, 4.557, 4.7416),
		latitude = c(9.4333, 9.5667, 10.7856, 11.0616, 10.9167, 10.9717, 11.0833, 10.8542,
			7.5012, 7.5859, 7.9478, 7.904, 7.7364, 7.7364, 7.7676, 7.9029, 7.5215, 7.9128,
			8.0171, 7.8404, 7.6353, 7.7849, 8.0181, 7.751, 7.6827, 7.8599, 7.771, 7.6279),
		# Nigeria: main town of the local government area
		geo_source = c(rep(NA, 8), rep("GeoNames", 20)),
		geo_uncertainty = c(rep(20000, 8), rep(15000, 20)),
		geo_from_source = FALSE
	)
	d1 <- merge(d1, geo, by = c("country", "adm2"))

	edu <- r2$m02_14c
	level <- c("0 - None" = "none", "Primary" = "primary", "Secondary" = "secondary", "Technical" = "technical", "University" = "university", "Post-Graduate" = "university")
	year <- as.numeric(gsub("[^0-9]", "", edu))
	d2 <- data.frame(
		hhid = r2$hhid,
		is_head = TRUE,
		age = as.numeric(r2$m02_14a),
		sex = ifelse(r2$m02_15 == "1- MAN", "male", "female"),
		education = level[sub(" [0-9]$", "", edu)],
		# secondary school starts after six years
		education_years = ifelse(grepl("^Secondary", edu), 6 + year, year),
		hh_size = as.integer(r2$m02_25),
		hh_child_5 = as.integer(r2$m02_21),
		hh_elders = as.integer(r2$m02_24),
		cropland_used = as.numeric(r2$m02_30a) * c("2-acre" = acre, "3-hectare" = 1)[r2$m02_30b]
	)

	pref <- trimws(sub("^[0-9]+ -", "", r4a$m03_08b))
	pref[pref %in% c("MISSING", "OTHER")] <- NA
	d3 <- merge(
		data.frame(hhid = r3$hhid, cooperative_member = r3$are_farmer_asso_member == "YES"),
		data.frame(hhid = r4a$hhid, variety_preferred = carobiner::fix_name(pref, "title"))
	)

	# not included: doves, bees and fish
	tlu <- c("Bulls" = 0.7, "Calves" = 0.7, "Cows" = 0.7, "Heifers" = 0.7, "Donkeys" = 0.5, "Pigs" = 0.2, "Goats" = 0.1, "Sheep" = 0.1, "Rabbit" = 0.02, "Chicken" = 0.01, "Ducks" = 0.01, "Turkey" = 0.01, "Other" = 0)
	r7$TLU <- as.numeric(r7$livestock_current_stock) * tlu[r7$livestock_type]
	i <- grepl("guinea", tolower(r7$other_livestock))
	r7$TLU[i] <- as.numeric(r7$livestock_current_stock[i]) * 0.01
	d4 <- aggregate(TLU ~ hhid, r7, sum)

	d1 <- merge(d1, d2, by = "hhid")
	d1 <- merge(d1, d3, by = "hhid")
	d1 <- merge(d1, d4, by = "hhid", all.x = TRUE)
	# no livestock was listed
	d1$TLU[is.na(d1$TLU)] <- 0

### crops grown
	crops <- c("Beans" = "cowpea", "Cassave" = "cassava", "Eggplant" = "eggplant", "Maize" = "maize", "Millet" = "pearl millet", "Pigeoon Peas" = "pigeon pea", "Rice" = "rice", "Sorghum" = "sorghum",
		"Sweetpotato" = "sweetpotato", "Yam" = "yam", "Bananas/Plantain" = "banana", "Cocoyam" = "taro", "Cashew nut" = "cashew", "Chillies or pepper" = "chili pepper", "Cotton" = "cotton",
		"Mango" = "mango", "Palm Oil" = "oil palm", "Peanut/groundnut" = "groundnut", "Pineapple" = "pineapple", "Tobacco" = "tobacco")
	# esuru is a yam; "pear" is avocado in Nigeria; awusa, bee keeping and "missing" are not included
	other <- c("tomatoes" = "tomato", "tomato" = "tomato", "onions" = "onion", "onion" = "onion", "soya beans" = "soybean", "soybeans" = "soybean", "soy bean" = "soybean", "okra" = "okra", "okro" = "okra",
		"pepper" = "chili pepper", "peppers" = "chili pepper", "green pepper" = "bell pepper", "bambara beans" = "bambara groundnut", "barbara bean" = "bambara groundnut", "barbara beans" = "bambara groundnut",
		"cabbage" = "cabbage", "beans" = "cowpea", "rice" = "rice", "watermelon" = "watermelon", "water melon" = "watermelon", "cocoa" = "cocoa", "coaco" = "cocoa", "coco" = "cocoa",
		"kolanut" = "kola nut", "kola nut" = "kola nut", "colanut" = "kola nut", "vegetables" = "vegetable", "vegetable" = "vegetable", "okra and vegetables" = "vegetable", "banana" = "banana",
		"cucumber" = "cucumber", "melon" = "melon", "orange" = "orange", "lime oranges" = "orange", "cashew" = "cashew", "cocoyam" = "taro", "ewedu" = "jute mallow", "palm tree" = "oil palm",
		"pawpaw" = "papaya", "pear" = "avocado", "pineapple" = "pineapple", "tangelo" = "tangelo", "amaranth vegetable" = "amaranth", "esuru" = "yam", "garden egg" = "eggplant", "groundnut" = "groundnut",
		"sorghum" = "sorghum", "sweet potato" = "sweetpotato", "tangerine" = "tangerine")
	d5 <- data.frame(hhid = r42$hhid, crop = crops[r42$food_crop], crop_sold = r42$hh_sell_crop == "Yes")
	d6 <- data.frame(
		hhid = r426$hhid,
		crop = ifelse(r426$other_crop == "Other Crop", other[tolower(trimws(r426$specify_other_crop))], crops[r426$other_crop]),
		crop_sold = r426$other_sell_crop == "Yes"
	)
	d5 <- rbind(d5, d6[!is.na(d6$crop), ])
	# some crops are listed twice
	d5 <- aggregate(crop_sold ~ hhid + crop, d5, any)

### sweetpotato plots
	# the plots have no number; the four files have the plots in the same order
	r443$plot <- ave(seq_along(r443$hhid), r443$hhid, FUN = seq_along)
	r4441$plot <- ave(seq_along(r4441$hhid), r4441$hhid, FUN = seq_along)
	r4442$plot <- ave(seq_along(r4442$hhid), r4442$hhid, FUN = seq_along)
	r445$plot <- ave(seq_along(r445$hhid), r445$hhid, FUN = seq_along)

	# harvests in tons are left out: these give a median of 43 t/ha, with many above 100 t/ha
	# production in kg. Bags and basins filled with sweetpotato roots (GROWING survey, CIP)
	kg <- c("Kg" = 1, "Numbers" = 0.174, "10 Kg Maize Equiv.Bag" = 7.2, "25 Kg Maize Equiv.Bag" = 18.113, "50 Kg Maize Equiv.Bag" = 36.225, "60 Kg Maize Equiv.Bag" = 43.575,
		"70 Kg Maize Equiv.Bag" = 50.92, "90 Kg Maize Equiv.Bag" = 65.1, "100 Kg Maize Equiv.Bag" = 72.45, "5 Ltr Can" = 3.045, "Small basin" = 6, "Big basin" = 15)
	# the basins are those of northern Ghana
	nobasin <- !(r445$country == "Nigeria" & r445$m04_16a %in% c("Small basin", "Big basin"))
	major <- as.numeric(r445$m04_15) * as.numeric(r445$m04_16) * ifelse(nobasin, kg[r445$m04_16a], NA)
	minor <- as.numeric(r445$m04_17) * as.numeric(r445$m04_18)
	nobasin <- !(r445$country == "Nigeria" & r445$m04_18a %in% c("Small basin", "Big basin"))
	minor <- ifelse(minor %in% c(0, NA), 0, minor * ifelse(nobasin, kg[r445$m04_18a], NA))
	nobasin <- !(r445$country == "Nigeria" & r445$m04_19b %in% c("Small basin", "Big basin"))
	sold <- as.numeric(r445$m04_19a) * ifelse(nobasin, kg[r445$m04_19b], NA)

	# flesh colors on the plot
	color <- c(m04_08 = "white", m04_09 = "yellow", m04_10 = "orange", m04_11 = "pink")
	flesh <- apply(r445[, names(color)] == "Yes", 1, function(i) paste(color[which(i)], collapse = ";"))
	# April 2016 to March 2017
	hmonths <- c(paste0("2016-", c("04", "05", "06", "07", "08", "09", "10", "11", "12")), "2017-01", "2017-02", "2017-03")
	h <- as.matrix(r445[, paste0("m04_14", letters[1:12])])
	first <- apply(h, 1, function(i) c(which(i == "Major Harvest"), which(i == "Minor Harvest"), NA)[1])
	yesno <- c("Yes" = TRUE, "No" = FALSE)

	d7 <- data.frame(
		hhid = r445$hhid,
		plot = r445$plot,
		crop = "sweetpotato",
		field_id = paste(r445$hhid, r445$plot, sep = "-"),
		landscape_position = c("Upland" = "upland", "Lowland" = "lowland", "Near House" = "near house")[r445$m04_05],
		flesh_color = ifelse(flesh == "", NA, flesh),
		intercropped = yesno[r445$m04_13],
		harvest_date = hmonths[first],
		harvest = major + minor,
		sold = sold,
		value = as.numeric(r445$m04_19c)
	)
	d7$harvest[d7$harvest == 0] <- NA

	ha <- c("acre" = acre, "Meters squared" = 0.0001, "Ha" = 1)
	src <- c("From own saved vines (Last year's production" = "own farm", "Farmer or Relative from the village" = "neighbor or relative", "Farmer from another village" = "farmer from another village",
		"DVM (Seed Multiplier" = "vine multiplier", "CIP/Jumpstarting" = "CIP", "Local market" = "market", "Other market" = "market", "ACDEP" = "NGO", "ADP" = "extension service", "Extension services" = "extension service",
		"iDE - Ghana" = "NGO", "iDE - Burkina" = "NGO", "NGO / Projects" = "NGO", "INERA" = "research institution", "Farmers' Organisations" = "farmer group", "Lake shore / Valley with water" = "lake shore or valley", "Other" = "other")
	s <- cbind(src[r443$vine_source1], src[r443$vine_source2], src[r443$vine_source3])
	s <- apply(s, 1, function(i) paste(unique(na.omit(i)), collapse = ";"))
	d8 <- data.frame(
		hhid = r443$hhid,
		plot = r443$plot,
		field_size = r443$m04_06 * ha[r443$m04_07a],
		seed_source = ifelse(s == "", NA, s)
	)
	d8$field_size[d8$field_size == 0] <- NA

	d9 <- data.frame(
		hhid = r4441$hhid,
		plot = r4441$plot,
		seed_cost = r4441$purchased_vines_value,
		fertilizer_used = r4441$fertilizer_qty > 0 | r4441$fertilizer_value > 0,
		fertilizer_cost = r4441$fertilizer_value,
		OM_used = r4441$farmer_manure_qty > 0 | r4441$farmer_manure_value > 0,
		OM_cost = r4441$farmer_manure_value,
		pesticide_used = r4441$pesticide_qty > 0 | r4441$pesticide_value > 0,
		pesticide_cost = r4441$pesticide_value,
		irrigated = yesno[r4441$did_u_irrigate],
		traction = r4441$oxen_tractor_hire
	)
	d9$OM_type <- ifelse(d9$OM_used, "farmyard manure", "none")
	# N, P and K are not known if fertilizer was used
	d9$N_fertilizer <- d9$P_fertilizer <- d9$K_fertilizer <- ifelse(d9$fertilizer_used, NA, 0)

	d10 <- data.frame(
		hhid = r4442$hhid,
		plot = r4442$plot,
		land_prep_cost = r4442$cost_land_clearing_ploughing + r4442$cost_mounding_ridging,
		planting_cost = r4442$cost_planting,
		weeding_cost = r4442$cost_weeding,
		fertilizer_app_cost = r4442$cost_fertilizer,
		harvest_cost = r4442$cost_harvesting
	)

	p <- merge(d7, d8, by = c("hhid", "plot"))
	p <- merge(p, d9, by = c("hhid", "plot"))
	p <- merge(p, d10, by = c("hhid", "plot"))
	p$land_prep_cost <- p$land_prep_cost + p$traction

	# very small plots have no reliable values per ha
	area <- ifelse(p$field_size < 0.02, NA, p$field_size)
	costs <- grep("_cost$", names(p), value = TRUE)
	p[costs] <- p[costs] / area
	p$yield <- p$harvest / area
	p$yield[p$yield > 60000 | p$yield < 100] <- NA

	# selling more than the harvest points to a wrong unit
	i <- which(p$sold > 0 & p$value > 0 & p$sold <= p$harvest)
	p$crop_amount_sold <- p$crop_price <- NA
	p$crop_amount_sold[i] <- p$sold[i]
	p$crop_price[i] <- p$value[i] / p$sold[i]
	# errors, e.g. 164 GHS or 3440 NGN per kg. The median is about 1 GHS and 97 NGN
	i <- grepl("^Ghana", p$hhid)
	p$crop_price[p$crop_price > ifelse(i, 10, 1000) | p$crop_price < ifelse(i, 0.1, 10)] <- NA
	p$plot <- p$traction <- p$harvest <- p$sold <- p$value <- NULL

### combine
	d <- merge(d5, p, by = c("hhid", "crop"), all = TRUE)
	d <- merge(d1, d, by = "hhid")
	d$variety_preferred[d$crop != "sweetpotato"] <- NA
	i <- !is.na(d$yield)
	d$yield_part <- ifelse(i, "roots", NA)
	d$yield_isfresh <- ifelse(i, TRUE, NA)
	# currency of the prices and costs
	d$currency <- c("Ghana" = "GHS", "Nigeria" = "NGN")[d$country]
	d$currency[d$crop != "sweetpotato"] <- NA

	d$planting_date <- "2016"
	d$survey_year <- 2017L
	d$trial_id <- "endline_2017"
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
