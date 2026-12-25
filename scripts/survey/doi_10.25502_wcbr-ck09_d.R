# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# farm_income_share: share of the household income that comes from farming (class)
# hh_assets: most valuable goods owned by the household
# labour_source: main source of farm labour
# offfarm_worker: does a household member work on land of other people?
# labour_group_member: is a household member part of a labour (work) group?
# land_constrained: is the availability of land a constraint for the household?
# grazing_access: does the household have access to pasture for grazing?
# woodlot_access: does the household have access to a wood lot or forest?
# crop_manager: household member(s) that manage the crop
# residue_use: what the residue (haulms) of the crop is used for

carob_script <- function(path) {

"
N2Africa Baseline Survey 1 - Togo, 2012

N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. This dataset covers the Togo baseline survey conducted in 2012 across action sites in Maritime and Plateaux regions (Kloto/Kuma, Bas-Mono/Afagnan, Vo/Vogan/Koutime).
"

issues <- "
	Legume production (g1_legume_utilisation.csv) is labelled kg but has a median of 6055 per household on fields of about 0.4 ha; the true unit is unknown. No yield is given.
	Some fields are very small (1 to 48 m2, 40 records), including maize, cassava and oil palm; kept as reported.
	Fertilizer amounts are not reported. N, P and K are only known (0) for unfertilized fields.
"

notes <- "
	The GPS coordinates are rounded to 0.1 degree. TGKL146 and TGRM063 have none and got those of their neighbours.
	The district (adm2) of 122 households without action site follows from the farm code (TGKL is Kloto) and the coordinates (Vo).
	percentage_sold and residue_use are given if the household has a single legume crop, because the source has variety names instead of legume species.
	percentage_sold is the amount sold divided by the production, so that it does not depend on the unknown unit.
	The age and education of the household head are only available for 47 households; the source has these for one, mostly other, member.
	crop_rotation is for the household: '_' intercrop, ';' next season, '#' another rotation.
	Livestock numbers are in the long table. Cats, dogs and wild rodents are excluded.
	'toothpick' (chewing stick tree) and cassia are 'unknown' crops.
	NOT PROCESSED
	g1_legume_utilisation.csv: production, consumption and sales amounts (see issues)
	c_labour.csv: names and objectives of the community organisations, and the tasks of hired labour
	d_livestock_ownership.csv: animals cared for but not owned
	g3_nutrition_food_availability.csv: the meaning of the number of months (0 to 7) is not explained
"

	uri <- "doi:10.25502/wcbr-ck09/d"
	group <- "survey"

	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group,
		major = NA, minor = NA,
		data_organization = "IITA",
		publication = NA,
		project = "N2Africa",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_completion = 90,
		carob_LLM = "Claude Opus 5.6",
		carob_contributor = "Mitchelle Njukuya",
		carob_date = "2026-06-26",
		carob_effort = 6,
		design = NA
	)

	f0 <- ff[basename(ff) == "general.csv"]
	f1 <- ff[basename(ff) == "a1_a3_demographic.csv"]
	f2 <- ff[basename(ff) == "a4_demographic.csv"]
	f3 <- ff[basename(ff) == "c_labour.csv"]
	f4 <- ff[basename(ff) == "d_livestock_ownership.csv"]
	f5 <- ff[basename(ff) == "e_land_use.csv"]
	f6 <- ff[basename(ff) == "e3_land_use_rotation.csv"]
	f7 <- ff[basename(ff) == "f_crop_production.csv"]
	f10 <- ff[basename(ff) == "b_income.csv"]
	f11 <- ff[basename(ff) == "e4_e6_land_use.csv"]
	f8 <- ff[basename(ff) == "g1_legume_utilisation.csv"]
	f9 <- ff[basename(ff) == "g2_legume_utilisation.csv"]

	r0 <- read.csv(f0, na.strings = c("", "NA"))
	r1 <- read.csv(f1, na.strings = c("", "NA"))
	r2 <- read.csv(f2, na.strings = c("", "NA"))
	r3 <- read.csv(f3, na.strings = c("", "NA"))
	r4 <- read.csv(f4, na.strings = c("", "NA"))
	r5 <- read.csv(f5, na.strings = c("", "NA"))
	r6 <- read.csv(f6, na.strings = c("", "NA"))
	r7 <- read.csv(f7, na.strings = c("", "NA"))
	r8 <- read.csv(f8, na.strings = c("", "NA"))
	r9 <- read.csv(f9, na.strings = c("", "NA"))
	r10 <- read.csv(f10, na.strings = c("", "NA"))
	r11 <- read.csv(f11, na.strings = c("", "NA"))

	# Shared crop standardization across f_crop_production and e3_land_use_rotation
	standardise_crop <- function(x) {
		x <- trimws(tolower(as.character(x)))
		x[grepl("^maize$|^corn$|^mais$", x)] <- "maize"
		x[grepl("^cassava$|^manioc$", x)] <- "cassava"
		x[grepl("^yam|igname|kratchi|katara|lotossou", x)] <- "yam"
		x[grepl("^cowpea$", x)] <- "cowpea"
		x[grepl("^soybean$|^soya$", x)] <- "soybean"
		x[grepl("^groundnut|^goundnut|^groudnut|^groungnut|^arachide$|^peanut$", x)] <- "groundnut"
		x[grepl("^rice$", x)] <- "rice"
		x[grepl("cajanus|pigeon pea", x)] <- "pigeon pea"
		x[grepl("mucuna", x)] <- "velvet bean"
		x[grepl("^sweet pot|^sweet pat", x)] <- "sweetpotato"
		x[grepl("^taro$|^cocoyam$", x)] <- "taro"
		x[grepl("^plantain", x)] <- "plantain"
		x[grepl("^banana$|^plantian$", x)] <- "banana"
		x[grepl("^tomato$|^tomate$|^tomoto$", x)] <- "tomato"
		x[grepl("^pepper$|^pipper$", x)] <- "chili pepper"
		x[grepl("^eggplant$|^garden eggs?$|^gboma$|^aubergine$|^garding eggs$", x)] <- "eggplant"
		x[grepl("^okra$|^gombo$|^okro$|^occro$", x)] <- "okra"
		x[grepl("^cabbage$", x)] <- "cabbage"
		x[grepl("^lettuce$", x)] <- "lettuce"
		x[grepl("^green bean$", x)] <- "green bean"
		x[grepl("^kidney bean$", x)] <- "common bean"
		x[grepl("^cocoa$", x)] <- "cocoa"
		x[grepl("^coffee$|^cofee$", x)] <- "coffee"
		x[grepl("^palm oil$|^oil palm$", x)] <- "oil palm"
		x[grepl("^rubber$", x)] <- "rubber"
		x[grepl("^sugarcane$|^sugar cane", x)] <- "sugarcane"
		x[grepl("eucalyptus", x)] <- "eucalyptus"
		x[grepl("teck|techtona", x)] <- "teak"
		x[grepl("^orange", x)] <- "orange"
		x[grepl("^avocado$", x)] <- "avocado"
		x[grepl("^sorghum$", x)] <- "sorghum"
		x[x %in% c("pepper and tomato", "tomato and pepper")] <- "tomato;chili pepper"
		x[x == "cocoa and orange"] <- "cocoa;orange"
		x[x %in% c("toothpick", "cassia")] <- "unknown"
		x[x %in% c("", "na", "fallow")] <- NA
		x
	}

	# general.csv: household geography and interview date
	# the first part of the farm code is the region: TGKL is Kloto; TGRM is the Maritime region
	kloto <- grepl("^TGKL", r0$farm_id)
	bas <- grepl("^bas", trimws(tolower(r0$action_site)))
	# the second part of the action site is a town
	town <- tolower(r0$action_site)
	town <- ifelse(grepl("kuma", town), "Kuma", ifelse(grepl("afagnan", town), "Afagnan", ifelse(grepl("vogan", town), "Vogan", ifelse(grepl("koutime", town), "Vokoutime", NA))))
	loc <- carobiner::fix_name(gsub(" ?/ ?", "/", trimws(r0$location)), "title")
	loc <- carobiner::replace_values(loc, c("Vo Koutime", "Kouadoudje", "Hounsroukope", "Afowuime/Akogoe", "Afowuime/Logogba"),
				c("Vokoutime", "Koadoudje", "Houngokope", "Akogoe/Afowuime", "Logogba/Afowuime"), must_have = FALSE)

	d0 <- data.frame(
		hhid = r0$farm_id,
		country = "Togo",
		adm1 = ifelse(kloto, "Plateaux", "Maritime"),
		adm2 = ifelse(kloto, "Kloto", ifelse(bas, "Bas-Mono", "Vo")),
		location = ifelse(is.na(loc), town, loc),
		longitude = r0$homestead_longitude,
		latitude = r0$homestead_latitude,
		elevation = r0$homestead_altitude,
		geo_from_source = !is.na(r0$homestead_latitude),
		# rounded to 0.1 degree
		geo_uncertainty = 8000,
		geo_source = NA_character_,
		survey_year = r0$date_interview_yyyy,
		interview_date = sprintf("%04d-%02d-%02d", r0$date_interview_yyyy, r0$date_interview_mm, r0$date_interview_dd)
	)
	i <- d0$hhid == "TGKL146"
	d0$longitude[i] <- 0.7
	d0$latitude[i] <- 6.9
	i <- d0$hhid == "TGRM063"
	d0$longitude[i] <- 1.5
	d0$latitude[i] <- 6.4
	i <- d0$hhid %in% c("TGKL146", "TGRM063")
	d0$geo_uncertainty[i] <- 15000
	d0$geo_source[i] <- "coordinates of the neighbouring households in this dataset"

	# a1_a3_demographic.csv
	d1 <- data.frame(
		hhid = as.character(r1$farm_id),
		sex = carobiner::replace_values(trimws(tolower(r1$gender_household_head)), c("m", "f"), c("male", "female"), must_have = FALSE),
		hh_size = as.numeric(r1$household_number_of_adults) + as.numeric(r1$household_number_of_children),
		hh_child_18 = as.numeric(r1$household_number_of_children)
	)
	# a household cannot have zero members
	i <- which(d1$hh_size == 0)
	d1$hh_size[i] <- NA
	d1$hh_child_18[i] <- NA

	# a4_demographic.csv (household head)
	hd <- r2[trimws(tolower(r2$relation_to_household_member)) == "household head", ]
	d2 <- data.frame(
		hhid = as.character(hd$farm_id),
		age = as.numeric(hd$age),
		education = trimws(tolower(hd$highest_education_level))
	)
	d2$age[which(d2$age < 12)] <- NA

	# b_income.csv
	assets <- tolower(cbind(trimws(r10$most_expensive_good_hh_1), trimws(r10$most_expensive_good_hh_2)))
	assets[grepl("^moto(r?b|rcy|$)", assets)] <- "motorcycle"
	assets[assets == "motorcar"] <- "car"
	assets[assets %in% c("bike", "biycle")] <- "bicycle"
	assets[assets == "tv"] <- "television"
	assets[assets == "cellular phone"] <- "mobile phone"
	d10 <- data.frame(
		hhid = r10$farm_id,
		hh_income_source = apply(r10[, c("main_source_income_agriculture", "main_source_income_off_farm")], 1, \(x) paste(unique(na.omit(x)), collapse=";")),
		farm_income_share = r10$portion_income_farming_and_off_farming,
		hh_assets = apply(assets, 1, \(x) paste(unique(na.omit(x)), collapse=";"))
	)
	d10$hh_income_source[d10$hh_income_source == ""] <- NA
	d10$hh_assets[d10$hh_assets == ""] <- NA

	# c_labour.csv
	d3 <- data.frame(
		hhid = as.character(r3$farm_id),
		hired_labour = r3$labour_hired == "y",
		labour_source = r3$main_source_labour,
		labour_group_member = r3$member_of_work_groups == "y",
		offfarm_worker = r3$work_on_other_peoples_land == "y",
		cooperative_member = r3$hh_affiliated_to_comm_org == "yes"
	)

	# d_livestock_ownership.csv -> long table (exclude non-livestock pets/rodents)
	d4 <- data.frame(
		hhid = as.character(r4$farm_id),
		animal = trimws(tolower(r4$livestock)),
		heads = as.numeric(r4$number_owned)
	)
	d4$animal <- carobiner::replace_values(
		d4$animal,
		c("goats", "pigs", "ducks", "rabbits", "guinea fowls", "guinea pigs", "oxen"),
		c("goat", "pig", "duck", "rabbit", "guinea fowl", "guinea pig", "cattle"),
		must_have = FALSE
	)
	d4$animal[grepl("^dogs?$|^cats?$|agouti|rat", d4$animal)] <- NA
	dlong <- d4[!is.na(d4$animal) & !is.na(d4$heads), ]
	dlong <- aggregate(heads ~ hhid + animal, data = dlong, FUN = sum)

	# e_land_use.csv
	d5 <- data.frame(
		hhid = as.character(r5$farm_id),
		land_constrained = r5$is_land_availability_constraining == "y",
		years_fallow = as.numeric(r5$how_long_is_land_left_fallow_years)
	)

	# e4_e6_land_use.csv
	d11 <- data.frame(
		hhid = r11$farm_id,
		grazing_access = r11$access_to_pastures_for_grazing == "y",
		woodlot_access = r11$access_to_wood_lots_forest == "y"
	)

	# e3_land_use_rotation.csv: "_" intercrops within season, ";" sequential seasons, "#" rotations
	d6s <- data.frame(
		hhid = as.character(r6$farm_id),
		rotation = trimws(as.character(r6$rotation)),
		season_ord = as.integer(gsub("[^0-9]", "", as.character(r6$season))),
		step = apply(r6[, c("principle_crop", "second_crop", "third_crop")], 1, function(x) {
			v <- unique(na.omit(unlist(strsplit(standardise_crop(x), ";"))))
			v <- v[v != "unknown"]
			if (length(v) == 0) NA_character_ else paste(v, collapse = "_")
		})
	)
	d6s <- d6s[!is.na(d6s$step), ]
	d6s <- d6s[order(d6s$hhid, d6s$rotation, d6s$season_ord), ]
	d6r <- aggregate(step ~ hhid + rotation, data = d6s, FUN = function(x) paste(x, collapse = ";"))
	d6 <- aggregate(step ~ hhid, data = d6r, FUN = function(x) paste(unique(x), collapse = "#"))
	names(d6)[2] <- "crop_rotation"

	# f_crop_production.csv
	om <- tolower(paste(r7$animal_manure_type, r7$other_organic_input_type))
	om <- cbind(
		ifelse(grepl("goat|sheep|pig|oxen", om), "farmyard manure", NA),
		ifelse(grepl("chic?ken|poultry|duck|guin|pigeon", om), "poultry manure", NA),
		ifelse(grepl("crop|harvest|havest", om), "crop residue", NA),
		ifelse(grepl("dom[ae]s|household|waste manager", om), "household waste", NA),
		ifelse(grepl("fertilizing plant", om), "green manure", NA)
	)
	om <- apply(om, 1, \(x) paste(na.omit(x), collapse=";"))
	om_used <- (r7$animal_manure_applied == "y") | (r7$other_organic_input == "y")
	om[om == ""] <- ifelse(om_used[om == ""], "unknown", "none")

	fert <- tolower(r7$mineral_fert_type)
	ft <- ifelse(grepl("npk", fert) & grepl("urea", fert), "NPK;urea", ifelse(grepl("npk", fert), "NPK", ifelse(grepl("urea", fert), "urea", "unknown")))
	fert_used <- r7$mineral_fert_applied == "y"
	ft[is.na(fert_used)] <- NA
	ft[!fert_used] <- "none"
	# amounts are not reported; they are only known if there was no fertilizer
	no_fert <- ifelse(fert_used, NA, 0)

	d7 <- data.frame(
		hhid = as.character(r7$farm_id),
		crop = standardise_crop(r7$crop),
		variety = trimws(as.character(r7$variety)),
		field_size = as.numeric(r7$area_ha),
		OM_used = om_used,
		OM_type = om,
		fertilizer_used = fert_used,
		fertilizer_type = ft,
		fertilizer_amount = no_fert,
		N_fertilizer = no_fert,
		P_fertilizer = no_fert,
		K_fertilizer = no_fert,
		crop_manager = tolower(r7$who_manages_crop)
	)
	d7$field_size[!is.na(d7$field_size) & d7$field_size <= 0] <- NA
	d7 <- d7[!is.na(d7$crop), ]

	# g1_legume_utilisation.csv: join only if a household has a single legume species in d7.
	# The amounts are not in kg as labelled (e.g. 15000 for a field of 0.25 ha); only use the share that was sold
	legumes <- c("cowpea", "soybean", "groundnut", "green bean", "common bean", "pigeon pea", "velvet bean")
	hh_leg <- unique(d7[d7$crop %in% legumes, c("hhid", "crop")])
	single_leg <- hh_leg[!duplicated(hh_leg$hhid) & !duplicated(hh_leg$hhid, fromLast = TRUE), ]
	d8 <- data.frame(
		hhid = as.character(r8$farm_id),
		prod_kg = as.numeric(r8$total_prod_most_recent_season_kg),
		sold_kg = as.numeric(r8$amount_used_for_sale)
	)
	d8 <- aggregate(cbind(prod_kg, sold_kg) ~ hhid, data = d8, FUN = function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE), na.action = stats::na.pass)
	d8$percentage_sold <- 100 * d8$sold_kg / d8$prod_kg
	d8$percentage_sold[which(d8$prod_kg == 0 | d8$percentage_sold > 100)] <- NA
	d8 <- merge(d8, single_leg, by = "hhid")[, c("hhid", "crop", "percentage_sold")]

	# g2_legume_utilisation.csv
	p <- trimws(tolower(as.character(r9$haulms_usage)))
	p[grepl("incorporated", p)] <- "incorporated"
	p[grepl("^burnt$|^burned|burned in field|cutting.*burn|burn.*cutting", p)] <- "burned"
	p[grepl("composted", p)] <- "incorporated as compost"
	p[grepl("feed for own livestock", p)] <- "fed to livestock"
	p[grepl("left in the field", p)] <- "left on field"
	p[grepl("give away|gift|donation", p)] <- "given away"
	p[grepl("firewood|cutting|wood heater|slip|soup", p)] <- "removed (other use)"
	d9 <- data.frame(
		hhid = as.character(r9$farm_id),
		residue_use = p
	)
	d9 <- aggregate(residue_use ~ hhid, data = d9, FUN = \(x) paste(unique(x), collapse = ";"))
	d9 <- merge(d9, single_leg, by = "hhid")

	# Merge the crop, legume, and household tables (keep all households, also those without crops)
	d <- merge(d7, d8, by = c("hhid", "crop"), all.x = TRUE)
	d <- merge(d, d9, by = c("hhid", "crop"), all.x = TRUE)

	d <- merge(d0, d, by = "hhid", all = TRUE)
	d <- merge(d, d1, by = "hhid", all.x = TRUE)
	d <- merge(d, d2, by = "hhid", all.x = TRUE)
	d <- merge(d, d3, by = "hhid", all.x = TRUE)
	d <- merge(d, d5, by = "hhid", all.x = TRUE)
	d <- merge(d, d6, by = "hhid", all.x = TRUE)
	d <- merge(d, d10, by = "hhid", all.x = TRUE)
	d <- merge(d, d11, by = "hhid", all.x = TRUE)

	d$on_farm <- TRUE
	d$is_survey <- TRUE
	# the household is the unit of the survey
	d$trial_id <- d$hhid

	dlong <- dlong[dlong$hhid %in% d$hhid, ]

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}
