# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
N2Africa Baseline Survey 1 - Togo, 2012

N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. This dataset covers the Togo baseline survey conducted in 2012 across action sites in Maritime and Plateaux regions (Kloto/Kuma, Bas-Mono/Afagnan, Vo/Vogan/Koutime).
"

issues <- "
	g1_legume_utilisation.csv lists legume_type as 'LOCAL VARIETY' rather than species name; production is joined only when a household grows a single legume crop in f_crop_production.csv, yielding extreme values on some rows where g1 totals may be in different units.
	Fertilizer amounts are not reported in f_crop_production.csv, so elemental NPK rates cannot be computed.
"

notes <- "
	Household GPS coordinates, elevation, action_site (adm2), location, and interview_date are read from general.csv (geo_from_source = TRUE where GPS present).
	Livestock counts from d_livestock_ownership.csv (excluding dogs, cats, and wild rodents) are stored in the long table (hhid, animal, heads).
	'teck' / 'techtona grandis' is mapped to teak; 'pepper and tomato' to 'tomato;pepper'; 'toothpick' (local chewing stick tree) to 'unknown'.
	NOT PROCESSED: b_income.csv, e4_e6_land_use.csv, g3_nutrition_*.csv.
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
		response_vars = "yield",
		carob_completion = 80,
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
	f8 <- ff[basename(ff) == "g1_legume_utilisation.csv"]
	f9 <- ff[basename(ff) == "g2_legume_utilisation.csv"]

	r0 <- read.csv(f0, na = "")
	r1 <- read.csv(f1, na = "")
	r2 <- read.csv(f2, na = "")
	r3 <- read.csv(f3, na = "")
	r4 <- read.csv(f4, na = "")
	r5 <- read.csv(f5, na = "")
	r6 <- read.csv(f6, na = "")
	r7 <- read.csv(f7, na = "")
	r8 <- read.csv(f8, na = "")
	r9 <- read.csv(f9, na = "")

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
		x[grepl("^pepper$|^pipper$", x)] <- "pepper"
		x[grepl("^eggplant$|^garden eggs?$|^gboma$|^aubergine$|^garding eggs$", x)] <- "eggplant"
		x[grepl("^okra$|^gombo$|^okro$|^occro$", x)] <- "okra"
		x[grepl("^cabbage$", x)] <- "cabbage"
		x[grepl("^lettuce$", x)] <- "lettuce"
		x[grepl("^green bean$", x)] <- "green bean"
		x[grepl("^kidney bean$", x)] <- "kidney bean"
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
		x[x %in% c("pepper and tomato", "tomato and pepper")] <- "tomato;pepper"
		x[x == "cocoa and orange"] <- "cocoa;orange"
		x[x %in% c("toothpick", "cassia")] <- "unknown"
		x[x %in% c("", "na", "fallow")] <- NA
		x
	}

	# general.csv: household geography and interview date
	d0 <- data.frame(
		hhid = as.character(r0$farm_id),
		country = "Togo",
		adm2 = carobiner::fix_name(trimws(as.character(r0$action_site)), "title"),
		location = carobiner::fix_name(trimws(as.character(r0$location)), "title"),
		latitude = as.numeric(r0$homestead_latitude),
		longitude = as.numeric(r0$homestead_longitude),
		elevation = as.numeric(r0$homestead_altitude),
		survey_year = ifelse(is.na(r0$date_interview_yyyy), 2012L, as.integer(r0$date_interview_yyyy)),
		interview_date = ifelse(
			!is.na(r0$date_interview_yyyy) & !is.na(r0$date_interview_mm) & !is.na(r0$date_interview_dd),
			sprintf("%04d-%02d-%02d", as.integer(r0$date_interview_yyyy), as.integer(r0$date_interview_mm), as.integer(r0$date_interview_dd)),
			"2012"
		)
	)
	d0$geo_from_source <- !is.na(d0$latitude) & !is.na(d0$longitude)

	# a1_a3_demographic.csv
	d1 <- data.frame(
		hhid = as.character(r1$farm_id),
		sex = carobiner::replace_values(trimws(tolower(r1$gender_household_head)), c("m", "f"), c("male", "female"), must_have = FALSE),
		hh_size = as.numeric(r1$household_number_of_adults) + as.numeric(r1$household_number_of_children),
		hh_child_18 = as.numeric(r1$household_number_of_children)
	)
	d1$hh_size[!is.na(d1$hh_size) & (d1$hh_size < 0 | d1$hh_size > 50)] <- NA

	# a4_demographic.csv (household head)
	hd <- r2[trimws(tolower(r2$relation_to_household_member)) == "household head", ]
	hd <- hd[!duplicated(hd$farm_id), ]
	d2 <- data.frame(
		hhid = as.character(hd$farm_id),
		age = as.numeric(hd$age),
		education = trimws(tolower(hd$highest_education_level))
	)
	d2$age[!is.na(d2$age) & (d2$age < 12 | d2$age > 100)] <- NA

	# c_labour.csv
	d3 <- data.frame(
		hhid = as.character(r3$farm_id),
		hired_labour = trimws(tolower(r3$labour_hired)) == "y"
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
		years_fallow = as.numeric(r5$how_long_is_land_left_fallow_years)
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
	om_a <- trimws(tolower(as.character(r7$other_organic_input_type)))
	om_b <- trimws(tolower(as.character(r7$animal_manure_type)))
	om_raw <- ifelse(!is.na(om_a) & om_a != "" & !is.na(om_b) & om_b != "", paste(om_a, om_b, sep = ";"),
	          ifelse(!is.na(om_a) & om_a != "", om_a, om_b))
	om_clean <- rep(NA_character_, length(om_raw))
	om_clean[grepl("crop residue|harvest residue|crops residues", om_raw)] <- "crop residue"
	om_clean[grepl("cajanus|fertilizing plant", om_raw)] <- "green manure"
	om_clean[grepl("goa|sheep|pig|oxen", om_raw)] <- "farmyard manure"
	om_clean[grepl("chicken|poultry|duck|guinea", om_raw)] <- "poultry manure"
	om_clean[is.na(om_clean) & !is.na(om_raw) & om_raw != ""] <- "unknown"

	ft <- trimws(tolower(as.character(r7$mineral_fert_type)))
	ft[ft %in% c("", "n", "s")] <- NA
	ft[grepl("npk.*urea|urea.*npk", ft)] <- "NPK;urea"
	ft[grepl("^npk", ft) & !grepl("urea", ft)] <- "NPK"
	ft[grepl("^urea$", ft)] <- "urea"

	d7 <- data.frame(
		hhid = as.character(r7$farm_id),
		crop = standardise_crop(r7$crop),
		variety = trimws(as.character(r7$variety)),
		field_size = as.numeric(r7$area_ha),
		OM_used = trimws(tolower(r7$animal_manure_applied)) == "y" | trimws(tolower(r7$other_organic_input)) == "y",
		OM_type = om_clean,
		fertilizer_used = trimws(tolower(r7$mineral_fert_applied)) == "y",
		fertilizer_type = ft
	)
	d7$field_size[!is.na(d7$field_size) & d7$field_size <= 0] <- NA
	d7 <- d7[!is.na(d7$crop), ]

	# g1_legume_utilisation.csv: join only where a household has a single legume species in d7
	legumes <- c("cowpea", "soybean", "groundnut", "green bean", "kidney bean", "pigeon pea", "velvet bean")
	hh_leg <- unique(d7[d7$crop %in% legumes, c("hhid", "crop")])
	single_leg <- hh_leg[!duplicated(hh_leg$hhid) & !duplicated(hh_leg$hhid, fromLast = TRUE), ]
	d8 <- data.frame(
		hhid = as.character(r8$farm_id),
		prod_kg = as.numeric(r8$total_prod_most_recent_season_kg),
		sold_kg = as.numeric(r8$amount_used_for_sale)
	)
	d8 <- aggregate(cbind(prod_kg, sold_kg) ~ hhid, data = d8, FUN = function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE), na.action = stats::na.pass)
	d8 <- merge(d8, single_leg, by = "hhid")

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
		previous_crop_residue_management = p
	)
	d9 <- d9[!is.na(d9$previous_crop_residue_management) & d9$previous_crop_residue_management != "", ]
	d9 <- aggregate(previous_crop_residue_management ~ hhid, data = d9, FUN = function(x) paste(unique(x), collapse = "; "))

	# Merge crop table, legume yields, and household tables (keep all surveyed hhids for long match)
	d <- merge(d7, d8, by = c("hhid", "crop"), all.x = TRUE)
	d$yield <- ifelse(!is.na(d$prod_kg) & !is.na(d$field_size) & d$field_size > 0, d$prod_kg / d$field_size, NA_real_)
	d$yield_marketable <- ifelse(!is.na(d$sold_kg) & !is.na(d$field_size) & d$field_size > 0, d$sold_kg / d$field_size, NA_real_)
	d$prod_kg <- d$sold_kg <- NULL

	d <- merge(d0, d, by = "hhid", all = TRUE)
	d <- merge(d, d1, by = "hhid", all.x = TRUE)
	d <- merge(d, d2, by = "hhid", all.x = TRUE)
	d <- merge(d, d3, by = "hhid", all.x = TRUE)
	d <- merge(d, d5, by = "hhid", all.x = TRUE)
	d <- merge(d, d6, by = "hhid", all.x = TRUE)
	d <- merge(d, d9, by = "hhid", all.x = TRUE)

	d$yield_part <- NA_character_
	d$yield_part[d$crop %in% c("maize", "rice", "sorghum")] <- "grain"
	d$yield_part[d$crop %in% c("cowpea", "soybean", "groundnut", "green bean", "kidney bean", "pigeon pea", "velvet bean", "cocoa", "coffee")] <- "seed"
	d$yield_part[d$crop %in% c("cassava", "sweetpotato", "taro")] <- "roots"
	d$yield_part[d$crop == "yam"] <- "tubers"
	d$yield_part[d$crop %in% c("tomato", "pepper", "eggplant", "okra", "banana", "plantain", "avocado", "orange", "oil palm", "tomato;pepper", "cocoa;orange")] <- "fruit"
	d$yield_part[d$crop %in% c("cabbage", "lettuce")] <- "leaves"
	d$yield_part[d$crop == "sugarcane"] <- "stems"
	d$yield_part[d$crop %in% c("eucalyptus", "teak")] <- "wood"
	d$yield_part[d$crop == "rubber"] <- "latex"
	d$yield_part[d$crop == "unknown"] <- "none"

	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_isfresh <- TRUE

	char_cols <- sapply(d, is.character)
	d[char_cols] <- lapply(d[char_cols], trimws)

	d <- unique(d)
	d$trial_id <- as.character(seq_len(nrow(d)))

	dlong <- dlong[dlong$hhid %in% d$hhid, ]

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}
