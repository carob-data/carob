# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# crop_production: production of this crop by the household (kg)
# crop_amount_consumed: amount of the crop used as food by the household (kg)
# crop_amount_labour: amount of the crop used as payment (food) for hired labour (kg)
# crop_amount_seed: amount of the crop kept as seed (kg)
# farm_income_perc: part of the household income that comes from crops and livestock (%)
# wealth_class: wealth category of the household used to stratify the survey
# offfarm_worker: does a household member work on land of other people?
# crop_manager: household member(s) that manage the field
# sale_manager: household member(s) that decide about the sale of the harvest
# residue_use: what the residue (haulms) of the crop is used for
# production_constraint: major constraints to crop production according to the farmer
# food_shortage_months: months in which the household struggles to get sufficient food

carob_script <- function(path) {

"N2Africa is to contribute to increasing biological nitrogen fixation and
productivity of grain legumes among African smallholder farmers which will
contribute to enhancing soil fertility, improving household nutrition and
increasing income levels of smallholder farmers. As a vision of success,
N2Africa will build sustainable, long-term partnerships to enable African
smallholder farmers to benefit from symbiotic N2-fixation by grain legumes
through effective production technologies including inoculants and fertilizers
adapted to local settings. A strong national expertise in grain legume
production and N2-fixation research and development will be the legacy of the
project. This dataset covers the Tanzania baseline survey conducted in 2013
across four districts in the Northern Zone: Moshi Rural (Kilimanjaro),
Lushoto (Tanga), Arumeru (Arusha), and Hai (Kilimanjaro)."

issues <- "
	The source has one harvest amount per field, also if it is intercropped, and does not say for which crop.
	In 58% of maize and bean fields (households with one field) that amount equals the bean production of the household.
	The coordinates are for the ward (or a nearby place), not for the village or the household.
	The unit of the seed, sales and consumption amounts is not given, but they add up to the production in kg.
	The relative shares of the crops do not always add up to 100%.
"

notes <- "
	There is one row for each crop in a field.
	The yield of sole crops is the harvest of the field divided by its size.
	The yield of intercropped legumes is the household production divided by the area of all fields with that legume.
	The yield of other intercrops is not known.
	Varieties of intercrops are only given if the name clearly belongs to one of the crops.
	Field sizes and farm sizes of zero are missing values.
	A harvest of zero kg is kept as zero only if the source has a unit for it.
	The tomato harvest in 'CRETES' (crates) is not used because the weight of a crate is unknown.
	The weight units '115' and '345' in the legume table are kg.
	Amounts followed by an S (e.g. '20S') were read as numbers. 'SOME' and 'ALL' are not used.
	Field distance is in minutes walking; distances in km were not used.
	crop_rotation is for the household: '_' intercrop, ';' next season, '#' another field.
	'Soybean' in the legume tables is common bean. No field has soybean, but these households grow the bean variety 'Soya'.
	Fertilizer amounts are not reported. N, P and K are only known (0) for unfertilized fields.
	Livestock numbers are in the long table.
	NOT PROCESSED
	harvest of intercropped fields: one amount per field, and it is not known for which crop
	varieties of intercropped fields: names such as 'local' or 'red' that could be of any of the crops
	a_d_general_2.csv: age of the household head if that is not the farmer
	j_nutrition_1.csv: months in which the food comes from the farm or from other sources
	period_left_fallow (e_land_use_1.csv): mostly 'months' or 'seasons' for 62 households
"

	uri <- "doi:10.25502/6W1Q-XJ07/D"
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
		carob_completion = 90,
		carob_LLM = "Claude Opus 5.6",
		carob_contributor = "Mitchelle Njukuya",
		carob_date = "2026-06-24",
		carob_effort = NA,
		design = NA
	)

	f1 <- ff[basename(ff) == "a_d_general_1.csv"]
	f2 <- ff[basename(ff) == "a_d_general_2.csv"]
	f3 <- ff[basename(ff) == "a_d_general_4.csv"]
	f4 <- ff[basename(ff) == "e_land_use_1.csv"]
	f5 <- ff[basename(ff) == "e_land_use_2.csv"]
	f6 <- ff[basename(ff) == "f_crop_production.csv"]
	f7 <- ff[basename(ff) == "g_legume_utilisation_1.csv"]
	f8 <- ff[basename(ff) == "g_legume_utilisation_2.csv"]
	f9 <- ff[basename(ff) == "a_d_general_3.csv"]
	f10 <- ff[basename(ff) == "h_production_constraints_1.csv"]
	f11 <- ff[basename(ff) == "j_nutrition_1.csv"]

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

	# Standardize crop names; used for the fields, the rotations and the legumes
	clean_crop <- function(x) {
		x <- gsub("\\s+", " ", trimws(tolower(x)))
		x <- carobiner::replace_values(x,
			c("maze", "lyamungo maize", "beans", "bean", "cowpeas", "cow peas", "cow pea",
			  "pigeon peas", "pegion peas", "pegion pea", "pegeon pea", "pegeon peas", "pegeonpea", "pepeion pea", "pigeonpea", "legron pea",
			  "soya", "groundnuts", "ground nuts", "ground nut", "bambara nut", "bambaranati",
			  "green gram", "greengram", "greengrams", "green harm",
			  "sunflowes", "sanflower", "soughum", "soghum", "raice", "fingermillet",
			  "sweet potato", "sweet potatoes", "sseet potato",
			  "irish potato", "irish potatoes", "irishpotatoes", "potatoes", "pottato", "irish potato(red type)",
			  "tomatoes", "tomatto", "cabbaage", "onions", "onex", "yams", "yarms",
			  "pepper", "sweet pepper", "pili pili hoho", "hoho", "chill",
			  "vegetables", "vergetables", "small veges",
			  "fruits", "fruits(eg ovacado,sandarose0", "various",
			  "grasses", "grazing", "grazing area", "graizing", "majani ya malisho"),
			c("maize", "maize", "common bean", "common bean", "cowpea", "cowpea", "cowpea",
			  "pigeon pea", "pigeon pea", "pigeon pea", "pigeon pea", "pigeon pea", "pigeon pea", "pigeon pea", "pigeon pea", "pigeon pea",
			  "soybean", "groundnut", "groundnut", "groundnut", "bambara groundnut", "bambara groundnut",
			  "mung bean", "mung bean", "mung bean", "mung bean",
			  "sunflower", "sunflower", "sorghum", "sorghum", "rice", "finger millet",
			  "sweetpotato", "sweetpotato", "sweetpotato",
			  "potato", "potato", "potato", "potato", "potato", "potato",
			  "tomato", "tomato", "cabbage", "onion", "unknown", "yam", "yam",
			  # hoho is sweet pepper in Swahili
			  "bell pepper", "bell pepper", "bell pepper", "bell pepper", "chili pepper",
			  "vegetable", "vegetable", "vegetable",
			  "fruit", "fruit", "unknown",
			  "pasture", "pasture", "pasture", "pasture", "pasture"),
			must_have = FALSE
		)
		# not crops, or not interpretable
		x[x %in% c("", "fallow", "main", "rains", "short", "v", "trees")] <- NA
		x
	}

	split_crops <- function(s) {
		s <- gsub("\\s+", " ", tolower(trimws(s)))
		s <- gsub("maize and beans|maize beans", "maize/beans", s)
		s <- gsub("beans and sunflower", "beans/sunflower", s)
		s <- gsub("trees\\+grasses for animals\\+potatoes", "grasses/potatoes", s)
		x <- clean_crop(unlist(strsplit(s, "/")))
		unique(x[!is.na(x)])
	}

	# a_d_general_1.csv: location and date
	site <- toupper(gsub("\\s+", " ", trimws(r1$action_site)))
	adm2 <- carobiner::fix_name(tolower(sub("/.*$", "", site)), "title")
	d1 <- data.frame(
		hhid = r1$farm_id,
		country = "Tanzania",
		adm1 = carobiner::replace_values(adm2, c("Moshi Rural", "Hai", "Lushoto", "Arumeru"), c("Kilimanjaro", "Kilimanjaro", "Tanga", "Arusha")),
		# these wards of the former Arumeru district are now in Meru
		adm2 = carobiner::replace_values(adm2, "Arumeru", "Meru"),
		location = carobiner::fix_name(tolower(trimws(r1$village)), "title"),
		elevation = as.numeric(r1$gps_altitude),
		interview_date = sprintf("%04d-%02d-%02d", r1$date_interview_yyyy, r1$date_interview_mm, r1$date_interview_dd),
		survey_year = r1$date_interview_yyyy,
		wealth_class = gsub("low high", "low-high", gsub("high low", "high-low", gsub("- ", "-", tolower(r1$wealth_gategory)))),
		geo_from_source = FALSE
	)

	# coordinates (degrees, minutes, seconds) of the ward that is given in "action_site"
	geo <- data.frame(matrix(ncol = 5, byrow = TRUE, c(
		"Arisi", -3.2933, 37.5203, 5000, "GeoNames, Marangu Mashariki ward",
		"Ashira", -3.2933, 37.5203, 5000, "GeoNames, Marangu Mashariki ward",
		"Baga", -4.7833, 38.4167, 3000, "GeoNames, Baga village",
		"Kiruweni", -3.3303, 37.5781, 5000, "GeoNames, Mwika Kusini ward",
		"Kwembago", -4.7833, 38.2833, 5000, "GeoNames, Kwembago forest reserve",
		"Kwemkwazu", -4.3631, 38.2842, 10000, "GeoNames, Mnazi ward",
		"Makiba", -3.4897, 36.9928, 7000, "GeoNames, Makiba ward",
		"Kilimo Makuyuni", -3.4019, 37.5717, 7000, "GeoNames, Makuyuni ward",
		"Malibwi", -4.7167, 38.3833, 3000, "GeoNames, Malibwi village",
		"Malula", -3.3228, 37.0136, 7000, "GeoNames, King'ori ward",
		"Mbaaseni", -3.2375, 36.9400, 7000, "GeoNames, Leguruki ward",
		"Mbuguni", -3.5667, 36.9500, 3000, "GeoNames, Mbuguni village",
		"Mungushi", -3.3031, 37.1603, 7000, "GeoNames, Masama Kusini ward",
		"Ngu'ni", -3.2089, 37.1647, 5000, "GeoNames, Masama Kati ward",
		"Rundugai", -3.4350, 37.2233, 7000, "GeoNames, Masama Rundugai ward",
		"Tindigani", -3.4290, 37.0740, 10000, "LLM memory, Kilimanjaro International Airport (KIA ward)"
	)))
	names(geo) <- c("location", "latitude", "longitude", "geo_uncertainty", "geo_source")
	geo[, 2:4] <- lapply(geo[, 2:4], as.numeric)
	d1 <- merge(d1, geo, by = "location", all.x = TRUE)

	# a_d_general_2.csv: demographics
	d2 <- data.frame(
		hhid = r2$farm_id,
		sex = carobiner::replace_values(r2$sex_farmer, c("M", "F"), c("male", "female")),
		age = as.numeric(r2$age_farmer),
		is_head = r2$farmer_head_hh == "Y",
		hh_size = as.numeric(r2$total_number_hh),
		hh_adult_women = r2$females_17_35 + r2$females_36_60,
		hh_adult_men = r2$males_17_35 + r2$males_36_60,
		hh_child_18 = r2$children_0_16,
		hh_elders = r2$females_over_60 + r2$males_over_60,
		education = tolower(r2$highest_education_hh),
		hired_labour = r2$hired_labour_outside_hh == "Y",
		offfarm_worker = r2$work_on_other_people_fields == "Y"
	)
	d2$age[which(d2$age < 12)] <- NA
	# zero persons in all classes: not recorded
	i <- which(rowSums(d2[, c("hh_adult_women", "hh_adult_men", "hh_child_18", "hh_elders")]) == 0)
	d2[i, c("hh_adult_women", "hh_adult_men", "hh_child_18", "hh_elders")] <- NA
	d2$hh_size[which(d2$hh_size == 0)] <- NA

	# a_d_general_3.csv: income
	inc <- r9[r9$main_source_income_hh == "Y", ]
	inc$src <- gsub("remitttances", "remittances", tolower(inc$importance_agriculture_hh))
	d9 <- aggregate(src ~ farm_id, inc, \(x) paste(x, collapse = ";"))
	names(d9) <- c("hhid", "hh_income_source")
	r9$farm <- ifelse(r9$importance_agriculture_hh %in% c("Cropping", "Livestock"), r9$proportion_of_total_income, 0)
	inc <- aggregate(cbind(farm, proportion_of_total_income) ~ farm_id, r9, sum)
	inc <- inc[inc$proportion_of_total_income > 0, ]
	inc <- data.frame(hhid = inc$farm_id, farm_income_perc = round(100 * inc$farm / inc$proportion_of_total_income, 1))
	d9 <- merge(d9, inc, by = "hhid", all = TRUE)

	# h_production_constraints_1.csv
	constraints <- tolower(gsub("\\s+", " ", trimws(r10$major_constraints)))
	d10 <- data.frame(hhid = r10$farm_id, production_constraint = gsub(" *, *", ";", constraints))

	# j_nutrition_1.csv
	fs <- r11[r11$item == "Struggling to get sufficient food", ]
	mnt <- c("jan", "feb", "mar", "apr", "may", "jun", "jul", "aug", "sept", "oct", "nov", "dec")
	d11 <- data.frame(
		hhid = fs$farm_id,
		food_shortage_months = apply(fs[, mnt], 1, \(x) {
			if (all(is.na(x))) return(NA)
			if (!any(x == "Y", na.rm = TRUE)) return("none")
			paste(gsub("sept", "sep", mnt[which(x == "Y")]), collapse = ";")
		})
	)

	# a_d_general_4.csv: livestock, long table
	dlong <- data.frame(
		hhid = r3$farm_id,
		animal = carobiner::replace_values(tolower(trimws(r3$livestock_type)), c("goats", "pigs", "rabbits"), c("goat", "pig", "rabbit")),
		heads = as.numeric(r3$livestock_number)
	)
	dlong <- aggregate(heads ~ hhid + animal, dlong, sum)

	# e_land_use_1.csv: farm size
	d4 <- data.frame(hhid = r4$farm_id, farmland = as.numeric(r4$total_area_ha))
	d4$farmland[which(d4$farmland == 0)] <- NA

	# e_land_use_2.csv: crop rotation
	rot <- apply(r5[, c("season_2012a", "season_2012b", "season_2013a", "season_2013b")], 1, \(s) {
		x <- sapply(s[!is.na(s)], \(i) paste(split_crops(i), collapse = "_"))
		paste(x[x != ""], collapse = ";")
	})
	d5 <- data.frame(hhid = r5$farm_id, crop_rotation = rot)
	d5 <- aggregate(crop_rotation ~ hhid, d5[d5$crop_rotation != "", ], \(x) paste(unique(x), collapse = "#"))

	# f_crop_production.csv: fields
	harvest <- gsub("kg|\\(rete\\)|cofee| ", "", tolower(r6$harvest_amount))
	harvest <- as.numeric(harvest)
	harvest[which(harvest == 0 & is.na(r6$weight_unit))] <- NA
	harvest[which(r6$weight_unit == "CRETES")] <- NA

	wd <- gsub("\\s+", "", tolower(r6$walking_distance_min))
	wd[wd == "1:30hr"] <- "90"
	wd[wd == "1hr"] <- "60"
	wd[wd == "o" | grepl("home|house", wd)] <- "0"
	wd[grepl("km", wd)] <- NA
	wd <- gsub("minutes?|min|lessthan", "", wd)
	# for a range, use the mean
	wd <- sapply(strsplit(wd, "-"), \(x) mean(as.numeric(x)))

	ft <- gsub(" ", "", tolower(r6$min_fert_type))
	ft <- gsub("minjingu|minjungu", "minjingu", ft)
	ft <- carobiner::replace_values(ft,
		c("n", "none", "notused", "mpk", "npkmixturewithorganic", "dapurea", "ureaminjingu", "minjingu/urea/npk/dap."),
		c("none", "none", "none", "npk", "npk", "dap/urea", "urea/minjingu", "minjingu/urea/npk/dap"), must_have = FALSE)
	ft <- sapply(strsplit(ft, "/"), \(x) {
		x <- carobiner::replace_values(x,
			c("dap", "npk", "can", "minjingu", "so4", "booster", "boosier", "busta"),
			c("DAP", "NPK", "CAN", "Minjingu", "DAS", "foliar", "foliar", "foliar"), must_have = FALSE)
		if (anyNA(x)) NA else paste(x, collapse = ";")
	})
	fused <- ft != "none"
	no_fert <- ifelse(fused, NA, 0)

	fields <- data.frame(
		hhid = r6$farm_id,
		field_id = as.character(r6$field),
		field_size = ifelse(r6$size_ha > 0, r6$size_ha, NA),
		field_distance = wd,
		harvest = harvest,
		varieties = tolower(gsub(" *[/,] *", ";", trimws(r6$varieties))),
		fertilizer_used = fused,
		fertilizer_type = ft,
		fertilizer_amount = no_fert,
		N_fertilizer = no_fert,
		P_fertilizer = no_fert,
		K_fertilizer = no_fert,
		OM_used = r6$organic_input_applied == "Y",
		inoculated = r6$inoculant_applied == "Y",
		crop_manager = tolower(r6$field_managed_by),
		sale_manager = tolower(r6$harvest_sale_decided_by)
	)
	# fertilizers in the varieties column
	fields$varieties[grepl("urea|yrea|dap", fields$varieties)] <- NA

	# one row for each crop in a field
	d6 <- lapply(1:4, \(i) {
		x <- r6[[paste0("crop_", i)]]
		share <- as.numeric(gsub("O", "0", r6[[paste0("crop_", i, "_rel_share")]]))
		x <- lapply(x, split_crops)
		n <- lengths(x)
		data.frame(fields[rep(1:nrow(r6), n), ], rec = rep(1:nrow(r6), n), crop = unlist(x), share = rep(ifelse(n == 1, share, NA), n))
	})
	d6 <- do.call(rbind, d6)
	d6 <- d6[!duplicated(d6[, c("rec", "crop")]), ]
	ncrops <- table(d6$rec)
	d6$intercropped <- as.vector(ncrops[as.character(d6$rec)]) > 1
	all_crops <- split(d6$crop, d6$rec)
	d6$intercrops <- mapply(\(crop, rec) paste(setdiff(all_crops[[rec]], crop), collapse = ";"), d6$crop, as.character(d6$rec))
	d6$intercrops[!d6$intercropped] <- NA
	d6$intercrop_fraction <- ifelse(d6$intercropped, d6$share / 100, NA)
	# varieties are given for the field. In intercropped fields, only use the names that clearly belong to one of the crops
	d6$variety <- ifelse(d6$intercropped, NA, d6$varieties)
	known <- c(
		"maize" = "^(see+dc[oi]|sedco|panna|pana$|maize pannar|stuka|situka|pioneer|kilima|kitale|katumaini|dk|zambia dk|8053|513|h-?[56]|hybrid ?[56]|hybrid\\(dk)",
		"common bean" = "^(soya|soyya|yell?o?w? soya|yelow soya|redsoya|ro[sz]e ?koko|ros[ec]o?co|jesca|canad|selian|selliani|lyamungo|kariasee|karasee|kaeiasee|local variety\\(ka|local\\(rose|masai red|bukoba|(red|white|purple) ?beans)",
		"coffee" = "^arabica",
		"banana" = "^(mchare|matoke)",
		"cassava" = "^(kibanda meno|kigoma red)",
		"sunflower" = "^fedha",
		"sorghum" = "^serena",
		"bell pepper" = "^califor"
	)
	for (crop in names(known)) {
		i <- which(d6$intercropped & d6$crop == crop)
		d6$variety[i] <- sapply(strsplit(d6$varieties[i], ";"), \(x) {
			x <- unique(grep(known[crop], trimws(x), value = TRUE))
			if (length(x) == 0) NA else paste(x, collapse = ";")
		})
	}
	d6$varieties <- NULL
	d6$share <- NULL

	# g_legume_utilisation_1.csv
	amount <- lapply(r7[, c("amount_for_sale", "amount_for_hh", "amount_for_payment_food_hired_lab", "amount_kept_seed_planting")], \(x) {
		x[x %in% c("ALL", "SOME", "S")] <- NA
		as.numeric(sub("S$", "", x))
	})
	d7 <- data.frame(r7$farm_id, clean_crop(r7$crop), as.numeric(r7$total_production_farm), amount)
	# "soybean" is the bean variety that is called "soya" (see notes)
	d7[[2]][d7[[2]] == "soybean"] <- "common bean"
	names(d7) <- c("hhid", "crop", "crop_production", "crop_amount_sold", "crop_amount_consumed", "crop_amount_labour", "crop_amount_seed")
	d7 <- aggregate(. ~ hhid + crop, d7, sum, na.action = na.pass)

	# g_legume_utilisation_2.csv
	use <- tolower(r8$haulm_use)
	use <- cbind(
		ifelse(grepl("feed|livestock", use), "fed to livestock", NA),
		ifelse(grepl("inco", use), "incorporated", NA),
		ifelse(grepl("burn", use), "burned", NA),
		ifelse(grepl("sale|sell", use), "sold", NA),
		ifelse(grepl("donate|give", use), "given away", NA)
	)
	d8 <- data.frame(
		hhid = r8$farm_id,
		crop = clean_crop(r8$legume_type),
		residue_use = apply(use, 1, \(x) paste(na.omit(x), collapse = ";"))
	)
	d8$crop[d8$crop == "soybean"] <- "common bean"
	d8 <- d8[!is.na(d8$crop) & d8$residue_use != "", ]

	d <- merge(d6, d7, by = c("hhid", "crop"), all = TRUE)
	d <- merge(d, d8, by = c("hhid", "crop"), all.x = TRUE)

	# yield of sole crops
	d$yield <- ifelse(d$intercropped, NA, d$harvest / d$field_size)
	# yield of intercropped legumes: household production over the area of all its fields with that legume
	area <- aggregate(field_size ~ hhid + crop, d, sum, na.action = na.pass)
	names(area)[3] <- "crop_area"
	d <- merge(d, area, by = c("hhid", "crop"), all.x = TRUE)
	i <- which(d$intercropped & !is.na(d$crop_production))
	d$yield[i] <- (d$crop_production / d$crop_area)[i]
	d$crop_area <- d$rec <- d$harvest <- NULL

	d$yield_part <- NA_character_
	d$yield_part[d$crop %in% c("maize", "sorghum", "rice", "millet", "finger millet")] <- "grain"
	d$yield_part[d$crop %in% c("common bean", "cowpea", "pigeon pea", "soybean", "groundnut", "bambara groundnut", "chickpea", "mung bean", "sunflower", "cotton", "coffee")] <- "seed"
	d$yield_part[d$crop %in% c("cassava", "sweetpotato")] <- "roots"
	d$yield_part[d$crop %in% c("potato", "yam")] <- "tubers"
	d$yield_part[d$crop == "onion"] <- "bulbs"
	d$yield_part[d$crop %in% c("cabbage", "tea")] <- "leaves"
	d$yield_part[d$crop %in% c("tomato", "bell pepper", "chili pepper", "banana", "fruit")] <- "fruit"
	d$yield_part[is.na(d$yield)] <- NA
	d$yield_isfresh <- ifelse(is.na(d$yield), NA, TRUE)

	d <- merge(d1, d, by = "hhid", all.x = TRUE)
	d <- merge(d, d2, by = "hhid", all.x = TRUE)
	d <- merge(d, d4, by = "hhid", all.x = TRUE)
	d <- merge(d, d5, by = "hhid", all.x = TRUE)
	d <- merge(d, d9, by = "hhid", all.x = TRUE)
	d <- merge(d, d10, by = "hhid", all.x = TRUE)
	d <- merge(d, d11, by = "hhid", all.x = TRUE)

	# the household is the unit of the survey
	d$trial_id <- d$hhid
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}
