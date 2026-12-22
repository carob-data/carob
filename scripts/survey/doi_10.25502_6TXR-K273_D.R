
# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# animal: dog, rat (reported in household livestock ownership table)

carob_script <- function(path) {

"N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project. The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries."

issues <- "
	Five Zimbabwe legume plots report area >= 100 (likely m2 rather than ha); set to NA.
	Some legume and single-crop field records have small areas paired with large harvests, producing extreme per-ha yields; kept as reported.
	Labour costs from c_labour.csv are daily wage rates in local currency rather than per-ha costs; only labour days are kept.
	Some households report hh_size > 30 (up to 150); kept as reported.
"

notes <- "
	Survey spans 8 African countries (2010-2011); all tables are merged on hhid (farm_id) and standardized crop name.
	Missing homestead GPS coordinates were filled from location/ward medians or GeoNames village/district lookups (geo_from_source = FALSE).
	Legume yields and input rates use legume area from g2_cult_legumes.csv; major crop yields use area from single-crop fields in f_land_holding.csv (multi-crop field yields left NA).
	Livestock counts from e_livestock_ownership.csv are stored in the long table (hhid, animal, heads, purpose).
	Household age/sex composition counts (hh_adult_women, hh_adult_men, hh_child_18, hh_elders) are derived from a4_demographic.csv.
	Not processed: a3_demographic.csv, b_income.csv, d_hh_cooking.csv, d_hh_equipment.csv, d_hh_farm_tools.csv, d_hh_house_flooring/roof/wall.csv, d_hh_livestock_facilities.csv, d_hh_other.csv, d_hh_storage_harvest.csv, d_hh_transport.csv, g1_cult_legumes.csv, h1-h3 food/nutrition tables.
"

	uri <- "doi:10.25502/6TXR-K273/D"
	group <- "survey"

	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "N2Africa",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_completion = 100,
		carob_contributor = "Mitchelle Njukuya",
		carob_date = "2026-06-11",
		carob_effort = NA,
		design = NA
	)

	f0 <- ff[basename(ff) == "general.csv"]
	f1 <- ff[basename(ff) == "a1_a3_demographic.csv"]
	f2 <- ff[basename(ff) == "a4_demographic.csv"]
	f3 <- ff[basename(ff) == "c_labour.csv"]
	f8 <- ff[basename(ff) == "d_hh_irrigation.csv"]
	f9 <- ff[basename(ff) == "d_hh_power.csv"]
	f10 <- ff[basename(ff) == "d_hh_water_source.csv"]
	f11 <- ff[basename(ff) == "e_livestock_ownership.csv"]
	f12 <- ff[basename(ff) == "f_land_holding.csv"]
	f13 <- ff[basename(ff) == "g2_cult_legumes.csv"]
	f14 <- ff[basename(ff) == "g3_production_legumes.csv"]
	f15 <- ff[basename(ff) == "g4_inputs_other.csv"]
	f16 <- ff[basename(ff) == "g5_prod_major_crops.csv"]
	f17 <- ff[basename(ff) == "h4_legumes_hauls.csv"]
	f18 <- ff[basename(ff) == "i_markets.csv"]
	f19 <- ff[basename(ff) == "location.csv"]

	r0 <- read.csv(f0)
	r1 <- read.csv(f1)
	r2 <- read.csv(f2)
	r3 <- read.csv(f3)
	r8 <- read.csv(f8)
	r9 <- read.csv(f9)
	r10 <- read.csv(f10)
	r11 <- read.csv(f11)
	r12 <- read.csv(f12)
	r13 <- read.csv(f13)
	r14 <- read.csv(f14)
	r15 <- read.csv(f15)
	r16 <- read.csv(f16)
	r17 <- read.csv(f17)
	r18 <- read.csv(f18)
	r19 <- read.csv(f19)

	# Standardize crop names consistently across all modules before joining on (hhid, crop)
	clean_crop <- function(x) {
		x <- tolower(trimws(as.character(x)))
		x[grepl("common bean|bush bean|beans, bush beans|string bean|voluble beans|wax bean|w\\.bean|n\\.bean|o\\.bean|j\\.bean|m\\.bean|creeper bean|sugarbeans", x)] <- "common bean"
		x[grepl("climbing bean|climbing beans|common beans/bush beans", x)] <- "common bean"
		x[grepl("^soybeans?$|^soja$", x)] <- "soybean"
		x[grepl("^cowpeas?$", x)] <- "cowpea"
		x[grepl("^groundnuts?$", x)] <- "groundnut"
		x[grepl("bambara nuts|bambara groundnut|bambara groundnuts|bambara beans|mbande|b\\.bean|b\\.bena", x)] <- "bambara groundnut"
		x[grepl("greengram|greengrams", x)] <- "mung bean"
		x[grepl("garden peas|green peas|petit pois", x)] <- "pea"
		x[grepl("pigeonpeas|nandolo", x)] <- "pigeon pea"
		x[grepl("nhemba bean", x)] <- "cowpea"
		x[grepl("boer bean|fava bean|macaco bean", x)] <- "faba bean"
		x[grepl("^maize$|msize", x)] <- "maize"
		x[grepl("^rice$", x)] <- "rice"
		x[grepl("^wheat$", x)] <- "wheat"
		x[grepl("sorghum|sorhum|soghun|guinea corn|mapfunde", x)] <- "sorghum"
		x[grepl("pearl millet", x)] <- "pearl millet"
		x[grepl("rapoko", x)] <- "finger millet"
		x[grepl("^milllet$|^millet$", x)] <- "millet"
		x[grepl("^cassava$|^manioc$|^mashava$", x)] <- "cassava"
		x[grepl("sweet potato|wweet potato", x)] <- "sweetpotato"
		x[grepl("irish potato|irish patato|irish poatato|^potato$|^irish$", x)] <- "potato"
		x[grepl("^yam$|^yams$|^igname$", x)] <- "yam"
		x[grepl("cocoyam|colocase|colocasse|taro|madhumbe", x)] <- "taro"
		x[grepl("^sunflower$|^tournesol$", x)] <- "sunflower"
		x[grepl("^sesame$", x)] <- "sesame"
		x[grepl("^cotton$", x)] <- "cotton"
		x[grepl("^tomato$", x)] <- "tomato"
		x[grepl("^onion$", x)] <- "onion"
		x[grepl("^carrot$|^carrots$", x)] <- "carrot"
		x[grepl("eggplant|egglplant|aubergine", x)] <- "eggplant"
		x[grepl("^cabbage$|^cavage$|^choux$", x)] <- "cabbage"
		x[grepl("^okra$|^okfro$", x)] <- "okra"
		x[grepl("^pepper$|^piment$", x)] <- "pepper"
		x[grepl("^lettuce$", x)] <- "lettuce"
		x[grepl("^cucumber$", x)] <- "cucumber"
		x[grepl("^turnips$", x)] <- "turnip"
		x[grepl("^garlic$", x)] <- "garlic"
		x[grepl("^amaranth$|^amarenth$|^amarante$|green amarantha", x)] <- "amaranth"
		x[grepl("sukuma", x)] <- "kale"
		x[grepl("^banana$", x)] <- "banana"
		x[grepl("^mango$|^mangoes$", x)] <- "mango"
		x[grepl("^pineapples$", x)] <- "pineapple"
		x[grepl("^water melon$|^watermelon$", x)] <- "watermelon"
		x[grepl("^coffee$", x)] <- "coffee"
		x[grepl("^tea$", x)] <- "tea"
		x[grepl("^cocoa$", x)] <- "cocoa"
		x[grepl("^sugarcane$", x)] <- "sugarcane"
		x[grepl("^ginger$", x)] <- "ginger"
		x[grepl("fodder legume|lucina", x)] <- "forage crop"
		x[grepl("^caliandra$", x)] <- "forage crop"
		x[grepl("nappier|naipper", x)] <- "napier grass"
		x[grepl("hay grass|rusena|canada|cameroun", x)] <- "forage crop"
		x[x %in% c("bean", "beans", "irish beans")] <- "common bean"
		x[x == "butternuts"] <- "pumpkin"
		x[x == "g/corn"] <- "sorghum"
		x[x == "kales"] <- "kale"
		x[x == "lengalenga"] <- "amaranth"
		x[x == "lentils"] <- "lentil"
		x[x == "fruits"] <- "fruit"
		x[x == "vegetables"] <- "vegetable"
		x[x %in% c("", " ", "other (specify)", "soil", "crop", "trees", "straws", "millet stock", "kanannado",
			"kanan nabo", "dek", "moti", "mito", "spya", "sota", "arbre", "cana", "mexoeira",
			"mallaqueta", "mallauqeta", "malaguetta", "tigernut", "desmodium",
			"no crop legume planted last season", "coals", "masiya")] <- NA_character_
		x
	}

	sum_na <- function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
	paste_uniq <- function(x) {
		x <- trimws(as.character(x))
		x <- unique(x[!is.na(x) & nzchar(x)])
		if (length(x) == 0) NA_character_ else paste(x, collapse = ";")
	}

	# Interview dates and survey year (general.csv)
	iy <- as.integer(r0$date_interview_yyyy)
	im <- as.integer(r0$date_interview_mm)
	id <- as.integer(r0$date_interview_dd)
	iy[!is.na(iy) & iy < 2000] <- NA_integer_
	ok_dt <- !is.na(iy) & !is.na(im) & im >= 1 & im <= 12 & !is.na(id) & id >= 1 & id <= 31
	d0 <- data.frame(
		hhid = as.character(r0$farm_id),
		interview_date = ifelse(ok_dt, sprintf("%04d-%02d-%02d", iy, im, id), ifelse(!is.na(iy), as.character(iy), NA_character_)),
		survey_year = iy
	)
	d0 <- d0[!duplicated(d0$hhid), ]

	# Household size and head status (a1_a3_demographic.csv)
	hhsz <- as.numeric(r1$household_number_of_people)
	hhsz[!is.na(hhsz) & hhsz < 0] <- NA_real_
	ih <- trimws(as.character(r1$household_head))
	d1 <- data.frame(
		hhid = as.character(r1$farm_id),
		hh_size = hhsz,
		is_head = ifelse(ih == "Yes", TRUE, ifelse(ih == "No", FALSE, NA))
	)
	d1 <- d1[!duplicated(d1$hhid), ]

	# Household member composition counts (a4_demographic.csv)
	a_age <- as.numeric(r2$age)
	a_age[!is.na(a_age) & (a_age < 0 | a_age > 120)] <- NA_real_
	a_sex <- tolower(trimws(as.character(r2$gender)))
	r2_comp <- data.frame(
		hhid = as.character(r2$farm_id),
		hh_child_18 = as.integer(!is.na(a_age) & a_age < 18),
		hh_adult_women = as.integer(!is.na(a_age) & a_age >= 18 & a_age < 65 & a_sex == "female"),
		hh_adult_men = as.integer(!is.na(a_age) & a_age >= 18 & a_age < 65 & a_sex == "male"),
		hh_elders = as.integer(!is.na(a_age) & a_age >= 65)
	)
	d2 <- aggregate(cbind(hh_child_18, hh_adult_women, hh_adult_men, hh_elders) ~ hhid, data = r2_comp, FUN = sum)

	# Hired labour days per household (c_labour.csv)
	lab_days <- as.numeric(r3$no_days)
	lab_days[!is.na(lab_days) & lab_days < 0] <- NA_real_
	lab_act <- tolower(trimws(as.character(r3$activity)))
	r3_tmp <- data.frame(
		hhid = as.character(r3$farm_id),
		plot_labour = lab_days,
		weeding_labour = ifelse(lab_act == "weeding", lab_days, 0),
		fertilizer_labour = ifelse(lab_act == "fertilizer application", lab_days, 0)
	)
	d3 <- aggregate(cbind(plot_labour, weeding_labour, fertilizer_labour) ~ hhid, data = r3_tmp, FUN = sum_na, na.action = na.pass)

	# Irrigation method per household (d_hh_irrigation.csv)
	im_raw <- tolower(trimws(as.character(r8$type)))
	im_clean <- rep(NA_character_, length(im_raw))
	im_clean[grepl("bucket|bucet|watering|sprinkling|hand sprinkler|calabash|perforated bowl|perforated calabash", im_raw)] <- "manual"
	im_clean[grepl("canal|channel irrigation|canalization", im_raw)] <- "surface"
	im_clean[grepl("drip", im_raw)] <- "drip"
	im_clean[grepl("diesel pump|treadle pump|water pump|surface water", im_raw)] <- "surface"
	im_clean[grepl("bassin|basin", im_raw)] <- "basin"
	im_clean[grepl("dam", im_raw)] <- "flood"
	im_clean[grepl("^rain$|rain water", im_raw)] <- "none"
	im_clean[is.na(im_clean) & nzchar(im_raw)] <- "unknown"
	r8_tmp <- data.frame(hhid = as.character(r8$farm_id), irrigation_method = im_clean)
	r8_tmp <- r8_tmp[!is.na(r8_tmp$irrigation_method), ]
	d8 <- aggregate(irrigation_method ~ hhid, data = r8_tmp, FUN = paste_uniq)
	d8$irrigated <- d8$irrigation_method != "none"

	# Electricity per household (d_hh_power.csv)
	r9_tmp <- data.frame(
		hhid = as.character(r9$farm_id),
		electricity = grepl("electric|solar|generator|battery|batteries|bulb|pile|cell|torch|flash light|lamp", tolower(trimws(as.character(r9$type))))
	)
	d9 <- aggregate(electricity ~ hhid, data = r9_tmp, FUN = any)

	# Water source per household (d_hh_water_source.csv)
	r10_tmp <- data.frame(hhid = as.character(r10$farm_id), water_source = trimws(as.character(r10$type)))
	r10_tmp$water_source[r10_tmp$water_source == ""] <- NA_character_
	d10 <- aggregate(water_source ~ hhid, data = r10_tmp, FUN = paste_uniq, na.action = na.pass)

	# Livestock ownership in long table (e_livestock_ownership.csv)
	an_raw <- trimws(tolower(as.character(r11$livestock)))
	purp <- rep(NA_character_, length(an_raw))
	purp[grepl("dairy|caows for dairy", an_raw)] <- "milk"
	purp[grepl("draft|oxen", an_raw)] <- "draft-power"
	purp[grepl("meat|^broilers$", an_raw)] <- "meat"
	purp[an_raw == "bees"] <- "honey"

	an <- an_raw
	an[grepl("cattle|cattke|dairy cows|caows for dairy|cows for meat|cows for draft|oxen|calves|^kid$|^kids$", an)] <- "cattle"
	an[grepl("goats|goast|gaots", an)] <- "goat"
	an[grepl("^sheep$", an)] <- "sheep"
	an[grepl("chickens|broilers", an)] <- "chicken"
	an[grepl("turkeys|turkey-cock", an)] <- "turkey"
	an[grepl("ducks|canard", an)] <- "duck"
	an[an == "goose"] <- "goose"
	an[grepl("guinea fowls", an)] <- "guinea fowl"
	an[grepl("doves/pigeons|doves\\|pigeons", an)] <- "pigeon"
	an[an == "pigs"] <- "pig"
	an[an == "rabbits"] <- "rabbit"
	an[an == "bees"] <- "bee"
	an[grepl("fish", an)] <- "fish"
	an[an == "donkeys"] <- "donkey"
	an[an == "horse"] <- "horse"
	an[an == "dogs"] <- "dog"
	an[grepl("guinea pigs|cobay", an)] <- "guinea pig"
	an[an == "pet rat"] <- "rat"
	an[an %in% c("", "uc")] <- NA_character_

	hds <- as.numeric(r11$total_no)
	hds[!is.na(hds) & hds < 0] <- NA_real_
	dlong <- data.frame(
		hhid = as.character(r11$farm_id),
		animal = an,
		heads = hds,
		purpose = purp
	)
	dlong <- dlong[!is.na(dlong$animal), ]

	# Land holding: household total farmland, tenure, and single-crop field areas (f_land_holding.csv)
	fl_a <- as.numeric(r12$area)
	fl_a[!is.na(fl_a) & fl_a <= 0] <- NA_real_
	r12_hh <- data.frame(hhid = as.character(r12$farm_id), farmland = fl_a, land_tenure = trimws(as.character(r12$ownership)))
	r12_hh$land_tenure[r12_hh$land_tenure == ""] <- NA_character_
	d12_area <- aggregate(farmland ~ hhid, data = r12_hh, FUN = sum_na, na.action = na.pass)
	d12_ten <- aggregate(land_tenure ~ hhid, data = r12_hh, FUN = paste_uniq, na.action = na.pass)
	d12_hh <- merge(d12_area, d12_ten, by = "hhid", all = TRUE)

	nc_fl <- rowSums(r12[, c("crop_1_ls", "crop_2_ls", "crop_3_ls", "crop_4_ls")] != "" & !is.na(r12[, c("crop_1_ls", "crop_2_ls", "crop_3_ls", "crop_4_ls")]))
	r12_1c <- data.frame(
		hhid = as.character(r12$farm_id[nc_fl == 1]),
		crop = clean_crop(r12$crop_1_ls[nc_fl == 1]),
		fl_crop_area = fl_a[nc_fl == 1]
	)
	r12_1c <- r12_1c[!is.na(r12_1c$crop) & !is.na(r12_1c$fl_crop_area), ]
	d12_1c <- aggregate(fl_crop_area ~ hhid + crop, data = r12_1c, FUN = sum_na, na.action = na.pass)

	# Legume cultivation inputs and area (g2_cult_legumes.csv)
	clean_num <- function(x) {
		v <- as.numeric(x)
		v[!is.na(v) & v < 0] <- NA_real_
		v
	}
	g2_area <- clean_num(r13$area)
	g2_area[!is.na(g2_area) & (g2_area <= 0 | g2_area >= 50)] <- NA_real_
	mf_amt <- cbind(clean_num(r13$m_fert_1_amount), clean_num(r13$m_fert_2_amount), clean_num(r13$m_fert_3_amount))
	of_amt <- cbind(clean_num(r13$o_fert_1_amount), clean_num(r13$o_fert_2_amount), clean_num(r13$o_fert_3_amount))
	g2_fkg <- ifelse(rowSums(!is.na(mf_amt)) == 0, NA_real_, rowSums(mf_amt, na.rm = TRUE))
	g2_okg <- ifelse(rowSums(!is.na(of_amt)) == 0, NA_real_, rowSums(of_amt, na.rm = TRUE))

	inoc_raw <- trimws(as.character(r13$inoculant))
	inoc_raw[tolower(inoc_raw) %in% c("", "0", "-9999", "no")] <- NA_character_
	var_raw <- trimws(as.character(r13$variety))
	var_raw[var_raw == ""] <- NA_character_

	d13_raw <- data.frame(
		hhid = as.character(r13$farm_id),
		crop = clean_crop(r13$legume_type),
		variety = var_raw,
		leg_area = g2_area,
		fert_kg = g2_fkg,
		om_kg = g2_okg,
		fertilizer_type_g2 = apply(r13[, c("m_fert_1", "m_fert_2", "m_fert_3")], 1, paste_uniq),
		OM_type_g2 = apply(r13[, c("o_fert_1", "o_fert_2", "o_fert_3")], 1, paste_uniq),
		inoculated = !is.na(inoc_raw),
		inoculant = tolower(inoc_raw)
	)
	d13_raw <- d13_raw[!is.na(d13_raw$crop), ]
	d13_num <- aggregate(cbind(leg_area, fert_kg, om_kg) ~ hhid + crop, data = d13_raw, FUN = sum_na, na.action = na.pass)
	d13_chr <- aggregate(cbind(variety, fertilizer_type_g2, OM_type_g2, inoculant) ~ hhid + crop, data = d13_raw, FUN = paste_uniq, na.action = na.pass)
	d13_ino <- aggregate(inoculated ~ hhid + crop, data = d13_raw, FUN = any)
	d13 <- merge(d13_num, d13_chr, by = c("hhid", "crop"), all = TRUE)
	d13 <- merge(d13, d13_ino, by = c("hhid", "crop"), all = TRUE)

	# Legume production (g3_production_legumes.csv)
	d14_raw <- data.frame(
		hhid = as.character(r14$farm_id),
		crop = clean_crop(r14$legume),
		leg_prod_kg = clean_num(r14$total_production),
		leg_sold_kg = clean_num(r14$amount_sold)
	)
	d14_raw <- d14_raw[!is.na(d14_raw$crop), ]
	d14 <- aggregate(cbind(leg_prod_kg, leg_sold_kg) ~ hhid + crop, data = d14_raw, FUN = sum_na, na.action = na.pass)

	# Other crop inputs including fertilizers, OM, and pesticides (g4_inputs_other.csv)
	d15_raw <- data.frame(
		hhid = as.character(r15$farm_id),
		crop = clean_crop(r15$crop),
		fertilizer_type_g4 = apply(r15[, c("m_fert_1", "m_fert_2", "m_fert_3")], 1, paste_uniq),
		OM_type_g4 = apply(r15[, c("o_fert_1", "o_fert_2", "o_fert_3")], 1, paste_uniq),
		pest_raw = apply(r15[, c("bio_pest_1", "bio_pest_2", "bio_pest_3")], 1, paste_uniq)
	)
	d15_raw <- d15_raw[!is.na(d15_raw$crop), ]
	d15 <- aggregate(cbind(fertilizer_type_g4, OM_type_g4, pest_raw) ~ hhid + crop, data = d15_raw, FUN = paste_uniq, na.action = na.pass)

	# Major crop production (g5_prod_major_crops.csv)
	d16_raw <- data.frame(
		hhid = as.character(r16$farm_id),
		crop = clean_crop(r16$crop),
		maj_prod_kg = clean_num(r16$total_production_ls),
		maj_sold_kg = clean_num(r16$amount_sold)
	)
	d16_raw <- d16_raw[!is.na(d16_raw$crop), ]
	d16 <- aggregate(cbind(maj_prod_kg, maj_sold_kg) ~ hhid + crop, data = d16_raw, FUN = sum_na, na.action = na.pass)

	# Legume haulm residue management (h4_legumes_hauls.csv)
	d17_raw <- data.frame(
		hhid = as.character(r17$farm_id),
		crop = clean_crop(r17$legume),
		previous_crop_residue_management = tolower(trimws(as.character(r17$hauls_purpose)))
	)
	d17_raw$previous_crop_residue_management[d17_raw$previous_crop_residue_management == ""] <- NA_character_
	d17_raw <- d17_raw[!is.na(d17_raw$crop) & !is.na(d17_raw$previous_crop_residue_management), ]
	d17 <- aggregate(previous_crop_residue_management ~ hhid + crop, data = d17_raw, FUN = paste_uniq)

	# Market types per household (i_markets.csv)
	r18_tmp <- data.frame(hhid = as.character(r18$farm_id), market_type = tolower(trimws(as.character(r18$market_kind))))
	r18_tmp$market_type[r18_tmp$market_type == ""] <- NA_character_
	d18 <- aggregate(market_type ~ hhid, data = r18_tmp, FUN = paste_uniq, na.action = na.pass)

	## coordinate typos fixed before parsing (checked against neighbouring farms in the same location)
	r19$homestead_coord_northing[r19$farm_id == "RWA037"] <- "S01.48.53.8"   # was S02.48 (Tanzania); other Gakenyeri farms S01.48-49
	r19$homestead_coord_northing[r19$farm_id == "RWA330"] <- "S01.34.56"     # was S01.3456; other Nyamusanze farms S01.34.5x
	r19$homestead_coord_northing[r19$farm_id == "MOZ018"] <- "14.08.48,4"    # was 15.08 (Malawi); other luelele farms 14.08
	r19[r19$farm_id == "MOZ027", c("homestead_coord_northing", "homestead_coord_easting")] <- c("19.32.42,3", "32.53.51,0")  # lat/lon swapped
	r19[r19$farm_id %in% c("RWA151", "MOZ048"), c("homestead_coord_northing", "homestead_coord_easting")] <- NA  # fall in DRC / Zimbabwe, no basis to correct

	parse_coord <- function(x) {
	  x <- toupper(trimws(as.character(x)))
	  x <- gsub("O", "0", x)                      # letter O typed for zero (EOO842, O29)
	  x <- gsub("[A-Z]", "", x)                   # drop hemisphere letters; sign is set by country
	  x <- trimws(gsub("[^0-9.,]+", " ", x))      # ? * ' - and spaces are separators
	  sapply(x, function(s) {
	    if (is.na(s) || s == "") return(NA_real_)
	    tok <- regmatches(s, gregexpr("[0-9]+", s))[[1]]
	    sep <- regmatches(s, gregexpr("[^0-9]+", s))[[1]]
	    if (length(tok) > 3 && tok[1] == "0") {tok <- tok[-1]; sep <- sep[-1]}   # "0,36.42.33,3"
	    n <- length(tok)
	    num <- as.numeric(tok)
	    if (n == 1) {
	      v <- num
	      if (v > 180) v <- floor(v/100) + (v %% 100)/60          # DDMM
	    } else if (n == 2) {
	      if (num[1] > 180) {                                   # DDMM.mmm / DDDMM.mmm
	        m <- as.numeric(paste0(substr(tok[1], nchar(tok[1])-1, nchar(tok[1])), ".", tok[2]))
	        v <- floor(num[1]/100) + m/60
	      } else {                                              # decimal degrees
	        v <- as.numeric(paste0(tok[1], ".", tok[2]))
	      }
	    } else if (n == 3) {
	      if (nchar(tok[3]) == 2 && grepl("[.]", sep[1]) == grepl("[.]", sep[2]) && !grepl(",", sep[2])) {
	        m <- num[2]; sec <- num[3]                            # D.M.S
	      } else {
	        m <- as.numeric(paste0(tok[2], ".", tok[3])); sec <- 0   # D M.mmm
	      }
	      if (m >= 60 || sec >= 60) return(NA_real_)
	      v <- num[1] + m/60 + sec/3600
	    } else if (n == 4) {                                        # D M S.s
	      sec <- as.numeric(paste0(tok[3], ".", tok[4]))
	      if (num[2] >= 60 || sec >= 60) return(NA_real_)
	      v <- num[1] + num[2]/60 + sec/3600
	    } else return(NA_real_)
	    v
	  }, USE.NAMES = FALSE)
	}

	cc <- c(DR = "Democratic Republic of the Congo", GH = "Ghana", KE = "Kenya", MW = "Malawi",
	        MO = "Mozambique", NI = "Nigeria", RW = "Rwanda", ZI = "Zimbabwe")

	d19 <- data.frame(
	  hhid = as.character(r19$farm_id),
	  country = unname(cc[substr(r19$farm_id, 1, 2)]),
	  location = r19$location,
	  action = tolower(trimws(gsub("\\s+", " ", r19$action_side))),   # temporary, used for admin levels
	  elevation = r19$homestead_coord_altitude,
	  latitude = parse_coord(r19$homestead_coord_northing),
	  longitude = parse_coord(r19$homestead_coord_easting)
	)

	d19$elevation <- {
	  x <- trimws(as.character(d19$elevation))
	  is_ft <- grepl("ft$", x, ignore.case = TRUE)
	  m <- regexpr("[0-9]+(\\.[0-9]+)?", x)
	  num <- rep(NA_real_, length(x))
	  num[m > 0] <- as.numeric(regmatches(x, m))
	  num[is_ft] <- num[is_ft] * 0.3048
	  num
	}
	i <- d19$country == "Zimbabwe" & !is.na(d19$elevation) & d19$elevation > 2600   # Zimbabwe max ~2590 m; these are feet
	d19$elevation[i] <- d19$elevation[i] * 0.3048
	
	south <- d19$country %in% c("Democratic Republic of the Congo", "Mozambique", "Rwanda", "Zimbabwe", "Malawi")
	d19$latitude[south] <- -d19$latitude[south]
	d19$longitude[d19$country == "Ghana"] <- -d19$longitude[d19$country == "Ghana"]
	
	#set to NA values outside the country bounding box (unrecoverable typos)
	bb <- data.frame(country = cc,
	                 xmin = c(12, -3.3, 33.9, 32.6, 30.2, 2.6, 28.8, 25.2), xmax = c(31.4, 1.2, 41.9, 35.9, 41, 14.7, 30.9, 33.1),
	                 ymin = c(-13.5, 4.5, -4.7, -17.2, -26.9, 4.2, -2.9, -22.5), ymax = c(5.4, 11.2, 5.1, -9.3, -10.4, 13.9, -1, -15.6))
	i <- match(d19$country, bb$country)
	out <- !(d19$longitude >= bb$xmin[i] & d19$longitude <= bb$xmax[i] & d19$latitude >= bb$ymin[i] & d19$latitude <= bb$ymax[i])
	out[is.na(out)] <- TRUE
	d19$latitude[out] <- d19$longitude[out] <- NA
	d19$geo_from_source <- !is.na(d19$latitude)
	
	#cleaning spelling variants in location names
	x <- tolower(trimws(gsub("\\s+", " ", d19$location)))
	x <- gsub("\\s*/\\s*", "/", x)                            # "Buhene / buhene" -> "buhene/buhene"
	x <- gsub("\\s*,\\s*", "/", x)                            # "Kako, Cegera" -> "kako/cegera"
	x[x == ""] <- NA
	ng <- d19$country == "Nigeria" & grepl("\\.", x)
	ward <- ifelse(ng, trimws(sub("\\..*$", "", x)), NA)      # Nigeria: "ward. village"
	
	fix <- c(
	  #Kenya
	  "wamuluma/mbaya" = "wamuluma/mbaya",
	  #DR Congo
	  "buhene/buhene" = "buhene", "buhene/walungu" = "walungu/buhene",
	  "mulamba/ndala" = "mulamba/ndola", "ndala" = "ndola", "ndolo" = "ndola",
	  "kabiganda" = "kabinganda", "kaviganda" = "kabinganda", "kabinganda/kabinganda" = "kabinganda",
	  "nyangezi/kabiganda" = "nyangezi/kabinganda", "nyagezi/kabiganda" = "nyangezi/kabinganda", "nyangezi/kaviganda" = "nyangezi/kabinganda",
	  "konge" = "konge 1", "kinge" = "konge 1", "konge 1er/mudaka" = "konge 1/mudaka", "mudaka/konde 1" = "konge 1/mudaka",
	  "bulonge i" = "bulonge 1", "bulonge/bulonge 1" = "bulonge 1", "mulamba/bulonge" = "walungu/bulonge",
	  "buhehe/buhehe" = "buhehe", "buhehe/buruma" = "buhehe/buhuma", "buhehe kabare" = "buhehe", "buhehe kabama" = "buhehe",
	  "kako/cegera" = "cegera/kako", "cigera/kako" = "cegera/kako",
	  "canya 1 er" = "canya 1er", "canya 1 er/bushwira" = "canya 1er/bushwira",
	  "kasheke/kahumbiro" = "kasheke/kabumbiro", "kasheke/karumbiro" = "kasheke/kabumbiro", "kasheke/kabambiro" = "kasheke/kabumbiro",
	  "kasheke/kavumbiro" = "kasheke/kabumbiro", "kabambiro" = "kabumbiro", "kabumbiro/kacheke" = "kasheke/kabumbiro",
	  "chigazi" = "cigazi", "chigazi/kacheke" = "kasheke/cigazi",
	  "mwendo ibona" = "mwendo/ibona", "ibona/mwendo" = "mwendo/ibona",
	  "cibanda/budara" = "cibanda/budaha", "madaka/cibanda budaha" = "cibanda/budaha", "madaka/cibanda" = "cibanda/madaka",
	  "chibanda" = "cibanda", "changombe/chibanda" = "cibanda/cagombe", "changombo/chibanda" = "cibanda/cagombe",
	  "changombe/chiranda" = "cibanda/cagombe", "changombe" = "cagombe", "cangombe" = "cagombe",
	  "ibamba/walungu/ikoma" = "ibamba/ikoma", "kajabu/ibamba" = "ibamba/kajabu",
	  #Rwanda
	  "kidehero" = "kadehero", "kadehe" = "kadehero", "gafunzo" = "nyagafunzo", "butimba2" = "butimba 2",
	  #Ghana
	  "manyaro" = "manyoro", "maryoro" = "manyoro", "mayaro" = "manyoro", "naa" = "naaga",
	  "tanima" = "tanina", "tamina" = "tanina", "tanani" = "tanina", "tanigna" = "tanina",
	  "tibane" = "tibani", "tibaru" = "tibani", "zambogo" = "zambogu", "goothi" = "goohi",
	  "tilli" = "tillizongo", "tilli zongo" = "tillizongo", "bawio" = "bawiu", "bawiwo" = "bawiu", "gaani" = "gaane",
	  "nyagemia" = "nayagnia", "nyagaroa" = "nayagnia",
	  "apoatoabogo" = "apotoabogo", "apotdabago" = "apotoabogo", "apadabogo" = "apotoabogo", "apotoadabogo" = "apotoabogo",
	  "kpaghlagi" = "kpaglaghi", "dafiama" = "daffiama", "dafiamah" = "daffiama",
	  "nabujoku" = "nabujako", "nabujoka" = "nabujako", "andonye manu" = "andonyemanu",
	  "dulzugu" = "dulizugu", "dolzugu" = "dulizugu", "wogandoo" = "wogando", "ugaadu" = "ugaado",
	  "tarikpali" = "tarikpaa", "napirisi" = "naprisi", "duluu kukuo" = "dalun kukuo", "jaudori kukuo" = "janjori kukuo",
	  "tonjina" = "tonginga", "tonjing" = "tonginga",
	  #Malawi
	  "m'memo" = "mmemo", "mtema2" = "mtema 2", "mtama 2" = "mtema 2", "bwalo ii" = "bwalo 2",
	  "mtupila" = "ntupila", "mtupira" = "ntupila",
	  "chikhwiri" = "chinkhwiri", "chinkhwili" = "chinkhwiri", "chinkhwila" = "chinkhwiri",
	  "chiwunjicha" = "chiunjiza", "chiunjidza" = "chiunjiza", "nkwali" = "nkhwali", "makwangala" = "makwangwala",
	  "mwenda phazo" = "mwendaphazo", "thengoliiweta" = "thengoliweta",
	  #Zimbabwe
	  "mutohwa" = "mutowa", "mataranyyika" = "mataranyika", "mataranyik" = "mataranyika",
	  "zinudza" = "zunidza", "zinhudza" = "zunidza", "tesekese" = "tsekese", "katsekesa" = "tsekese", "katsekese" = "tsekese",
	  #Nigeria
	  "bunkure. un/bunkure" = "bunkure. u/bunkure", "bunkure. bunkure u/tuta" = "bunkure. u/tuta", "bunkure. lautaye bunkura" = "bunkure. lautaye bunkure",
	  "busaye. busaya yamma" = "busaye. busaye yamma", "busaye. busaye yama village" = "busaye. busaye yamma",
	  "kogar kaza. kafar kaza" = "kogar kaza", "kogar kaza. kofar kaza" = "kogar kaza",
	  "karefa. karefe" = "karefa", "karefa. kafere" = "karefa",
	  "fadan yaya. fandan yaya" = "fadan yaya", "fadan yaya. fadanyaya" = "fadan yaya", "fadan yaya. fan danyaya" = "fadan yaya",
	  "sidire. sidere" = "sidire", "gwanairi. gwaneri" = "gwanairi",
	  "zangon-aya. zangon aya" = "zangon-aya", "zangon-aya. zangpm-aya" = "zangon-aya", "zangon-aya. zangpn-aya" = "zangon-aya",
	  "zangon-aya. zongan-aya" = "zangon-aya",
	  #Mozambique
	  "rotunda sede" = "rotanda sede", "rotanta sede" = "rotanda sede", "rotanda-sede" = "rotanda sede",
	  "maunhinga" = "munhinga", "ruace" = "ruasse", "magigi" = "magige",
	  "congernge" = "congerenge", "gongerenge" = "congerenge", "muitas" = "muita", "leulele" = "luelele"
	)
	i <- x %in% names(fix)
	x[i] <- fix[x[i]]
	
	#Nigeria: keep the village part; ward goes to adm3
	ng <- d19$country == "Nigeria" & grepl("\\.", x)
	suf <- trimws(sub("^[^.]*\\.", "", x[ng]))
	x[ng] <- ifelse(suf == "", trimws(sub("\\..*$", "", x[ng])), suf)
	d19$location <- x
	
	#assigning admin levels
	d19$adm1 <- d19$adm2 <- d19$adm3 <- d19$adm4 <- NA
	a <- d19$action
	#Kenya: county / sub-county / ward (the ward is also the first part of "ward/village" in row data)
	ke <- d19$country == "Kenya"
	kmap <- rbind(
	  c("bondo|north sakwa", "Siaya", "Bondo", NA),
	  c("rarieda", "Siaya", "Rarieda", NA),
	  c("kisumu west", "Kisumu", "Seme", NA),
	  c("south ge", "Siaya", "Gem", NA),
	  c("east kanyamkago", "Migori", "Uriri", "East Kanyamkago"),
	  c("central kanyamkago", "Migori", "Uriri", "Central Kanyamkago"),
	  c("wamuluma|mudete|masigolo", "Vihiga", NA, NA))
	for (k in 1:nrow(kmap)) {
	  i <- ke & grepl(kmap[k, 1], a)
	  d19$adm1[i] <- kmap[k, 2]; d19$adm2[i] <- kmap[k, 3]; d19$adm3[i] <- kmap[k, 4]
	}
	i <- ke & grepl("^(south gem|north sakwa|east asembo|south central seme)/", d19$location)
	d19$adm3[i] <- sub("/.*", "", d19$location[i])
	d19$location[i] <- sub(".*/", "", d19$location[i])
	
	#DRC
	dr <- d19$country == "Democratic Republic of the Congo"
	d19$adm1[dr] <- "South Kivu"
	grp <- c("nduba|ndumba" = "Nduba", "mulamba" = "Mulamba", "ikoma" = "Ikoma", "nya?n?gezi" = "Nyangezi",
	         "mushinga" = "Mushinga", "karhongo" = "Karhongo", "bugore|bughore" = "Bugorhe", "mudaka" = "Mudaka",
	         "mumosho" = "Mumosho", "bushwira" = "Bushwira", "katana" = "Irhambi-Katana",
	         "[mbp]inga sud" = "Mbinga-Sud", "[mbp]inga nord" = "Mbinga-Nord")
	terr <- c("Walungu" = "Mulamba|Nduba|Ikoma|Nyangezi|Mushinga|Karhongo", 
	          "Kabare" = "Bugorhe|Mudaka|Mumosho|Bushwira|Irhambi-Katana", "Kalehe" = "Mbinga-Sud|Mbinga-Nord")
	for (k in names(grp)) {
	  
	  parts <- strsplit(ifelse(dr & !is.na(d19$location), d19$location, ""), "/")
	  hit <- vapply(parts, function(p) any(grepl(paste0("^(", k, ")$"), p)), logical(1))
	  i <- dr & hit & is.na(d19$adm4)
	  d19$adm4[i] <- grp[k]
	  d19$location[i] <- vapply(parts[i], function(p) {q <- p[!grepl(paste0("^(", k, ")$"), p)]; paste(if (length(q)) q else p, collapse = "/")}, character(1))
	}
	for (k in names(grp)) {
	  i <- dr & is.na(d19$adm4) & grepl(k, a)
	  d19$adm4[i] <- grp[k]
	}
	d19$adm2[dr & grepl("walung", a)] <- "Walungu"
	d19$adm2[dr & grepl("kabare", a)] <- "Kabare"
	d19$adm2[dr & grepl("kalehe|kasheke", a)] <- "Kalehe"
	for (k in names(terr)) d19$adm2[dr & is.na(d19$adm2) & grepl(terr[k], d19$adm4)] <- k
	i <- dr & grepl("^(walungu|kabare)/", d19$location)            # "Walungu/Mwendo" -> territory + village
	d19$adm2[i] <- tools::toTitleCase(sub("/.*", "", d19$location[i]))
	d19$location[i] <- sub("^[^/]*/", "", d19$location[i])
	
	for (k in names(terr)) d19$adm2[dr & grepl(terr[k], d19$adm4)] <- k
	d19$adm2[dr & grepl("kasheke", d19$location)] <- "Kalehe"
	d19$adm4[dr & d19$adm2 == "Kalehe" & !grepl("Mbinga", d19$adm4)] <- NA
	
	#Ghana
	gh <- d19$country == "Ghana"
	gmap <- rbind(
	  c("bawk", "Upper East", "Bawku West"),
	  c("k/n/e|na[ns]+ena nankana|nankana", "Upper East", "Kassena Nankana East"),
	  c("chereponi", "North East", "Chereponi"),
	  c("sa[vr]e?lugu|savlugu|naprisi", "Northern", "Savelugu-Nanton"),
	  c("tolon", "Northern", "Tolon-Kumbungu"),
	  c("nado[wl]", "Upper West", "Nadowli"),
	  c("wa east", "Upper West", "Wa East"))
	for (k in 1:nrow(gmap)) {
	  i <- gh & grepl(gmap[k, 1], a)
	  d19$adm1[i] <- gmap[k, 2]; d19$adm2[i] <- gmap[k, 3]
	}
	
	#Malawi
	mw <- d19$country == "Malawi"
	d19$adm1[mw] <- "Central"
	d19$adm2[mw & grepl("dowa", a)] <- "Dowa"
	d19$adm2[mw & grepl("lilongwe", a)] <- "Lilongwe"
	d19$adm2[mw & grepl("ntch|mmemo", a)] <- "Ntcheu"
	d19$adm2[mw & grepl("salima", a)] <- "Salima"
	
	#Mozambique
	mz <- d19$country == "Mozambique"
	d19$adm1[mz & grepl("gur", a)] <- "Zambezia"; d19$adm2[mz & grepl("gur", a)] <- "Gurue"
	d19$adm1[mz & grepl("m,?andi", a)] <- "Niassa"; d19$adm2[mz & grepl("m,?andi", a)] <- "Mandimba"
	d19$adm1[mz & grepl("sussundenga|manica", a)] <- "Manica"; d19$adm2[mz & grepl("sussundenga|manica", a)] <- "Sussundenga"
	
	#Nigeria
	nga <- d19$country == "Nigeria"
	lga <- c("bunkure" = "Bunkure", "dawakin kudu" = "Dawakin Kudu", "garko" = "Garko", "tudun wada" = "Tudun Wada",
	         "igabi" = "Igabi", "giwa" = "Giwa", "kachia" = "Kachia", "zon?gon? kataf" = "Zangon Kataf")
	for (k in names(lga)) d19$adm2[nga & grepl(paste0("^", k), a)] <- lga[k]
	d19$adm1[nga & d19$adm2 %in% c("Bunkure", "Dawakin Kudu", "Garko", "Tudun Wada")] <- "Kano"
	d19$adm1[nga & d19$adm2 %in% c("Igabi", "Giwa", "Kachia", "Zangon Kataf")] <- "Kaduna"
	d19$adm3[nga] <- ward[nga]
	d19$adm3[nga & d19$location == "gumel"] <- "gumel"     # Gumel is a ward of Kachia
	
	#Rwanda
	rw <- d19$country == "Rwanda"
	rmap <- rbind(
	  c("cyabingo", "Northern", "Gakenke", "Cyabingo"),
	  c("nemba|neamba|muramba", "Northern", "Gakenke", "Nemba"),  # 'muramba' farms share Nemba's GPS
	  c("k[i]?noni", "Northern", "Burera", "Kinoni"),
	  c("burera", "Northern", "Burera", NA),
	  c("mus[a]?m[b]?ir", "Southern", "Kamonyi", "Musambira"),
	  c("n[y]+amiyaga", "Southern", "Kamonyi", "Nyamiyaga"),
	  c("kamonyi", "Southern", "Kamonyi", NA),
	  c("musenyi", "Eastern", "Bugesera", "Musenyi"),
	  c("bugesera", "Eastern", "Bugesera", NA),
	  c("rukara", "Eastern", "Kayonza", "Rukara"),
	  c("kayonza", "Eastern", "Kayonza", NA))
	for (k in 1:nrow(rmap)) {
	  i <- rw & grepl(rmap[k, 1], a)
	  d19$adm1[i] <- rmap[k, 2]; d19$adm2[i] <- rmap[k, 3]; d19$adm3[i] <- rmap[k, 4]
	}
	
	#Zimbabwe
	zw <- d19$country == "Zimbabwe"
	blk <- ceiling(as.numeric(sub("ZIM", "", d19$hhid[zw])) / 100)
	d19$adm2[zw] <- c("Guruve", "Makoni", "Mhondoro-Ngezi", "Mudzi")[blk]
	d19$adm1[zw] <- c("Mashonaland Central", "Manicaland", "Mashonaland West", "Mashonaland East")[blk]
	
	#Ghana
	d19$adm2[gh & d19$location %in% c("azupupunga", "goase", "sofo abdulai")] <- "Bawku West"
	d19$adm2[gh & d19$location %in% c("gaane", "pungu bawiwo")] <- "Kassena Nankana East"
	d19$adm1[gh & d19$adm2 %in% c("Bawku West", "Kassena Nankana East")] <- "Upper East"
	d19$adm3[rw & d19$location %in% "rukara"] <- "Rukara"
	
	#admin levels per location
	#in DRC and Ghana, where the action site is often inconsistent, all farms in a location take the most common value
	key <- paste(d19$country, d19$location)
	for (v in c("adm2", "adm4", "adm1", "adm3")) {
	  md <- ave(d19[[v]], key, FUN = function(z) {t <- table(z); if (length(t)) names(t)[which.max(t)] else NA})
	  i <- !is.na(d19$location) & !is.na(md) & (is.na(d19[[v]]) | d19$country %in% c("Democratic Republic of the Congo", "Ghana"))
	  d19[[v]][i] <- md[i]
	}
	d19$adm3[dr] <- c("Walungu" = "Ngweshe", "Kabare" = "Kabare", "Kalehe" = "Buhavu")[d19$adm2[dr]]
	ok <- mapply(function(t, g) is.na(g) || is.na(t) || grepl(terr[t], g), d19$adm2, d19$adm4)
	d19$adm4[dr & !ok] <- NA     # groupement not in that territory (e.g. "Walungu/Mudaka" = Madaka village)
	
	#missing coordinates
	#median of the other farms' GPS in the same location (Nigeria: else in the same ward)
	fill_median <- function(key, ok) {
	  mlat <- ave(d19$latitude, key, FUN = function(v) if (all(is.na(v))) NA else median(v, na.rm = TRUE))
	  mlon <- ave(d19$longitude, key, FUN = function(v) if (all(is.na(v))) NA else median(v, na.rm = TRUE))
	  i <- is.na(d19$latitude) & !is.na(mlat) & ok
	  d19$latitude[i] <<- mlat[i]
	  d19$longitude[i] <<- mlon[i]
	}
	fill_median(paste(d19$country, d19$adm2, d19$location), !is.na(d19$location))
	fill_median(paste(d19$country, d19$adm2, d19$adm3), d19$country == "Nigeria" & !is.na(d19$adm3))
	
	vil <- as.data.frame(rbind(
	  c("Kenya", "ogero", 0.00583, 34.48639),  # https://www.geonames.org/182496
	  c("Kenya", "nyabenge", -0.0571, 34.36183),  # https://www.geonames.org/11784447
	  c("Kenya", "rombe", -0.94652, 34.48553),  # https://www.geonames.org/11784587
	  c("Ghana", "daffiama", 10.42135, -2.55967),  # https://www.geonames.org/2302070
	  c("Ghana", "kpalsako", 10.93605, -0.02011),  # https://www.geonames.org/2299245
	  c("Ghana", "manyoro-sakunia", 10.97931, -0.99803),  # https://www.geonames.org/2298158
	  c("Ghana", "nabujako", 10.1864, 0.24835),  # https://www.geonames.org/2297763
	  c("Malawi", "buno", -13.62191, 33.57754),  # https://www.geonames.org/12185443
	  c("Malawi", "chinkhwiri", -13.37733, 33.74224),  # https://www.geonames.org/930748
	  c("Malawi", "chiunjiza", -13.49741, 34.29783),  # https://www.geonames.org/930388
	  c("Malawi", "gumbi", -14.98632, 34.87115),  # https://www.geonames.org/929737
	  c("Malawi", "gwaza", -14.87849, 34.81139),  # https://www.geonames.org/929717
	  c("Malawi", "kambwiri", -13.79547, 34.40808),  # https://www.geonames.org/929113
	  c("Malawi", "makwangwala", -14.8, 34.76667),  # https://www.geonames.org/927427
	  c("Malawi", "mmemo", -14.76667, 34.76667),  # https://www.geonames.org/926352
	  c("Malawi", "mtema", -13.81667, 33.66667),  # https://www.geonames.org/925918
	  c("Malawi", "mtema 2", -13.81667, 33.66667),  # https://www.geonames.org/925918
	  c("Nigeria", "sarina", 11.58438, 8.92365),  # https://www.geonames.org/2323646
	  c("Nigeria", "gumel", 9.85023, 7.97466),  # https://www.geonames.org/2340092
	  c("Zimbabwe", "nyamweda", -18.15543, 30.71411),  # https://www.geonames.org/7405288
	  c("Zimbabwe", "zunidza", -18.7, 32.32263)   # https://www.geonames.org/878577
	))
	i <- match(paste(d19$country, d19$location), paste(vil[, 1], vil[, 2]))
	j <- is.na(d19$latitude) & !is.na(i)
	d19$latitude[j] <- as.numeric(vil[i[j], 3])
	d19$longitude[j] <- as.numeric(vil[i[j], 4])
	d19[d19$hhid == "MW293", c("latitude", "longitude")] <- list(-14.76667, 34.76667)   # blank location, action site Mmemo; https://www.geonames.org/926352
	
	adm <- as.data.frame(rbind(
	  c("Kenya", "adm4", "mudete", 0.1, 34.75, 5000),                              # Gwaranda (action site Mudete); https://www.geonames.org/186026
	  c("Kenya", "adm3", "south gem", -0.01667, 34.48333, 10000),                  # https://www.geonames.org/179870
	  c("Kenya", "adm3", "north sakwa", -0.11667, 34.25, 10000),                   # https://www.geonames.org/180819
	  c("Kenya", "adm3", "east asembo", -0.13333, 34.36667, 10000),                # https://www.geonames.org/200827
	  c("Kenya", "adm3", "south central seme", -0.08333, 34.51667, 10000),         # https://www.geonames.org/180591
	  c("Kenya", "adm3", "East Kanyamkago", -0.91667, 34.43333, 10000),            # https://www.geonames.org/194304
	  c("Kenya", "adm3", "Central Kanyamkago", -0.91667, 34.43333, 10000),         # https://www.geonames.org/194304
	  c("Kenya", "adm1", "Vihiga", 0.072, 34.712, 20000),                          # https://www.geonames.org/7667638
	  c("Ghana", "adm2", "Bawku West", 10.91667, -0.51667, 20000),                 # https://www.geonames.org/7647390
	  c("Ghana", "adm2", "Chereponi", 10.13417, 0.28806, 20000),                   # https://www.geonames.org/7647639
	  c("Ghana", "adm2", "Savelugu-Nanton", 9.62472, -0.82778, 20000),             # https://www.geonames.org/7649029
	  c("Ghana", "adm2", "Tolon-Kumbungu", 9.54692, -0.94753, 20000),              # https://www.geonames.org/13609077
	  c("Ghana", "adm2", "Wa East", 9.92933, -1.86848, 30000),                     # https://www.geonames.org/7647181
	  c("Ghana", "adm2", "Nadowli", 10.28835, -2.60889, 20000),                    # https://www.geonames.org/7647177
	  c("Malawi", "adm2", "Dowa", -13.60098, 33.82378, 30000),                     # https://www.geonames.org/929975
	  c("Malawi", "adm2", "Lilongwe", -14.01962, 33.68407, 30000),                 # https://www.geonames.org/927964
	  c("Malawi", "adm2", "Ntcheu", -14.75, 34.75, 30000),                         # https://www.geonames.org/925072
	  c("Malawi", "adm2", "Salima", -13.71959, 34.40184, 30000),                   # https://www.geonames.org/924053
	  c("Nigeria", "adm3", "garko", 11.65022, 8.80782, 5000),                      # https://www.geonames.org/9410679
	  c("Nigeria", "adm3", "karefa", 11.35295, 8.44254, 5000),                     # https://www.geonames.org/9410894
	  c("Nigeria", "adm3", "shuwaki", 11.3148, 8.38277, 5000),                     # https://www.geonames.org/9412504
	  c("Nigeria", "adm3", "zangon-aya", 10.9154, 7.66376, 5000),                  # https://www.geonames.org/2317816
	  c("Nigeria", "adm2", "Garko", 11.57286, 8.83524, 15000),                     # https://www.geonames.org/8633724
	  c("Nigeria", "adm2", "Tudun Wada", 11.28272, 8.59928, 20000),                # https://www.geonames.org/8633726
	  c("Nigeria", "adm2", "Zangon Kataf", 9.841, 8.25491, 20000),                 # https://www.geonames.org/8634540
	  c("Nigeria", "adm2", "Giwa", 11.12077, 7.40565, 30000),                      # https://www.geonames.org/7932490
	  c("Zimbabwe", "adm2", "Guruve", -16.7371, 30.68406, 20000),                  # Guruve Communal Land; https://www.geonames.org/7324374
	  c("Zimbabwe", "adm2", "Makoni", -18.3355, 32.1465, 30000),                   # https://www.geonames.org/887718
	  c("Zimbabwe", "adm2", "Mhondoro-Ngezi", -18.28148, 30.59574, 20000)          # Mondoro Communal Land; https://www.geonames.org/885924
	))
	
	names(adm) <- c("country", "level", "name", "lat", "lon", "unc")
	d19$geo_uncertainty <- NA
	for (lv in c("adm4", "adm3", "adm2", "adm1")) {
	  a <- adm[adm$level == lv, ]
	  k <- if (lv == "adm4") ifelse(d19$action == "mudete", "mudete", NA) else tolower(d19[[lv]])
	  i <- match(paste(d19$country, k), paste(a$country, tolower(a$name)))
	  j <- is.na(d19$latitude) & !is.na(i)
	  d19$latitude[j] <- as.numeric(a$lat[i[j]])
	  d19$longitude[j] <- as.numeric(a$lon[i[j]])
	  d19$geo_uncertainty[j] <- as.numeric(a$unc[i[j]])
	}
	d19$action <- NULL
	d19 <- d19[!duplicated(d19$hhid), ]

	# Assemble crop-level table by merging legume (g2, g3, h4) and major crop (g4, g5, single-crop f) modules on (hhid, crop)
	dc <- merge(d13, d14, by = c("hhid", "crop"), all = TRUE)
	dc <- merge(dc, d15, by = c("hhid", "crop"), all = TRUE)
	dc <- merge(dc, d16, by = c("hhid", "crop"), all = TRUE)
	dc <- merge(dc, d17, by = c("hhid", "crop"), all = TRUE)
	dc <- merge(dc, d12_1c, by = c("hhid", "crop"), all.x = TRUE)

	dc$field_size <- ifelse(!is.na(dc$leg_area), dc$leg_area, dc$fl_crop_area)
	prod_kg <- ifelse(!is.na(dc$leg_prod_kg), dc$leg_prod_kg, dc$maj_prod_kg)
	sold_kg <- ifelse(!is.na(dc$leg_sold_kg), dc$leg_sold_kg, dc$maj_sold_kg)
	ok_a <- !is.na(dc$field_size) & dc$field_size > 0
	dc$yield <- ifelse(ok_a & !is.na(prod_kg), prod_kg / dc$field_size, NA_real_)
	dc$crop_amount_sold <- sold_kg
	dc$yield_marketable <- ifelse(ok_a & !is.na(sold_kg), sold_kg / dc$field_size, NA_real_)
	dc$fertilizer_amount <- ifelse(ok_a & !is.na(dc$fert_kg), dc$fert_kg / dc$field_size, NA_real_)
	dc$OM_amount <- ifelse(ok_a & !is.na(dc$om_kg), dc$om_kg / dc$field_size, NA_real_)

	dc$fertilizer_type <- apply(dc[, c("fertilizer_type_g2", "fertilizer_type_g4")], 1, paste_uniq)
	dc$OM_type <- apply(dc[, c("OM_type_g2", "OM_type_g4")], 1, paste_uniq)
	dc$leg_area <- dc$fl_crop_area <- dc$leg_prod_kg <- dc$maj_prod_kg <- dc$leg_sold_kg <- dc$maj_sold_kg <- NULL
	dc$fert_kg <- dc$om_kg <- dc$fertilizer_type_g2 <- dc$fertilizer_type_g4 <- dc$OM_type_g2 <- dc$OM_type_g4 <- NULL

	# Merge household-level tables onto crop records (keeping all households in location.csv)
	d <- merge(dc, d19, by = "hhid", all = TRUE)
	d <- merge(d, d0, by = "hhid", all.x = TRUE)
	d <- merge(d, d1, by = "hhid", all.x = TRUE)
	d <- merge(d, d2, by = "hhid", all.x = TRUE)
	d <- merge(d, d3, by = "hhid", all.x = TRUE)
	d <- merge(d, d8, by = "hhid", all.x = TRUE)
	d <- merge(d, d9, by = "hhid", all.x = TRUE)
	d <- merge(d, d10, by = "hhid", all.x = TRUE)
	d <- merge(d, d12_hh, by = "hhid", all.x = TRUE)
	d <- merge(d, d18, by = "hhid", all.x = TRUE)

	# Extract herbicide, fungicide, and insecticide active ingredients from original raw pesticide strings
	pr <- tolower(trimws(as.character(d$pest_raw)))
	pr[pr %in% c("", "-88", "0", "1", "2", "3", "4", "5", "6", "7", "8", "18", "22", "45")] <- NA_character_

	hb <- rep(NA_character_, length(pr))
	hb[grepl("atraz|afrazine|adrazone|atrazil|atrazin|atrazone|attrazine|attazine|atrizine", pr)] <- "atrazine"
	hb[grepl("gramaz|gramoz|grammaz|gramazoe|gramazone|gramozone|paraquat|paraforce|para-force|para force|para fprce|dara force", pr)] <- "paraquat dichloride"
	hb[grepl("round-up|sarosate", pr)] <- "glyphosate"
	hb[grepl("butach|butaforce|buta force|butta force|butter force|butoforce", pr)] <- "butachlor"
	d$herbicide_product <- hb

	fg <- rep(NA_character_, length(pr))
	fg[grepl("dithane|dithan|dithone|dethan|dethane|distane", pr)] <- "mancozeb"
	fg[grepl("ridomil|ridonul|ridanie|rhidanie|rhidonue|lidomil", pr)] <- "metalaxyl"
	fg[grepl("benlate|benbte|bentale", pr)] <- "benomyl"
	fg[grepl("copper|cooper", pr)] <- "copper"
	d$fungicide_product <- fg

	ins <- pr
	ins[ins %in% c("n o", "nn", "nlo", "nol", "non", "no")] <- "none"
	ins[ins %in% c("yes", "name unknown")] <- "unknown"
	ins[!is.na(hb) | !is.na(fg) | grepl("weed|herbicide|habicide|harbicide|selective weedicide|stamp|stump|condem|kondem|kombat|caliherb|shavit|mildrex", ins)] <- NA_character_
	ins[grepl("cipenetrin|cipetrin|cyper|cymetherine|dymetherine|sipmethlane|lipcord|lipicod|cypamethin lipcod", ins)] <- "cypermethrin"
	ins[ins == "ddt"] <- "DDT"
	ins[grepl("diptex", ins)] <- "trichlorfon"
	ins[grepl("^seven$|carbaryl|cabaryl|cabary|caborly", ins)] <- "carbaryl"
	ins[grepl("sumicombi", ins)] <- "fenvalerate"
	ins[grepl("deltamet", ins)] <- "deltamethrin"
	ins[grepl("dimothaete|^roga$|^roger$", ins)] <- "dimethoate"
	ins[grepl("durbuban", ins)] <- "chlorpyrifos"
	ins[grepl("thiodan|tioda|tiode|theodan", ins)] <- "endosulfan"
	ins[grepl("methodidate", ins)] <- "methidathion"
	ins[grepl("lannet", ins)] <- "methomyl"
	ins[grepl("^karate$", ins)] <- "lambda-cyhalothrin"
	valid_ins <- c("carbaryl", "cypermethrin", "DDT", "trichlorfon", "fenvalerate", "dimethoate",
		"deltamethrin", "chlorpyrifos", "endosulfan", "methidathion", "methomyl", "lambda-cyhalothrin", "none", "unknown")
	ins[!is.na(ins) & !(ins %in% valid_ins)] <- "unknown"
	d$insecticide_product <- ins
	d$pest_raw <- NULL

	# Standardize fertilizer_type (extracting misentered organic manures into OM_type first)
	ft <- tolower(trimws(as.character(d$fertilizer_type)))
	ft[ft %in% c("", "-88", "-9999", "`", "0", "n0", "nio", "nn", "no", "noi", "yes", "inknown",
		"-88;-88;-88", "-9999;-9999", "-9999;-9999;-9999", "0;0;0", "n0;no;no", "no;n0;n0",
		"no;nn;no", "no;no", "no;no;nio", "no;no;noi", "no;no;no", "no;yes;no", "yes;no;no")] <- NA_character_

	om_in_ft <- grepl("animal manure|cattle manure|cow dung|goat manure|farm yard manure|manure|composte|composite manure|poultry drop|organic|oganic manual|animal farming", ft)
	d$OM_type[om_in_ft & is.na(d$OM_type)] <- "farmyard manure"
	ft[om_in_ft & !grepl("ssp", ft)] <- NA_character_
	ft[grepl("ssp;goat manure|ssp;oganic manual", ft)] <- "SSP"

	ft <- sapply(ft, function(s) {
		if (is.na(s)) return(NA_character_)
		toks <- trimws(unlist(strsplit(s, ";")))
		toks <- toks[!toks %in% c("", "0", "-88", "-9999", "no", "n0", "nn", "nio", "noi", "yes", "rhizatex", "cypermethyline", "manure")]
		if (length(toks) == 0) return(NA_character_)
		out <- sapply(toks, function(t) {
			if (grepl("urea|uera|^u$", t)) return("urea")
			if (grepl("sulphate of ammonia|sulphate of amonia", t)) return("DAS")
			if (grepl("^an$|ammonium nitrate|ammonia", t)) return("AN")
			if (grepl("chitowe|23:21|32:21:0\\+4s|nps", t)) return("NPS")
			if (grepl("^can$", t)) return("CAN")
			if (grepl("^dap$|dap -|dap,|d p a", t)) return("DAP")
			if (grepl("^map$", t)) return("MAP")
			if (grepl("npk|n\\.p\\.k|npl|15-15-15|15 15 15|17-17-17|17\\.17\\.17|23\\+21|n p k", t)) return("NPK")
			if (grepl("^ssp$|^spp$|^sss$|s\\.s\\.p|^super$", t)) return("SSP")
			if (grepl("^tsp$|^t/s$", t)) return("TSP")
			if (grepl("^gypsum$", t)) return("gypsum")
			if (grepl("compound c|d-compound cianate", t)) return("C-compound")
			if (grepl("compound d", t)) return("D-compound")
			if (grepl("compound l", t)) return("L-compound")
			if (grepl("manure|organic", t)) return(NA_character_)
			"unknown"
		}, USE.NAMES = FALSE)
		out <- unique(out[!is.na(out)])
		if (length(out) == 0) NA_character_ else paste(out, collapse = ";")
	}, USE.NAMES = FALSE)
	d$fertilizer_type <- ft

	# Standardize OM_type
	om <- tolower(trimws(as.character(d$OM_type)))
	om[om %in% c("", "-77", "-88", "-9999", "0", "1", "100", "200", "500", "650", "760", "1300",
		"3 wheebarrow", "no", "yes", "-9999;-9999", "-9999;-9999;-9999", ";", "0;0", "0;0;0",
		"1300;0;0", "no;no", "no;no;no", "yes;no;no", "yes mulch;no;no")] <- NA_character_
	om[grepl("cabaryl|gramazoe|grammazoe|kombat|para force|copper dimethylin|drogon|dao|animal feed", om)] <- NA_character_
	om[grepl("compost|composite|composte|dechet|dechets|debris des menanges|bouse et compste", om)] <- "compost"
	om[grepl("cattle dung|catlle dung|cattle manure|cow dung|cowdung|murakwani cowdung", om)] <- "cattle dung"
	om[grepl("chicken manure|fowl droppings|poultry dropping", om)] <- "poultry manure"
	om[grepl("woodland litter|woodlands litter|litter manure|little manure", om)] <- "leaf litter"
	om[grepl("engrais vert|angrais vert|green$|green;0;0|crop residues|fodder|hauls|hault|haults|paillage", om)] <- "foliage"
	om[grepl("manure from toilet", om)] <- "sludge"
	om[grepl("farm.?yard manure|ffarmyard manure|kraal manure|organic manure|livestock manure|fumier$|^farmyard  manure, 300kg$|^manure [0-9]+kg$|^manure,[0-9 ]+kg$|^livestock$|^murakwani$", om)] <- "farmyard manure"
	om[grepl("animal dung|animal manure|dung$|dung manure|bouse|ordure|ordures|pig manure|fumier de porcs|goat manure|goat dung|giat manure|fumier de chevre|guinea pig manure|fumier de cobaye|^dung;manure|^manure;dung$", om)] <- "animal dung"
	om[grepl("ash|cendres|anthill|ant hill|termitaria|termitalia|buntu|farill|lame|local|mineral|maize seed|milled seed", om)] <- "unknown"
	valid_om <- c("compost", "cattle dung", "poultry manure", "leaf litter", "foliage", "sludge", "farmyard manure", "animal dung", "unknown")
	om[!is.na(om) & !(om %in% valid_om)] <- "unknown"
	d$OM_type <- om

	# Assign yield_part by crop
	d$yield_part <- NA_character_
	d$yield_part[d$crop %in% c("common bean", "kidney bean", "runner bean", "faba bean", "cowpea", "pea", "soybean", "bambara groundnut", "pigeon pea", "lentil", "mung bean", "groundnut", "sunflower", "sesame", "coffee", "cocoa")] <- "seed"
	d$yield_part[d$crop %in% c("maize", "sorghum", "millet", "pearl millet", "finger millet", "rice", "wheat")] <- "grain"
	d$yield_part[d$crop %in% c("cassava", "sweetpotato", "carrot", "turnip")] <- "roots"
	d$yield_part[d$crop %in% c("potato", "yam", "taro")] <- "tubers"
	d$yield_part[d$crop %in% c("onion", "garlic")] <- "bulbs"
	d$yield_part[d$crop == "ginger"] <- "rhizome"
	d$yield_part[d$crop %in% c("kale", "amaranth", "cabbage", "lettuce", "forage legume", "forage crop", "napier grass", "tea", "tobacco", "vegetable")] <- "leaves"
	d$yield_part[d$crop %in% c("banana", "tomato", "watermelon", "pineapple", "mango", "eggplant", "pepper", "okra", "pumpkin", "cucumber", "cotton", "fruit")] <- "fruit"
	d$yield_part[d$crop == "sugarcane"] <- "stems"
	d$yield_part[!is.na(d$crop) & is.na(d$yield_part)] <- "none"

	# Trim character columns and clear any remaining empty strings
	char_cols <- sapply(d, is.character)
	d[char_cols] <- lapply(d[char_cols], function(x) {
		x <- trimws(x)
		x[x == ""] <- NA_character_
		x
	})

	d$trial_id <- ifelse(!is.na(d$crop), paste(d$hhid, d$crop, sep = "_"), d$hhid)
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_isfresh <- ifelse(!is.na(d$yield), TRUE, NA)

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}


