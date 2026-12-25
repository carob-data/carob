# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# crop_area: area planted with the crop (ha)

carob_script <- function(path) {

"
Dataset for: Jump-starting Orange-Fleshed Sweetpotato In West Africa Through Diversified Markets

The Jump-starting project had the goal of sustainable and inclusive market-driven approaches for orange-fleshed sweetpotato (OFSP) to increase incomes, and improve health through consumption of vitamin A rich OFSP, especially in women and children. The project started in 2014 and was implemented in 3 West African countries, namely Burkina Faso, Ghana and Nigeria. This baseline survey data is from Ghana and was conducted with the aim of characterizing the households targeted. It specifically focused on, among others; household demographics, asset ownership, nutrition knowledge and dietary diversity, crops produced, knowledge, attitudes and practices and sources of vines
"

issues <- "
	Yield is not given: the harvest per household cannot be derived (see NOT PROCESSED).
	Areas are farmer estimates; half of the sweetpotato areas are exactly 0.5 acre.
	The coordinates of one household in Nayoku were those of Golinga; those of Nayoku are used.
	The harvest year is derived; only the harvest months were asked.
"

notes <- "
	All records are from Ghana. The BF_ (Burkina Faso) in some file names only refers to the report and dictionary.
	'Beans' and 'millet' are taken to be cowpea and pearl millet, as is usual in northern Ghana.
	One record per household and crop produced in 2014. Orange-fleshed and other sweetpotato are separate records.
	Coordinates are those of the community in the data, or of the district if these are missing.
	harvest_date is the first month with a major harvest, else with a minor harvest.
	Sweetpotato prices are converted with the weights of maize bags filled with roots from doi:10.21223/P3/P9TJCO.
	Varieties are the household's current varieties, assigned to orange-fleshed or other sweetpotato by name.
	Fertilizer, manure and intercropping were only asked for sweetpotato in general, not by plot.
	age, sex and education are of the household head.
	hh_size is the number of persons in the two household rosters.
	Livestock numbers are converted to TLU (cattle 0.7, donkeys and horses 0.5, pigs 0.2, sheep and goats 0.1, rabbits 0.02, poultry 0.01).
	The endline (doi:10.21223/P3/77B32X) has other communities and household numbers and cannot be linked.
	NOT PROCESSED
	Sweetpotato, cassava and yam harvests: 'times per day, week or month' x quantity gives impossible yields (up to 4500 t/ha).
	Prices of crops other than maize and sweetpotato: the weight of a bag of these is not known.
	Plant spacing (mixed-up units), planting on ridges or mounds, wages, and pest control practices.
	Vine exchange, storage, diet, nutrition knowledge, food security, assets and housing.
"

	uri <- "doi:10.21223/HISNEE"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP",
		publication = NA,
		project = "Jumpstarting OFSP in West Africa",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 70
	)

	fa <- ff[basename(ff) == "Module A - Household Identication.dta"]
	fb <- ff[basename(ff) == "Module B - Household Roster (Above 5 years).dta"]
	fc <- ff[basename(ff) == "Module C - Household Roster (5 years and Below).dta"]
	fe <- ff[basename(ff) == "Module E - Farmer's Membership to Associations (Main).dta"]
	ff1 <- ff[basename(ff) == "Module F1 - Food Crop Production.dta"]
	ff2 <- ff[basename(ff) == "Module F2 - Cash Crop Production.dta"]
	fg <- ff[basename(ff) == "Module G02 - Crop Sales (Roster).dta"]
	fh <- ff[basename(ff) == "Module H - Road Access.dta"]
	fip <- ff[basename(ff) == "Module I - SP Production (Preamble)-1.dta"]
	fir <- ff[basename(ff) == "Module I - SP Production (Roster).dta"]
	fis <- ff[basename(ff) == "Module I - SP Sales (Roster).dta"]
	fj <- ff[basename(ff) == "Module J - Labour.dta"]
	fl <- ff[basename(ff) == "Module L1 - Seed System (Preamble).dta"]
	fv <- ff[basename(ff) == "Module L4 - Seed System (Postscript).dta"]
	fm <- ff[basename(ff) == "Module M - SP Knowledge & Practices.dta"]
	fs <- ff[basename(ff) == "Module S01 - Livestock Status.dta"]

	# household
	ra <- carobiner::read.dta(fa)
	# members older than 5 years, and younger children
	rb <- carobiner::read.dta(fb)
	rc <- carobiner::read.dta(fc)
	# farmer groups and land
	re <- carobiner::read.dta(fe)
	# food and cash crops produced
	rf1 <- carobiner::read.dta(ff1)
	rf2 <- carobiner::read.dta(ff2)
	# crop sales
	rg <- carobiner::read.dta(fg)
	# market access
	rh <- carobiner::read.dta(fh)
	# root crop production and sales
	rip <- carobiner::read.dta(fip)
	rir <- carobiner::read.dta(fir)
	ris <- carobiner::read.dta(fis)
	rj <- carobiner::read.dta(fj)
	# vine sources and current varieties
	rl <- carobiner::read.dta(fl)
	rv <- carobiner::read.dta(fv)
	# sweetpotato practices
	rm <- carobiner::read.dta(fm)
	# livestock
	rs <- carobiner::read.dta(fs)

	acre <- 0.4046863

### household
	# a05 is unique and is the key in all files. The names of persons are not used
	d1 <- data.frame(
		hhid = as.character(ra$a05),
		country = "Ghana",
		adm1 = carobiner::fix_name(ra$a01, "title"),
		adm2 = carobiner::replace_values(ra$a02, "Garu-Tempani", "Garu-Tempane"),
		location = carobiner::fix_name(ra$a03, "title"),
		interview_date = as.character(as.Date(sprintf("%08d", as.integer(ra$a15)), "%d%m%Y"))
	)

	# longitude and latitude are in a14c and a14e; 999.999 is missing
	# without coordinates: that of the district
	geo <- data.frame(
		location = c("Jegbo", "Dimabi", "Golinga", "Nayoku", "Tampe Zua", "Binduri Central", "Sumbrungu", "Naaga", "Logri", "Voggu-Kushibo", "Damatenga", "Napaadi", "Gaani"),
		longitude = c(-1.061, -1.084, -0.99, -0.799, -0.263, -0.306, -0.929, -1.029, -0.718, -0.95, -0.1806, -0.1806, -1.093),
		latitude = c(9.528, 9.41, 9.355, 10.344, 11.117, 10.969, 10.81, 10.603, 10.834, 9.5667, 10.8542, 10.8542, 10.895),
		geo_from_source = c(rep(TRUE, 9), rep(FALSE, 4)),
		geo_uncertainty = c(rep(5000, 9), rep(20000, 4))
	)
	d1 <- merge(d1, geo, by = "location")

	# all heads have one row; the code for the lowest education is also used for no education
	head <- rb[rb$b3 == "HEAD", ]
	eduyears <- c("PRE SCHOOL" = 0, "P1" = 1, "P2" = 2, "P3" = 3, "P4" = 4, "P5" = 5, "P6" = 6, "JS1" = 7, "JS2" = 8, "JS3" = 9, "Ss1" = 10, "Ss2" = 11, "Ss3" = 12)
	education <- c("PRE SCHOOL" = "none or pre-school", "Ss1" = "secondary", "Ss2" = "secondary", "Ss3" = "secondary")
	education[paste0("P", 1:6)] <- "primary"
	education[paste0("JS", 1:3)] <- "junior secondary"
	education[c("Diploma/NCE", "Higher National Diploma HND/BS", "Masters")] <- "tertiary"
	d2 <- data.frame(
		hhid = as.character(head$a05),
		sex = tolower(head$b2),
		age = 2015 - head$b4,
		education = education[head$b6],
		education_years = eduyears[head$b6]
	)
	d1 <- merge(d1, d2, by = "hhid")
	d1$is_head <- TRUE
	d1$hh_child_5 <- as.integer(table(factor(rc$a05, levels = d1$hhid)))
	d1$hh_size <- as.integer(table(factor(rb$a05, levels = d1$hhid))) + d1$hh_child_5

	de <- data.frame(hhid = as.character(re$a05), cooperative_member = re$e01 == "Yes", farmland_owned = re$e06b * acre)
	transport <- c("Bicycle" = "bicycle", "Bus/small van" = "bus", "Car/truck" = "car", "Motorbike" = "motorcycle", "On foot" = "foot", "Other(specify)" = "motor tricycle", "Ox/donkey Carts" = "animal cart")
	dh <- data.frame(hhid = as.character(rh$a05), market_distance = rh$h02a, market_timeto = rh$h02b, market_transport = transport[rh$h04a])
	dj <- data.frame(hhid = as.character(rj$a05), hired_labour = c("NO" = FALSE, "ONLY HIRED LABOR" = TRUE, "YES, BOTH" = TRUE)[rj$j01])

	tlu <- c("CATTLE" = 0.7, "DONKEY/HORSE" = 0.5, "PIGS" = 0.2, "GOATS" = 0.1, "SHEEP" = 0.1, "RABBITS" = 0.02, "CHICKENS" = 0.01, "DUCKS" = 0.01, "GEESE/TURKEYS" = 0.01, "GUINES FOWLS" = 0.01)
	rs$TLU <- rs$s02 * tlu[rs$s01a]
	ds <- aggregate(TLU ~ a05, rs, sum)
	names(ds)[1] <- "hhid"

	d1 <- merge(d1, de, by = "hhid", all.x = TRUE)
	d1 <- merge(d1, dh, by = "hhid", all.x = TRUE)
	d1 <- merge(d1, dj, by = "hhid", all.x = TRUE)
	d1 <- merge(d1, ds, by = "hhid", all.x = TRUE)

### crops produced
	# "beans" are cowpea in northern Ghana
	crops <- c("Maize" = "maize", "Rice" = "rice", "Sorghum" = "sorghum", "Cassava" = "cassava", "Sweetpotato" = "sweetpotato", "Beans" = "cowpea", "Millet" = "pearl millet",
		"Yam" = "yam", "Irish Potatoes" = "potato", "Bananas/Plantain" = "banana", "Cocoyam" = "taro", "Eggplant" = "eggplant", "Pigieon peas" = "pigeon pea",
		"Tobacco" = "tobacco", "Cotton" = "cotton", "Paprika" = "bell pepper", "Chillies or pepper" = "chili pepper", "Pineapple" = "pineapple", "Sunflower" = "sunflower",
		"Peanut/groundnut" = "groundnut", "Cashew nut" = "cashew", "Mango" = "mango", "Palm Oil" = "oil palm", "Coconut" = "coconut", "Sesame" = "sesame", "Sugar cane" = "sugarcane")
	d3 <- data.frame(hhid = as.character(c(rf1$a05, rf2$a05)), crop = unname(crops[c(rf1$f02a, rf2$f21a)]), type = "")[c(rf1$f03, rf2$f22) == "Yes", ]
	# rows without a crop name are left out; three crops are listed twice
	d3 <- unique(d3[!is.na(d3$crop), ])

### root crops
	# rows without an area are for crops that were not grown
	ha <- c("Acre" = acre, "Hectare" = 1, "Meters Squared" = 0.0001)
	root <- c("CASSAVA" = "cassava", "YAM" = "yam", "OFSP" = "sweetpotato", "OTHER SWEETPOTATO" = "sweetpotato")
	type <- c("CASSAVA" = "", "YAM" = "", "OFSP" = "OFSP", "OTHER SWEETPOTATO" = "other")
	# October to September. The interviews were in June 2015, so June to September is 2014
	hmonths <- c("2014-10", "2014-11", "2014-12", "2015-01", "2015-02", "2015-03", "2015-04", "2015-05", "2014-06", "2014-07", "2014-08", "2014-09")
	h <- as.matrix(rir[, paste0("i10", letters[1:12])])
	first <- apply(h, 1, function(i) c(which(i == "Major Harvest"), which(i == "Minor Harvest"), NA)[1])
	d4 <- data.frame(
		hhid = as.character(rir$a05),
		crop = unname(root[rir$i08]),
		type = unname(type[rir$i08]),
		# 99, 999 (and so on) is missing
		crop_area = ifelse(grepl("^99+$", rir$i15a), NA, rir$i15a) * ha[rir$i15b],
		harvest_date = hmonths[first]
	)
	d4 <- d4[!is.na(d4$crop_area) & d4$crop_area > 0, ]
	# not credible: 0.1 to 1 square meters, and 20 and 25 acres of yam and sweetpotato
	d4$crop_area[d4$crop_area < 0.001 | d4$crop_area > 5] <- NA

	# sweetpotato by type where known
	known <- d4$hhid[d4$crop == "sweetpotato"]
	d3 <- d3[!(d3$crop == "sweetpotato" & d3$hhid %in% known), ]
	d <- merge(d3, d4, by = c("hhid", "crop", "type"), all = TRUE)

### prices. Weight of a maize bag, can or basket filled with sweetpotato roots (GROWING survey, CIP)
	kg <- c("10 KG BAG" = 7.2, "25 KG BAG" = 18.113, "50 KG BAG" = 36.225, "70 KG BAG" = 50.92, "90 KG BAG" = 65.1, "100 KG BAG" = 72.45, "BASKET - 25KG" = 18.113, "BASKET - 50KG" = 36.225)
	i <- ris$i18b %in% c("OFSP", "SWEETPOTATO") & ris$i21a > 0 & ris$i22b > 0
	d5 <- data.frame(
		hhid = as.character(ris$a05),
		crop = "sweetpotato",
		type = ifelse(ris$i18b == "OFSP", "OFSP", "other"),
		crop_amount_sold = ris$i21a * kg[ris$i21b],
		crop_price = ris$i22b / kg[ris$i21b]
	)[i, ]
	# 100 kg of maize
	i <- rg$g04 == "MAIZE" & rg$g08 == "100 Kg Maize Equiv.Bag" & rg$g10 > 0
	d6 <- data.frame(hhid = as.character(rg$a05), crop = "maize", type = "", crop_amount_sold = rg$g07 * 100, crop_price = rg$g10 / 100)[i, ]
	d5 <- rbind(d5, d6)
	d <- merge(d, d5[!is.na(d5$crop_price), ], by = c("hhid", "crop", "type"), all.x = TRUE)
	# errors in the price or the unit, e.g. 2 or 1000 GHS for a 100 kg bag
	d$crop_price[d$crop_price < 0.1 | d$crop_price > 5] <- NA
	d$currency <- ifelse(is.na(d$crop_price), NA, "GHS")

### sweetpotato practices
	nutrient <- rm$m26
	d7 <- data.frame(
		hhid = as.character(rm$a05),
		crop = "sweetpotato",
		fertilizer_used = c("NEITHER" = FALSE, "MANURE ONLY" = FALSE, "FERTILIZER ONLY" = TRUE, "BOTH MANURE AND FERTILIZER" = TRUE)[nutrient],
		OM_used = c("NEITHER" = FALSE, "MANURE ONLY" = TRUE, "FERTILIZER ONLY" = FALSE, "BOTH MANURE AND FERTILIZER" = TRUE)[nutrient],
		intercropped = c("PURE STAND" = FALSE, "MIXED CROP" = TRUE)[rm$m22]
	)
	d7$OM_type <- ifelse(d7$OM_used, "farmyard manure", "none")

	# upland (i03, i03a, i03b) and lowland (i03c, i03d, i03e) area with sweetpotato
	up <- rowSums(rip[, c("i03", "i03a", "i03b")]) > 0
	low <- rowSums(rip[, c("i03c", "i03d", "i03e")]) > 0
	d8 <- data.frame(
		hhid = as.character(rip$a05),
		crop = "sweetpotato",
		landscape_position = ifelse(up & low, "upland;lowland", ifelse(up, "upland", ifelse(low, "lowland", NA)))
	)

	src <- c(l01a = "own farm", l01b = "male neighbor", l01c = "female neighbor", l01d = "relatives", l01e = "farmer group", l01f = "research institution", l01g = "vine multiplier", l01h = "NGO", l01i = "lake shore or valley")
	d9 <- data.frame(
		hhid = as.character(rl$a05),
		crop = "sweetpotato",
		seed_source = apply(rl[, names(src)] == "YES", 1, function(i) paste(src[which(i)], collapse = ";"))
	)
	d9$seed_source[d9$seed_source == ""] <- NA

	d <- merge(d, d7, by = c("hhid", "crop"), all.x = TRUE)
	d <- merge(d, d8, by = c("hhid", "crop"), all.x = TRUE)
	d <- merge(d, d9, by = c("hhid", "crop"), all.x = TRUE)

	# varieties named by the household; "0" is used for "o"
	v <- gsub("0", "o", tolower(rv$l42))[match(d$hhid, rv$a05)]
	v[d$crop != "sweetpotato"] <- ""
	d$variety <- NA
	d$variety[d$type == "OFSP" & grepl("apom", v)] <- "Apomuden"
	local <- c("ku[f]+u?o" = "Kuffour", "ob[ae]r" = "Obari", "nanu" = "Nanungungungu", "wul[jy]?o" = "Alaafe wuljo", "sankansi" = "Sankansi", "abikya" = "Abikya", "fiba" = "Fiba")
	for (n in names(local)) {
		i <- d$type == "other" & grepl(n, v)
		d$variety[i] <- ifelse(is.na(d$variety[i]), local[n], paste(d$variety[i], local[n], sep = ";"))
	}
	d$variety_type <- c("OFSP" = "OFSP", "other" = "non-OFSP")[d$type]
	d$flesh_color <- ifelse(d$type == "OFSP", "orange", NA)
	d$type <- NULL

	d <- merge(d1, d, by = "hhid")

	d$planting_date <- "2014"
	d$survey_year <- 2015L
	d$trial_id <- "baseline_2015"
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
