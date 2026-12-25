# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
InnovAfrica project baseline survey data for Ethiopia, Kenya, Malawi, Rwanda, South Africa and Tanzania

A data set was generated thorugh surveys to establish a baseline inforamtion for a project entitled \"Innovations in Technology, Institutional and Extension Approaches towards Sustainable Agriculture and enhanced Food and Nutrition Security in Africa (Acronym - InnovAfrica)\". The InnovAfrica is a consortium of 16 institutions comprising five institutions from Europe and eleven institutions from Africa and the project was implemented in six countries of eastern and southern Africa namely Ethiopia, Kenya, Malawi, Rwanda, South Africa and Tanzania from June 2017 to November 2021.
"

issues <- "
	The README describes the harvest as \"yield (kg/ha)\", but it is the total harvest (kg), as it is the same as the sum of the amounts consumed, sold, stored and lost for most crops. Yield was computed as harvest / area.
	Areas and harvests are farmers' estimates, and many yields are very high or low.
	It is not clear if the harvests of groundnut, coffee, cashew and maize are for shelled or processed products; shelled grain or seed was assumed.
	The incomes are assumed to be per month, and were multiplied by 12.
"

notes <- "
	Baseline survey in 2018 in 12 pilot sites in six countries. The crop data are for the short rains of 2016 and the long rains of 2017, with one record per household, crop, variety and season.
	Crops were only reported in Ethiopia, Malawi, South Africa and Tanzania. All 616 households in Rwanda, 632 of the 633 in Kenya, and the households in the other countries without crops were removed.
	Yields below 10 kg/ha are NA, and so are yields that are higher than is possible for the crop. Areas over 40 ha (with harvests of a few bags) and areas of 1 m2 are NA.
	Records with several vegetables in one harvest have the first one as crop and the others as intercrops, and yield NA.
	Crops named only \"vegetables\", \"millet\", \"legume\", \"perm\" or \"purm\" could not be identified, and were removed.
	crop_price is the mean price paid by the different buyers, weighted by the amount sold. percentage_sold is computed from the amounts consumed, sold, saved for seed, fed to animals and lost. These are for the whole year, and are the same for both seasons and all varieties of a crop.
	variety_type and seed_source were linked by household and crop, and are NA if a household has more than one type or source for a crop.
	The coordinates are the centroids of the provinces, or of the districts in Ethiopia. The coordinates of the farms are not in the data.
	Elevations of 0 and above 5000 m, and a distance to the market of 500 km, are NA, as are total areas over 200 ha. The spelling of regions was harmonized.
	The number of animals of the household is in long, linked by hhid.
	NOT PROCESSED: use of inputs (total per household for several crops); labour; production and sales of fodder and milk; sales of animals; access to extension.
	NOT PROCESSED: postharvest losses and storage; food shortages; perceptions of climate change; gender roles in decisions; loans; details of the household members.
"

	uri <- "doi:10.5061/dryad.2bvq83bs9"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=7, minor=NA,
		data_organization = "ILRI; KALRO; SUA; ARC; RAB; HARAU; SFHC; NIBIO; KIAG; UNIMA",
		publication = NA,
		project = "InnovAfrica",
		design = "12 pilot sites (2 per country); paper questionnaire digitized in KIPUS",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 65
	)

	f1 <- ff[basename(ff) == "Baseline survey  data_16 May 2022.r1.xlsx"]

	# r1: wide baseline household survey (3818 households x 5106 columns; col_types="text" avoids type-guess issues on unused columns)
	r1 <- carobiner::read.excel(f1, sheet="Baseline data", skip=1, na=c("", "n/a", "N/A", "missing", "NA", "na"), col_types="text")

	hh <- as.character(seq_len(nrow(r1)))

	# Elevation: set corrupt GPS readings (<= 0 or > 5000 m) to NA
	elev <- as.numeric(trimws(r1$gps_alt))
	elev[!is.na(elev) & (elev <= 0 | elev > 5000)] <- NA_real_

	# Clean occupation strings (KIPUS replaced parentheses/hyphens with underscores in some rows)
	occ <- tolower(trimws(r1$hoh_occupation))
	occ <- gsub("farming _own farm_family", "farming (own farm/family)", occ, fixed=TRUE)
	occ <- gsub("self_employed _business", "self-employed (business)", occ, fixed=TRUE)
	occ <- gsub("others _please specify", "other", occ, fixed=TRUE)
	occ <- gsub("others (please specify)", "other", occ, fixed=TRUE)
	occ <- gsub("public/?private sector/?ngo", "public/private sector/ngo", occ, fixed=TRUE)

	edu <- tolower(trimws(r1$hoh_education))
	edu[edu == "not answered"] <- NA_character_

	# Household roster composition (household head + hhmem_1..15)
	sex_mat <- cbind(tolower(trimws(r1$hoh_sex)), sapply(1:15, function(m) tolower(trimws(r1[[paste0("hhmem_", m, "_sex")]]))))
	age_mat <- cbind(as.numeric(trimws(r1$hoh_age)), sapply(1:15, function(m) as.numeric(trimws(r1[[paste0("hhmem_", m, "_age")]]))))
	present <- !is.na(sex_mat) | !is.na(age_mat)

	# Monthly household income (head + members, on-farm + off-farm) * 12 -> annual local currency
	inc_cols <- intersect(c("hoh_onfarmincome", "hoh_offfarmincome",
		paste0("hhmem_", 1:15, "_onfarmincome"),
		paste0("hhmem_", 1:15, "_offfarmincome")), names(r1))
	inc_mat <- sapply(inc_cols, function(col) as.numeric(trimws(r1[[col]])))
	has_inc <- rowSums(!is.na(inc_mat)) > 0
	hh_inc <- ifelse(has_inc, rowSums(inc_mat, na.rm=TRUE) * 12, NA_real_)

	curr_map <- c(Ethiopia="ETB", Kenya="KES", Malawi="MWK", Rwanda="RWF", "South Africa"="ZAR", Tanzania="TZS")

	# Land parcel totals (lp_1..4), falling back to acres * 0.4046863 or m2 / 10000 when ha is NA
	lp_area <- function(ha_suf, ac_suf, m2_suf) {
		m <- sapply(1:4, function(p) {
			ha <- as.numeric(trimws(r1[[paste0("lp_", p, "_blp_", ha_suf)]]))
			ac <- as.numeric(trimws(r1[[paste0("lp_", p, "_blp_", ac_suf)]]))
			m2 <- if (!is.null(m2_suf)) as.numeric(trimws(r1[[paste0("lp_", p, "_blp_", m2_suf)]])) else NA_real_
			out <- ha
			i1 <- is.na(out) & !is.na(ac)
			out[i1] <- ac[i1] * 0.4046863
			i2 <- is.na(out) & !is.na(m2)
			out[i2] <- m2[i2] / 10000
			out
		})
		ifelse(rowSums(!is.na(m)) > 0, rowSums(m, na.rm=TRUE), NA_real_)
	}
	farmland <- lp_area("arealha", "arealacres", "arealm2")
	foodcrop <- lp_area("areafoodcropha", "foodcropacres", "areafoodcropm2")
	cashcrop <- lp_area("areacashcropha", "cashcropacres", "areacashcropm2")
	cropland <- ifelse(!is.na(foodcrop) | !is.na(cashcrop),
		ifelse(is.na(foodcrop), 0, foodcrop) + ifelse(is.na(cashcrop), 0, cashcrop), NA_real_)
	fodder <- lp_area("areafodderha", "fodderacres", "areafodderm2")
	bushes <- lp_area("areabushesha", "bushesacres", "areabushesm2")
	grassland <- ifelse(!is.na(fodder) | !is.na(bushes),
		ifelse(is.na(fodder), 0, fodder) + ifelse(is.na(bushes), 0, bushes), NA_real_)

	# areas above 200 ha are not possible for these households
	farmland[farmland > 200 | farmland < 0.001] <- NA
	cropland[cropland > 200] <- NA
	grassland[grassland > 200] <- NA

	# Household Dietary Diversity Score (HDDS, 12 food groups consumed in last 24h)
	f24_cols <- c("foods_24h_cereals", "foods_24h_rootstubers", "foods_24h_vegetables", "foods_24h_fruits",
		"foods_24h_meats", "foods_24h_eggs", "foods_24h_fish", "foods_24h_pulses",
		"foods_24h_milkprods", "foods_24h_oilfats", "foods_24h_sugarhoney", "foods_24h_miscellaneous")
	hdds <- rowSums(!is.na(r1[, f24_cols]))

	# Administrative units reconciled to GADM 4.1
	cty <- trimws(r1$country)
	adm1 <- carobiner::fix_name(trimws(r1$region), "title")
	adm2 <- rep(NA_character_, nrow(r1))
	adm3 <- rep(NA_character_, nrow(r1))
	adm1[cty == "Kenya" & adm1 %in% c("Kirinyanga", "Kirinyiga")] <- "Kirinyaga"
	adm1[cty == "Kenya" & adm1 %in% c("Maachakos", "Machachkos", "Machakosi", "Maxchakos", "Kangundo")] <- "Machakos"
	adm1[adm1 == "Freestate"] <- "Free State"
	adm1[cty == "Rwanda" & adm1 == "Eastern"] <- "Iburasirazuba"
	adm1[cty == "Rwanda" & adm1 == "Southern"] <- "Amajyepfo"
	eth_k <- cty == "Ethiopia" & adm1 %in% c("Kombocha", "Kombolcha", "Kombolche", "Komnolcha")
	adm1[eth_k] <- "Oromia"
	adm2[eth_k] <- "Misraq Harerge"
	adm3[eth_k] <- "Kombolcha"
	eth_m <- cty == "Ethiopia" & adm1 == "Meta"
	adm1[eth_m] <- "Oromia"
	adm2[eth_m] <- "Misraq Harerge"
	adm3[eth_m] <- "Meta"

	d_hh <- data.frame(
		hhid = hh,
		country = cty,
		adm1 = adm1,
		adm2 = adm2,
		adm3 = adm3,
		elevation = elev,
		market_distance = ifelse(as.numeric(r1$distance_mktg) > 100, NA, as.numeric(r1$distance_mktg)),
		is_head = tolower(trimws(r1$resp_rel_hh)) == "head of household",
		sex = tolower(trimws(r1$hoh_sex)),
		age = as.numeric(trimws(r1$hoh_age)),
		education = edu,
		education_years = as.numeric(trimws(r1$hoh_schoolyears)),
		occupation = occ,
		hh_size = rowSums(present),
		hh_adult_women = rowSums(sex_mat == "female" & age_mat >= 18, na.rm=TRUE),
		hh_adult_men = rowSums(sex_mat == "male" & age_mat >= 18, na.rm=TRUE),
		hh_child_5 = rowSums(age_mat < 5, na.rm=TRUE),
		hh_child_18 = rowSums(age_mat < 18, na.rm=TRUE),
		hh_elders = rowSums(age_mat > 65, na.rm=TRUE),
		hh_elder_women = rowSums(sex_mat == "female" & age_mat > 65, na.rm=TRUE),
		hh_elder_men = rowSums(sex_mat == "male" & age_mat > 65, na.rm=TRUE),
		farmland = farmland,
		cropland = cropland,
		grassland = grassland,
		cooperative_member = tolower(trimws(r1$group_yesno)) == "yes",
		credit_access = tolower(trimws(r1$credityesno)) == "yes",
		diet_diversity = hdds,
		diet_diversity_metric = "HDDS",
		hh_income = hh_inc,
		currency = unname(curr_map[cty]),
		date = "2018",
		survey_year = 2018L,
		on_farm = TRUE,
		is_survey = TRUE,
		geo_from_source = FALSE
	)

	# Crop block (cy_1..11 x sr_2016 and lr_2017)
	map_crop <- function(crop, other) {
		out <- tolower(trimws(as.character(crop)))
		oth <- tolower(trimws(as.character(other)))
		use_oth <- !is.na(out) & out == "other" & !is.na(oth) & nzchar(oth)
		out[use_oth] <- oth[use_oth]
		alias <- c(
			bannana="banana", bnana="banana",
			cashewnut="cashew", cashewnuts="cashew", "cashew nut"="cashew",
			"cashew nuts"="cashew", cahew="cashew", cahewnut="cashew",
			casew="cashew", cashenuts="cashew", cashewnits="cashew",
			cashwnuts="cashew", chashew="cashew",
			groundnuts="groundnut", "ground nuts"="groundnut", "g/nuts"="groundnut",
			grondnuts="groundnut", grundnuts="groundnut", ggroundnut="groundnut",
			graundnut="groundnut", peanuts="groundnut",
			beans="common bean", "common beabs"="common bean",
			"common bean (inter-cropping)"="common bean",
			"soy beans"="soybean", "soya bean"="soybean", "soya beans"="soybean",
			soyabean="soybean", soyabeans="soybean", soybeans="soybean",
			"soy bean"="soybean", soya="soybean", "sonya beans"="soybean",
			"sweet potato"="sweetpotato", "sweet potatoes"="sweetpotato",
			"sweet potatoe"="sweetpotato", "sweet-potatoes"="sweetpotato",
			"sweat potato"="sweetpotato",
			potatoes="potato", potatoe="potato", "irish potato"="potato",
			"irish potatoes"="potato",
			tomatoes="tomato", tomatoe="tomato",
			onions="onion", "0nion"="onion",
			cabbages="cabbage", cabagge="cabbage",
			casava="cassava", coconuts="coconut", cofee="coffee",
			paddy="rice", seasame="sesame", semsame="sesame", simsim="sesame",
			whaet="wheat", "wheat( hawi)"="wheat",
			"green gram"="mung bean", greengram="mung bean", greengrain="mung bean",
			"bambara nut"="bambara groundnut", bambalanut="bambara groundnut",
			fababeans="faba bean", lentils="lentil", oat="oats", narley="barley",
			carrote="carrot", carrots="carrot", pumkin="pumpkin", pumpkib="pumpkin",
			sugarcan="sugarcane", yams="yam", pineapples="pineapple",
			"orange maize"="maize", "bambara nut"="bambara groundnut", bananas="banana", "khat / khat"="khat", "khat or khat"="khat",
			kkhat="khat", baro="leek", "beet root"="beetroot", "red beet"="beetroot",
			redbeet="beetroot", "red root"="beetroot",
			"brdleaf spinach"="spinach", qosta="chard", freldpea="pea",
			"green beans"="green bean", greens=NA_character_, salad="lettuce",
			vegetable=NA_character_, vegetables=NA_character_, "h.bean"="common bean", linseed="flax",
			"linseed and fenugreek"="flax;fenugreek", millet=NA_character_, legume=NA_character_,
			paplika="bell pepper", peppers="bell pepper",
			popcorn="maize", pbeanspopcorn="common bean;maize",
			rap="rapeseed", rapa="rapeseed", rape="rapeseed",
			"carrots,spinach,betroot"="carrot;spinach;beetroot",
			"carrots,spinach,pumpking,beans"="carrot;spinach;pumpkin;common bean",
			other=NA_character_, perm=NA_character_, purm=NA_character_
		)
		m <- match(out, names(alias))
		out[!is.na(m)] <- unname(alias[m[!is.na(m)]])
		out
	}

	# area and harvest (kg) per crop and season
	r1$hhid <- hh
	area_harvest <- function(i, season, year, code) {
		v <- paste0("cy_", i, "_crpy_", code, c("_area", "_yield"))
		other <- r1[[paste0("cy_", i, "_crpy_crop_other")]]
		if (is.null(other)) other <- NA
		data.frame(
			hhid = r1$hhid,
			crop = map_crop(r1[[paste0("cy_", i, "_crpy_crop")]], other),
			variety = trimws(r1[[paste0("cy_", i, "_crpy_crop_variety")]]),
			field_size = if (is.null(r1[[v[1]]])) NA_real_ else as.numeric(r1[[v[1]]]),
			harvest = if (is.null(r1[[v[2]]])) NA_real_ else as.numeric(r1[[v[2]]]),
			season = season,
			planting_date = year
		)
	}
	d_crop <- do.call(rbind, c(
		lapply(1:11, \(i) area_harvest(i, "short rains", "2016", "sr_2016")),
		lapply(1:11, \(i) area_harvest(i, "long rains", "2017", "lr_2017"))
	))
	d_crop <- d_crop[!is.na(d_crop$crop) & (!is.na(d_crop$field_size) | !is.na(d_crop$harvest)), ]
	d_crop$field_size[d_crop$field_size > 40 | d_crop$field_size <= 0.0001] <- NA
	d_crop$yield <- d_crop$harvest / d_crop$field_size
	d_crop$harvest <- NULL

	# several crops in one harvest
	d_crop$intercrops <- ifelse(grepl(";", d_crop$crop), sub("^[^;]*;", "", d_crop$crop), NA)
	d_crop$crop <- sub(";.*", "", d_crop$crop)
	d_crop$intercropped <- ifelse(is.na(d_crop$intercrops), NA, TRUE)
	d_crop$yield[!is.na(d_crop$intercrops)] <- NA

	# yields (kg/ha) above these are not possible for the crop
	ymax <- c(maize=15000, "common bean"=5000, sorghum=12000, potato=70000, khat=30000, banana=70000, groundnut=5500, cowpea=4500, cashew=4500, coffee=8000, soybean=6000, cassava=60000, wheat=10000, "pigeon pea"=4500, tobacco=5500, tea=25000, barley=9000, rice=12000, "finger millet"=6000, "pearl millet"=6000, "faba bean"=8000, chickpea=5000, sesame=2500, "bambara groundnut"=4500, "mung bean"=3500, pea=6000, lentil=4000, sunflower=5000, fenugreek=3500, flax=4000, oats=8000)
	i <- which(d_crop$yield < 10 | d_crop$yield > ifelse(is.na(ymax[d_crop$crop]), 100000, ymax[d_crop$crop]))
	d_crop$yield[i] <- NA

	# not the name of a variety
	d_crop$variety[tolower(d_crop$variety) %in% c("unknown", "1", "2", "3", "local", "improved", "hybrid", "mixed", "barley", "dry beans", "yes", "no", "none", "not known", "certified", "improved variety", "local variety", "not applicable")] <- NA

	d_crop$yield_part <- "grain"
	d_crop$yield_part[d_crop$crop %in% c("banana", "avocado", "tomato", "pumpkin", "pineapple", "bell pepper", "coconut")] <- "fruit"
	d_crop$yield_part[d_crop$crop %in% c("groundnut", "cashew", "soybean", "common bean", "cowpea", "sesame", "coffee", "bambara groundnut", "faba bean", "lentil", "sunflower", "mung bean", "pea", "flax", "pigeon pea", "chickpea", "fenugreek")] <- "seed"
	d_crop$yield_part[d_crop$crop == "green bean"] <- "pod"
	d_crop$yield_part[d_crop$crop %in% c("potato", "yam")] <- "tubers"
	d_crop$yield_part[d_crop$crop %in% c("cassava", "sweetpotato", "beetroot", "carrot")] <- "roots"
	d_crop$yield_part[d_crop$crop %in% c("onion", "garlic", "shallot")] <- "bulbs"
	d_crop$yield_part[d_crop$crop == "sugarcane"] <- "stems"
	d_crop$yield_part[d_crop$crop %in% c("khat", "spinach", "chard", "cabbage", "tea", "tobacco", "rapeseed", "lettuce", "leek")] <- "leaves"
	d_crop$yield_isfresh <- TRUE

	# type of variety and source of seed, by household and crop
	k <- gsub("cg_crp_crop_", "", grep("^cg_crp_crop_[0-9]", names(r1), value=TRUE))
	seed <- lapply(k, \(i) {
		other <- r1[[paste0("cg_crp_crop_other_", i)]]
		data.frame(
			hhid = r1$hhid,
			crop = map_crop(r1[[paste0("cg_crp_crop_", i)]], if (is.null(other)) NA else other),
			variety_type = r1[[paste0("cg_crp_type_", i)]],
			seed_source = r1[[paste0("cg_crp_seedsource_", i)]]
		)
	})
	seed <- do.call(rbind, seed)
	seed$variety_type <- unname(c("local"="local", "improved (certified/ hybrid)"="improved")[tolower(seed$variety_type)])
	seed$seed_source <- unname(c("own farm"="own", "private traders (e.g. agro-dealers)"="agro-dealer", "other farmers"="farmer", "cooperatives"="cooperative", "government"="government", "research institution"="research institution", "ngo"="NGO", "other"="other")[tolower(seed$seed_source)])
	one_value <- \(x) if (length(unique(stats::na.omit(x))) == 1) unique(stats::na.omit(x)) else NA_character_
	seed <- seed[!is.na(seed$crop), ]
	seed <- stats::aggregate(seed[, c("variety_type", "seed_source")], seed[, c("hhid", "crop")], one_value)

	# use of the harvest (kg)
	uses <- c("_crph_qty_cons", "_crph_qty_sold", "_cprh_qty_saved4seeds", "_cprh_qty_fedlivestock", "_cprh_qty_postharvestlos")
	use <- lapply(gsub("cph_|_crph_crop", "", grep("^cph_[0-9]+_crph_crop$", names(r1), value=TRUE)), \(i) {
		other <- r1[[paste0("cph_", i, "_crph_crop_other")]]
		q <- sapply(uses, \(u) {
			x <- r1[[paste0("cph_", i, u)]]
			if (is.null(x)) rep(NA_real_, nrow(r1)) else as.numeric(x)
		})
		data.frame(
			hhid = r1$hhid,
			crop = map_crop(r1[[paste0("cph_", i, "_crph_crop")]], if (is.null(other)) NA else other),
			sold = ifelse(is.na(q[, 2]), 0, q[, 2]),
			total = rowSums(q, na.rm=TRUE)
		)
	})
	use <- do.call(rbind, use)
	use <- stats::aggregate(cbind(sold, total) ~ hhid + crop, use, sum)
	use$percentage_sold <- ifelse(use$total > 0, 100 * use$sold / use$total, NA)

	# mean price of the different buyers
	buyers <- c("stateagency", "inst", "pvt", "coop", "trd", "indv", "to_other")
	price <- lapply(gsub("cs_|_crpm_crop", "", grep("^cs_[0-9]+_crpm_crop$", names(r1), value=TRUE)), \(i) {
		other <- r1[[paste0("cs_", i, "_crpm_crop_other")]]
		crop <- map_crop(r1[[paste0("cs_", i, "_crpm_crop")]], if (is.null(other)) NA else other)
		do.call(rbind, lapply(buyers, \(b) {
			q <- r1[[paste0("cs_", i, "_crpm_", b, "_qty")]]
			p <- r1[[paste0("cs_", i, "_crpm_", b, "_avg_px")]]
			if (is.null(q) || is.null(p)) return(NULL)
			data.frame(hhid=r1$hhid, crop=crop, qty=as.numeric(q), price=as.numeric(p))
		}))
	})
	price <- do.call(rbind, price)
	price <- price[which(!is.na(price$crop) & price$qty > 0 & price$price > 0), ]
	price$value <- price$qty * price$price
	price <- stats::aggregate(cbind(qty, value) ~ hhid + crop, price, sum)
	price$crop_price <- price$value / price$qty

	d_crop <- merge(d_crop, seed, by=c("hhid", "crop"), all.x=TRUE)
	d_crop <- merge(d_crop, use[, c("hhid", "crop", "percentage_sold")], by=c("hhid", "crop"), all.x=TRUE)
	d_crop <- merge(d_crop, price[, c("hhid", "crop", "crop_price")], by=c("hhid", "crop"), all.x=TRUE)

	# dlong: household livestock herd counts (ls_kept_blskcount_1..11)
	ls_map <- c(
		"1"="goat", "2"="goat", "3"="cattle", "4"="cattle", "5"="cattle",
		"6"="cattle", "7"="cattle", "9"="pig", "10"="poultry", "11"="sheep"
	)
	oth_an_map <- c(
		donkey="donkey", donky="donkey", "donkey-male"="donkey",
		rabbit="rabbit", rabbits="rabbit",
		ducks="duck", dark="duck", durk="duck",
		chicken="chicken", chickens="chicken", "chicken's"="chicken", chicks="chicken",
		pigeons="pigeon", doves="pigeon",
		horse="horse", horses="horse",
		goats="goat", "bucks/bucking (male)"="goat",
		cattles="cattle", weaners="cattle", "heifer,bull"="cattle", "heifers,bulls"="cattle"
	)
	ls_blocks <- list()
	for (k in 1:11) {
		cnt_col <- paste0("ls_kept_blskcount_", k, "_1")
		if (!cnt_col %in% names(r1)) next
		cnt <- as.numeric(trimws(r1[[cnt_col]]))
		ok <- !is.na(cnt) & cnt > 0
		if (!any(ok)) next
		if (k == 8) {
			raw_an <- tolower(trimws(r1$ls_kept_blsktype_other_8_1[ok]))
			an <- unname(oth_an_map[raw_an])
			ok2 <- !is.na(an)
			ls_blocks[[k]] <- data.frame(hhid=hh[ok][ok2], animal=an[ok2], heads=cnt[ok][ok2])
		} else {
			ls_blocks[[k]] <- data.frame(hhid=hh[ok], animal=unname(ls_map[as.character(k)]), heads=cnt[ok])
		}
	}
	dlong <- stats::aggregate(heads ~ hhid + animal, data=do.call(rbind, ls_blocks), FUN=sum)

	# Coordinates: GADM 4.1 adm1 centroids and radii (adm3 for Ethiopia East Hararghe woredas)
	geo1 <- data.frame(
		country = c("Kenya", "Kenya", "Malawi", "Malawi", "South Africa", "Tanzania", "Tanzania", "Rwanda", "Rwanda"),
		adm1 = c("Kirinyaga", "Machakos", "Dedza", "Mzimba", "Free State", "Lindi", "Mbeya", "Iburasirazuba", "Amajyepfo"),
		longitude = c(37.3015, 37.3946, 34.2815, 33.5728, 26.6276, 38.4776, 33.9849, 30.5396, 29.6817),
		latitude = c(-0.4655, -1.2761, -14.0130, -11.8494, -28.6814, -9.3364, -8.2904, -1.7427, -2.2855),
		geo_uncertainty = c(80772, 71795, 86613, 106165, 337012, 194803, 194057, 91331, 70386),
		geo_source = "GADM 4.1, adm1"
	)
	geo3 <- data.frame(
		country = c("Ethiopia", "Ethiopia"),
		adm3 = c("Kombolcha", "Meta"),
		lon3 = c(42.1779, 41.5932),
		lat3 = c(9.5119, 9.3252),
		unc3 = c(18018, 22189),
		src3 = "GADM 4.1, adm3"
	)

	# only households with crops
	d <- merge(d_hh, d_crop, by="hhid")
	dlong <- dlong[dlong$hhid %in% d$hhid, ]
	d <- merge(d, geo1, by=c("country", "adm1"), all.x=TRUE, sort=FALSE)
	d <- merge(d, geo3, by=c("country", "adm3"), all.x=TRUE, sort=FALSE)
	eth_i <- !is.na(d$lon3)
	d$longitude[eth_i] <- d$lon3[eth_i]
	d$latitude[eth_i] <- d$lat3[eth_i]
	d$geo_uncertainty[eth_i] <- d$unc3[eth_i]
	d$geo_source[eth_i] <- d$src3[eth_i]
	d$lon3 <- d$lat3 <- d$unc3 <- d$src3 <- NULL
	d$trial_id <- paste0(d$hhid, "_", stats::ave(seq_len(nrow(d)), d$hhid, FUN=seq_along))

	carobiner::write_files(path, meta, d, long=dlong, issues = issues, notes = notes)
}
