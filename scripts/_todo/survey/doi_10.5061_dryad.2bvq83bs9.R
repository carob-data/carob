# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# none

carob_script <- function(path) {

"
InnovAfrica project baseline survey data for Ethiopia, Kenya, Malawi, Rwanda, South Africa and Tanzania

A data set was generated thorugh surveys to establish a baseline inforamtion for a project entitled \"Innovations in Technology, Institutional and Extension Approaches towards Sustainable Agriculture and enhanced Food and Nutrition Security in Africa (Acronym - InnovAfrica)\". The InnovAfrica is a consortium of 16 institutions comprising five institutions from Europe and eleven institutions from Africa and the project was implemented in six countries of eastern and southern Africa namely Ethiopia, Kenya, Malawi, Rwanda, South Africa and Tanzania from June 2017 to November 2021.
"

	issues <- "
	Questionnaire G/4 defines crop yield as total harvest (kg) while README says kg/ha; verified 1:1 against postharvest totals, so yield = harvest / field_size.
	GPS latitude/longitude were not digitized; coordinates are GADM 4.1 adm1 (or adm3 for Ethiopia) centroids.
	Seven corrupt gps_alt values (two 0 m, five 6840-22287 m) were set to NA.
	Five South Africa crop_other entries (\"Perm\"/\"Purm\") could not be identified and were set to NA.
	Some computed yields (harvest/area) are extreme due to small reported areas or entry errors; kept as reported.
	"

	notes <- "
	InnovAfrica baseline survey (2018), 3818 households across 12 pilot sites in 6 African countries.
	Kenya (632/633) and Rwanda (616/616) households lack Section G crops; all 3818 households retained via all.x merge.
	Spelling/admin reconciled to GADM 4.1: Ethiopia Kombolcha/Meta mapped to Oromia / Misraq Harerge (adm3).
	Household roster (hoh + hhmem_1..15) aggregated to hh_size and age/sex counts; foods_24h summed to HDDS.
	Livestock herd counts (cattle, goat, sheep, pig, poultry, donkey, etc.) stored in long (hhid, animal, heads).
	Mixed intercrop entries (4 rows) separated with \";\" and marked intercrop_type = \"mixed\".
	Not processed: Baseline_survey__data_16_May_2022.r1.rar: compressed archive duplicate of the Excel data file.
	Not processed: Fodder/pasture (fg_bfod_*), milk production/marketing (milk_*), crop marketing/prices (cs_*), postharvest utilization (cph_*), labour activities (ca_*, fa_*), inputs (inp_use_*), loans (cls_*), extension (es_*), climate perceptions (wx_*), and gender decision-making (decision_*).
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
		response_vars = "yield;field_size;diet_diversity;hh_income",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 45,
		carob_effort = 0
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
		market_distance = as.numeric(trimws(r1$distance_mktg)),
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
		land_tenure = tolower(trimws(r1$lp_1_blp_ltenure)),
		landscape_position = tolower(trimws(r1$lp_1_blp_topography)),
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
			bananas="banana", bannana="banana", bnana="banana",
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
			"orange maize"="maize", "khat / khat"="khat", "khat or khat"="khat",
			kkhat="khat", baro="leek", "beet root"="beetroot", "red beet"="beetroot",
			redbeet="beetroot", "red root"="beetroot",
			"brdleaf spinach"="spinach", qosta="chard", freldpea="pea",
			"green beans"="green bean", greens="vegetable", salad="vegetable",
			vegetables="vegetable", "h.bean"="common bean", linseed="flax",
			"linseed and fenugreek"="flax;fenugreek",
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

	seasons <- c("sr_2016", "lr_2017")
	season_name <- c(sr_2016="short rains", lr_2017="long rains")
	season_year <- c(sr_2016="2016", lr_2017="2017")
	blocks <- list()
	k <- 0L
	for (i in 1:11) {
		cc <- paste0("cy_", i, "_crpy_crop")
		if (!cc %in% names(r1)) next
		crp <- map_crop(r1[[cc]], r1[[paste0("cy_", i, "_crpy_crop_other")]])
		vty <- trimws(r1[[paste0("cy_", i, "_crpy_crop_variety")]])
		for (s in seasons) {
			yc <- paste0("cy_", i, "_crpy_", s, "_yield")
			ac <- paste0("cy_", i, "_crpy_", s, "_area")
			if (!yc %in% names(r1) && !ac %in% names(r1)) next
			area <- if (ac %in% names(r1)) as.numeric(trimws(r1[[ac]])) else rep(NA_real_, nrow(r1))
			# Questionnaire G/4 defines cy_*_yield as total harvest (kg); divide by area (ha) for yield (kg/ha)
			prod <- if (yc %in% names(r1)) as.numeric(trimws(r1[[yc]])) else rep(NA_real_, nrow(r1))
			has_row <- !is.na(crp) & (!is.na(area) | !is.na(prod))
			if (!any(has_row)) next
			yld <- ifelse(!is.na(prod) & !is.na(area) & area > 0, prod / area, NA_real_)
			k <- k + 1L
			blocks[[k]] <- data.frame(
				hhid = hh[has_row],
				crop = crp[has_row],
				variety = vty[has_row],
				field_size = area[has_row],
				yield = yld[has_row],
				season = unname(season_name[s]),
				planting_date = unname(season_year[s])
			)
		}
	}
	d_crop <- do.call(rbind, blocks)
	d_crop$intercrop_type <- ifelse(grepl(";", d_crop$crop, fixed=TRUE), "mixed", NA_character_)
	d_crop$yield_part <- "grain"
	d_crop$yield_part[d_crop$crop %in% c("banana", "avocado", "mango", "orange", "apple", "papaya", "tomato", "pumpkin", "pineapple", "bell pepper")] <- "fruit"
	d_crop$yield_part[d_crop$crop %in% c("groundnut", "cashew", "soybean", "common bean", "cowpea", "sesame", "coconut", "coffee", "bambara groundnut", "faba bean", "lentil", "sunflower", "mung bean", "pea", "flax", "rapeseed", "green bean", "pigeon pea", "chickpea", "fenugreek", "legume")] <- "seed"
	d_crop$yield_part[d_crop$crop %in% c("potato", "yam")] <- "tubers"
	d_crop$yield_part[d_crop$crop %in% c("cassava", "sweetpotato", "beetroot", "carrot")] <- "roots"
	d_crop$yield_part[d_crop$crop %in% c("onion", "leek", "garlic", "shallot")] <- "bulbs"
	d_crop$yield_part[d_crop$crop %in% c("sugarcane")] <- "stems"
	d_crop$yield_part[d_crop$crop %in% c("khat", "spinach", "chard", "cabbage", "tea", "tobacco")] <- "leaves"
	d_crop$yield_part[d_crop$crop == "vegetable" | grepl(";", d_crop$crop, fixed=TRUE)] <- NA_character_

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

	# Assemble final d (retain all 3818 households including livestock-only Kenya/Rwanda)
	d <- merge(d_hh, d_crop, by="hhid", all.x=TRUE, sort=FALSE)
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
