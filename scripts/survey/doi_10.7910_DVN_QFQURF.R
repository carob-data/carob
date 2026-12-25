# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# erosion_control: measures used to control soil erosion on the field (also proposed for other survey scripts)

## NEW VALUES
# crop: tamarillo (tree tomato, Solanum betaceum)

carob_script <- function(path) {

"
Nature+ Quantitative Baseline Household & Worker Survey, Kenya

In 2023, the Nature Positive Solutions (Nature+) baseline survey was conducted in Kenya, focusing on the Counties of Kisumu, Vihiga, and Kajiado. The study aimed to describe the socio-economic conditions and agricultural systems in these areas, providing a baseline assessment to inform ongoing Nature+ interventions. The survey covered 1,502 smallholder farmer households (752 treated and 750 control) across 25 villages. Data collection employed a two-stage sampling technique and assessed various variables, including socio-economic characteristics, agricultural practices, land use, nutrition, and adoption of Nature+ practices. This data will support the evaluation of Nature+'s impacts on inclusion, poverty reduction, food security, livelihoods, and environmental sustainability. Additionally, the survey included interviews with 1056 workers, covering socio-demographic characteristics, contract types, forced labor, harassment, workplace health and safety, wages, and overtime. All monetary variables are expressed in Kenyan Shilling (KSH).
"

issues <- "
	The crop areas are the parcel area times the reported share of the parcel under the crop. Many are very small (the median is 0.05 ha; 5% are below 20 m2) and that gives extreme yields and input rates per ha, especially for bananas and trees. The 16 crop areas below 1 m2 were set to NA. The other values were kept; 166 yields are above 100,000 kg/ha.
	Three records are complete duplicates of another record; they were kept.
	Three sublocations had coordinates outside their county: Itumbu (Vihiga) was placed in Machakos, Olchorro (Kajiado) in Narok, and Imisigiyo (Kajiado) in Nairobi. They were replaced with the mean of the coordinates of the other sublocations of the same county in this survey.
	Two interview dates (2021-03-28 and 2030-07-28) are outside the survey period (May to July 2023) and were set to NA.
	The fertilizer type 'D.compound' (410 records in the main season) is a Zambian product name; in Kenya it may stand for DAP. It was kept as D-compound and no nutrient amounts were computed for it.
"

notes <- "
	One record is a crop (and variety) on a parcel in the main season, the minor season, or (for 44 records of mostly perennial crops) the last 12 months. season is 'major' or 'minor'; it is NA for the 12-month records. The questionnaire does not say in which months or year these seasons were, so there are no planting dates.
	sex, age and education are for the household head.
	Seed is the sum of purchased seed, seed received for free and seed left over from the previous season.
	The amounts were already converted to kg and the areas to ha by the data providers (see the _CONVFAC files).
	N, P and K are only computed if no fertilizer was used, or if a single fertilizer, urea (46% N) or CAN (26% N), was used.
	Pesticides (insecticides, fungicides and others) are not separated in the questionnaire and are in the biocide variables; the product is the brand name.
	Herbicide brands were translated to active ingredients; 'Maguguma', 'Maize pro' and 'Confront' were set to 'unknown'. The unit of the herbicide amount is not given (kg or liter of product).
	Green maize is recorded as maize with yield_part 'cob', cowpea and pumpkin leaves with yield_part 'leaves', and French beans and green peas with yield_part 'pod'.
	The villages are 'treated' or 'control' villages of the Nature+ project. This is a baseline survey and that was not used.
	The source of the sublocation coordinates is not recorded in the original script.
	Not processed: the parcel labour and land use modules (C1 to C3), time to the parcel, parcel rent, seed source and quality, tree counts, value of the harvest (produce_value), harvest lost, B_selfemployment.dta, E_pollination.dta, F1 and F2 (livestock), G_NPS.dta, H to U (socio-economic modules), and the Worker files.
"

	uri <- "doi:10.7910/DVN/QFQURF"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "IFPRI;KVC",
		publication = NA,
		project = "Nature+",
		carob_date = "2026-03-11",
		carob_effort = NA,
		carob_LLM = "Claude Opus 5.6",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 70
	)

	f1 <- ff[basename(ff) == "_Cover.dta"]
	f2 <- ff[basename(ff) == "A_hhroster_employment.dta"]
	f3 <- ff[basename(ff) == "C_parcelid.dta"]
	f4 <- ff[basename(ff) == "D1_crop_main.dta"]
	f5 <- ff[basename(ff) == "D2_crop_minor.dta"]
	f6 <- ff[basename(ff) == "D3_crop_12m.dta"]

	r1 <- carobiner::read.dta(f1)
	r2 <- carobiner::read.dta(f2)
	r3 <- carobiner::read.dta(f3)
	r4 <- carobiner::read.dta(f4)
	r5 <- carobiner::read.dta(f5)
	r6 <- carobiner::read.dta(f6)

	# Household cover
	d1 <- data.frame(
		hhid = as.character(r1$hhid),
		adm1 = as.character(r1$county),
		location = as.character(r1$sublocation),
		hh_size = as.numeric(r1$hhsize),
		interview_date = substr(as.character(r1$surdate), 1, 10),
		survey_year = 2023L
	)
	# the survey was from May to July 2023
	d1$interview_date[substr(d1$interview_date, 1, 4) != "2023"] <- NA

	# Household head (1 row per household)
	r2_head <- r2[toupper(trimws(as.character(r2$relation_head))) == "HEAD", ]
	r2_head <- r2_head[!duplicated(r2_head$hhid), ]
	d2 <- data.frame(
		hhid = as.character(r2_head$hhid),
		sex = tolower(trimws(as.character(r2_head$sex))),
		age = as.numeric(r2_head$age),
		education = tolower(trimws(as.character(r2_head$education)))
	)
	d2$age[which(d2$age < 12)] <- NA

	# Parcels
	ero <- r3[, paste0("erosion_control_", c(1:12, 0))]
	eronms <- c("stone terraces", "fanya juu/chini", "other terrace", "grass strips", "drainage/ditches", "trash lines",
		"planting trees", "ripping", "contour bands", "marker ridges", "ditches/swales", "box ridges", "none")
	erosion <- rep("", nrow(r3))
	for (i in 1:13) {
		j <- which(ero[[i]] == "yes")
		erosion[j] <- paste(erosion[j], eronms[i], sep = ";")
	}
	erosion <- gsub("^;", "", erosion)
	erosion[erosion == ""] <- NA
	d3 <- data.frame(
		hhid = as.character(r3$hhid),
		field_id = as.character(r3$parcelid),
		land_tenure = tolower(trimws(as.character(r3$parcel_acquisition))),
		erosion_control = erosion
	)
	farm <- aggregate(as.numeric(r3$areaha), list(hhid = as.character(r3$hhid)), sum, na.rm = TRUE)
	names(farm)[2] <- "farmland"

	# The three crop files have the same variables, but some names end in "_minor" or "_12m"
	names(r4)[names(r4) == "harvest_kgs"] <- "harvest_kg"
	names(r5) <- gsub("_minor", "", names(r5))
	names(r5)[names(r5) == "harvest_kgs"] <- "harvest_kg"
	names(r6) <- gsub("_12m", "", names(r6))
	names(r6)[names(r6) == "harvest_kgs"] <- "harvest_kg"
	r4$season <- "major"
	r5$season <- "minor"
	r6$season <- NA
	vars <- c("hhid", "parcelid", "season", "cropid", "crop_variety", "intercrop", "cropareaha", "seedtype",
		"seed_pur_kg", "seed_free_kg", "seed_leftover_kg", "seed_value", "organicfert_use", "organic_fertilizer",
		"orgfert_kg", "organicfert_value", "inorganicfert_use", "inorganic_fert1", "inorganic_fert2", "inorganic_fert3",
		"inorgfert_kg", "inorganic_value", "pesticide_use", "pesticide1", "pesticide2", "pesticide3", "pesticide4",
		"pesticide_value", "herbicide_use", "herbicide1", "herbicide2", "herb_kg", "herbicide_value",
		"harvest_kg", "harvest_sold_kg", "unitprice_kg")
	# not all files have room for a second or third product
	for (v in vars[!(vars %in% names(r5))]) r5[[v]] <- NA
	for (v in vars[!(vars %in% names(r6))]) r6[[v]] <- NA
	r <- rbind(r4[, vars], r5[, vars], r6[, vars])
	for (v in vars[sapply(r, is.factor)]) r[[v]] <- as.character(r[[v]])

	fert <- as.matrix(r[, c("inorganic_fert1", "inorganic_fert2", "inorganic_fert3")])
	fert[is.na(fert)] <- ""
	fert[] <- carobiner::replace_values(fert,
			c("Urea", "SA", "D.compound", "S.compound", "Super D", "Lime", "Foliar feeds", "Yara and other blended brands"),
			c("urea", "DAS", "D-compound", "S-compound", "DSP", "lime", "foliar", "unknown"), must_have = FALSE)
	ftype <- gsub("^;+|;+$", "", gsub(";+", ";", paste(fert[,1], fert[,2], fert[,3], sep = ";")))
	ftype[ftype == ""] <- NA

	pest <- as.matrix(r[, c("pesticide1", "pesticide2", "pesticide3", "pesticide4")])
	pest[is.na(pest)] <- ""
	pest <- tolower(trimws(pest))
	pest[grepl("^don.t know$", pest)] <- "unknown"
	ptype <- gsub("^;+|;+$", "", gsub(";+", ";", paste(pest[,1], pest[,2], pest[,3], pest[,4], sep = ";")))
	ptype[ptype == ""] <- NA

	herb <- as.matrix(r[, c("herbicide1", "herbicide2")])
	herb[is.na(herb)] <- ""
	herb[] <- carobiner::replace_values(herb,
			c("Kausha 480SL", "ROUNDUP TURBO SL 450", "Roundup Pro", "Roundup (18% conc)",
			  "GUARDIAN MAX", "Vanguish", "Confront", "ATLANTIS MAX OD 37.5",
			  "Maguguma", "Topsite", "Kamex", "weedar 64", "Plateau", "Maize pro",
			  "SENCOR SC 480", "ARSENAL", "Envy 2,4-D", "Escort"),
			c("glyphosate", "glyphosate", "glyphosate", "glyphosate",
			  "acetochlor", "dicamba", "unknown", "mesosulfuron-methyl;iodosulfuron-methyl-sodium",
			  "unknown", "diuron;imazapyr", "diuron", "2,4-D", "imazapic", "unknown",
			  "metribuzin", "imazapyr", "2,4-D", "metsulfuron"), must_have = FALSE)
	htype <- gsub("^;+|;+$", "", gsub(";+", ";", paste(herb[,1], herb[,2], sep = ";")))
	htype[htype == "glyphosate;glyphosate"] <- "glyphosate"
	htype[htype == ""] <- NA

	seed_kg <- rowSums(r[, c("seed_pur_kg", "seed_free_kg", "seed_leftover_kg")], na.rm = TRUE)
	seed_kg[is.na(r$seed_pur_kg) & is.na(r$seed_free_kg) & is.na(r$seed_leftover_kg)] <- NA

	area <- r$cropareaha
	area[which(area < 0.0001)] <- NA

	d <- data.frame(
		hhid = as.character(r$hhid),
		field_id = as.character(r$parcelid),
		season = r$season,
		cropid = tolower(trimws(r$cropid)),
		variety = r$crop_variety,
		variety_type = tolower(r$seedtype),
		mixed = r$intercrop == "Intercrop",
		field_size = area,
		seed_rate = seed_kg / area,
		seed_price = r$seed_value / r$seed_pur_kg,
		OM_used = r$organicfert_use == "yes",
		OM_type = carobiner::replace_values(r$organic_fertilizer,
			c("Animal waste", "Plant waste", "Peat", "A combination"),
			c("animal dung", "crop residue", "peat/muck", "unknown"), must_have = FALSE),
		OM_amount = r$orgfert_kg / area,
		OM_price = r$organicfert_value / r$orgfert_kg,
		fertilizer_used = r$inorganicfert_use == "yes",
		fertilizer_type = ftype,
		fertilizer_amount = r$inorgfert_kg / area,
		fertilizer_price = r$inorganic_value / r$inorgfert_kg,
		biocide_used = r$pesticide_use == "yes",
		biocide_product = ptype,
		biocide_cost = r$pesticide_value / area,
		herbicide_used = r$herbicide_use == "yes",
		herbicide_product = htype,
		herbicide_amount = r$herb_kg / area,
		herbicide_price = r$herbicide_value / r$herb_kg,
		yield = r$harvest_kg / area,
		yield_marketable = r$harvest_sold_kg / area,
		crop_amount_sold = r$harvest_sold_kg,
		percentage_sold = 100 * r$harvest_sold_kg / r$harvest_kg,
		crop_price = r$unitprice_kg
	)
	d$variety[which(d$variety == "")] <- NA
	d$percentage_sold[which(d$percentage_sold > 100)] <- NA
	d$seed_price[!is.finite(d$seed_price)] <- NA
	d$OM_price[!is.finite(d$OM_price)] <- NA
	d$fertilizer_price[!is.finite(d$fertilizer_price)] <- NA
	d$herbicide_price[!is.finite(d$herbicide_price)] <- NA
	d$OM_amount[which(!d$OM_used)] <- 0
	d$fertilizer_amount[which(!d$fertilizer_used)] <- 0
	d$herbicide_amount[which(!d$herbicide_used)] <- 0
	d$fertilizer_type[which(!d$fertilizer_used)] <- "none"
	d$OM_type[which(!d$OM_used)] <- "none"

	d$N_fertilizer <- d$P_fertilizer <- d$K_fertilizer <- NA
	i <- which(!d$fertilizer_used)
	d$N_fertilizer[i] <- d$P_fertilizer[i] <- d$K_fertilizer[i] <- 0
	i <- which(d$fertilizer_type == "urea")
	d$N_fertilizer[i] <- d$fertilizer_amount[i] * 0.46
	d$P_fertilizer[i] <- d$K_fertilizer[i] <- 0
	i <- which(d$fertilizer_type == "CAN")
	d$N_fertilizer[i] <- d$fertilizer_amount[i] * 0.26
	d$P_fertilizer[i] <- d$K_fertilizer[i] <- 0

	d$yield_part <- "none"
	d$yield_part[d$cropid %in% c("cowpea leaves", "pumpkin leaves")] <- "leaves"
	d$yield_part[d$cropid == "maize green"] <- "cob"
	d$yield_part[d$cropid %in% c("french beans", "peas green")] <- "pod"

	d$crop <- carobiner::replace_values(d$cropid,
		c("banana (ripe)", "banana (cooking)", "groundnut/peanut", "bean", "french beans",
		  "bambara bean", "indigenous vegetables", "sweet potato", "cowpea leaves",
		  "lime/lemon", "beetroots", "pepper (bell)", "brinjals (biringanya)",
		  "butter nuts", "capsicum (hoho)", "arrow roots", "cocoyam",
		  "commercial grass/pasture", "corriander", "custard apple (matomoko)",
		  "dolicos (njahi)", "green grams", "guavas", "irish potato", "jack fruit",
		  "macademia", "maize fodder", "maize green", "mangoes", "nappier grass",
		  "orange/tangerine", "other perennial crops", "other pulses, nuts", "other tree crops",
		  "pawpaw/papaya", "pearl millet (mawele)", "peas green",
		  "pigeon pea (mbaazi)", "pumpkin leaves", "sesame seeds",
		  "sorghum/guinea corn", "tomatoes", "tree tomato"),
		c("banana", "banana", "groundnut", "common bean", "common bean",
		  "bambara groundnut", "vegetable", "sweetpotato", "cowpea",
		  "lemon", "beetroot", "bell pepper", "eggplant",
		  "squash", "bell pepper", "taro", "taro",
		  "pasture", "coriander", "cherimoya",
		  "lablab", "mung bean", "guava", "potato", "jackfruit",
		  "macadamia nut", "forage maize", "maize", "mango", "napier grass",
		  "orange", "unknown", "pulse", "unknown",
		  "papaya", "pearl millet", "pea",
		  "pigeon pea", "pumpkin", "sesame",
		  "sorghum", "tomato", "tamarillo"),
		must_have = FALSE
	)
	d$cropid <- NULL

	i <- d$yield_part == "none"
	d$yield_part[i & d$crop %in% c("maize", "sorghum", "pearl millet", "finger millet")] <- "grain"
	d$yield_part[i & d$crop %in% c("common bean", "cowpea", "groundnut", "bambara groundnut", "mung bean", "pigeon pea", "lablab", "pea", "pulse", "soybean", "sesame", "coffee", "macadamia nut")] <- "seed"
	d$yield_part[i & d$crop %in% c("cassava", "sweetpotato", "beetroot", "carrot", "taro")] <- "roots"
	d$yield_part[i & d$crop == "potato"] <- "tubers"
	d$yield_part[i & d$crop == "onion"] <- "bulbs"
	d$yield_part[i & d$crop %in% c("cabbage", "kale", "spinach", "tea", "tobacco", "sisal", "coriander", "vegetable")] <- "leaves"
	d$yield_part[i & d$crop %in% c("avocado", "banana", "plantain", "bell pepper", "cherimoya", "eggplant", "guava", "jackfruit", "lemon", "mango", "orange", "papaya", "passion fruit", "pineapple", "pumpkin", "squash", "tomato", "tamarillo", "watermelon")] <- "fruit"
	d$yield_part[i & d$crop == "sugarcane"] <- "stems"
	d$yield_part[i & d$crop == "cotton"] <- "bolls"
	d$yield_part[i & d$crop %in% c("pasture", "napier grass", "forage maize")] <- "aboveground biomass"

	# intercrops: the other crops reported as intercropped on the same parcel in the same season
	d$intercrops <- NA
	pss <- paste(d$hhid, d$field_id, d$season)
	for (i in which(d$mixed)) {
		oth <- unique(d$crop[pss == pss[i] & d$mixed & d$crop != d$crop[i] & d$crop != "unknown"])
		if (length(oth) > 0) d$intercrops[i] <- paste(sort(oth), collapse = ";")
	}
	d$intercrops[which(!d$mixed)] <- "none"
	d$mixed <- NULL

	d <- merge(d, d3, by = c("hhid", "field_id"), all.x = TRUE)
	d <- merge(d, d1, by = "hhid", all.x = TRUE)
	d <- merge(d, d2, by = "hhid", all.x = TRUE)
	d <- merge(d, farm, by = "hhid", all.x = TRUE)

	# Sublocation coordinates. The original values for Itumbu (37.6325, -1.5143), Olchorro (35.99598, -0.8323)
	# and Imisigiyo (36.7889, -1.2807) are far outside their county. They were replaced with
	# the mean of the other sublocations of the same county (Vihiga for Itumbu, Kajiado for the other two).
	geo <- data.frame(
		location = c("Vigulu", "Emanda", "Ebunangwe", "Awach", "Emmaloba", "Upper Kadiang'a", "Jimo West", "Mambai", "Agoro East", "Olwalo", "Masana", "Mwitubwi", "Entonet", "Enkariak Ronkena", "Kimana", "Ilmedoti", "Loolopon", "Wanondi", "Essunza", "Jimo East", "Itumbu", "Olchorro", "Imisigiyo"),
		longitude = c(34.647, 34.7138, 34.663, 34.973, 34.5494, 34.8835, 34.894, 34.7845, 35.0352, 34.91789, 34.7075, 34.5740, 37.2939, 37.4799, 37.536, 37.49673, 37.52705, 34.6838, 34.6012, 35.00870, 34.6582, 37.4667, 37.4667),
		latitude = c(0.0160, 0.0336, 0.1029, -0.26731, -0.00232, -0.3382, -0.3228, 0.09409, -0.293, -0.32915, -0.000543, 0.01542, -2.5289, -2.9098, -2.7978, -2.5112, -2.93335, 0.1127, 0.07216, -0.3066, 0.0493, -2.7362, -2.7362),
		geo_source = c(rep(NA, 20), rep("mean of the other sublocations of the county in this survey", 3))
	)
	d <- merge(d, geo, by = "location", all.x = TRUE)
	d$geo_from_source <- FALSE

	d$country <- "Kenya"
	d$currency <- "KES"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$trial_id <- "1"
	d$yield_isfresh <- TRUE

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
