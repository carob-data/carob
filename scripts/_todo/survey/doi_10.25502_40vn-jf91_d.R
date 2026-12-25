# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# surrounding_vegetation: crops and other vegetation around the field
# insecticide_frequency: how often the farmer said to use insecticides
# plant_number: number of the sampled plant within the plot
# plants_sampled: number of plants on which the pests were counted
# natural_enemies: natural enemies of the pests seen on the plant

## NEW VALUES
# insecticide_product: wood ash
# fertilizer_type: sulphate

carob_script <- function(path) {

"
Fall armyworm in Cameroon: distribution, damage, pesticide use, genetic differentiation and host plants.

Maize farmers in sub-Saharan Africa recently experienced unusual damage in their farms, attributed to the fall armyworm (FAW) Spodoptera frugiperda (J. E. Smith). This pest was first recorded in Africa in 2016, but detailed information on its distribution and damage and farmer's response in invaded areas are largely lacking. In this study, we determined FAW distribution, genetic diversity, host plants, crop damage, and farmers' responses. S. frugiperda was recorded in the 10 regions of Cameroon. Average percentage of infested plants and damage severity (on a scale of 1 to 5) were lowest—20.7 ± 7.4% and 2.1 ± 0.1 respectively—in the Sahelian regions and greatest—69.0 ± 4.3% and 3.1 ± 0.1 respectively—in the Western Highlands. Altitude did not influence FAW incidence and severity and its larvae infrequently co-occurred with maize stemborers on the same plants, suggesting possible direct and/or indirect competition between the two groups of maize pests. In response to this new threat to maize production, farmers have opted for the application of synthetic pesticides. Although our experiments were not designed to determine pesticide efficacy, as parameters such as time since application were not considered, our observations suggest lack of a drastic effect on S. frugiperda infestations on maize. There were two haplotypes of FAW co-occurring in Cameroon corresponding to the rice and corn strains and separated by 1.7% sequence divergence, which does not support the existence of cryptic species. S. frugiperda larvae were also recorded on Sorghum bicolor (L.) Moench (10.6%), Solanum tuberosum L. (2.8%), Ipomoea batatas (L.) Lam. (1.9%), Saccharum officinarum L (0.8%), Phaseolus vulgaris L. (0.4%) and Gossypium hirsutum L. (1.9%). This study show that two strains are present in all agroecological zones in Cameroon, and probably in neighboring countries of central Africa sharing the same agroecologies. Management options should therefore consider the use of specific natural enemies and an informed decision of intervention based on strain capture and damage threshold, to avoid pesticide resistance that may arise from inadequate use of chemicals. Further studies should also be undertaken to assess the response of the two S. frugiperda strains to biopesticides and botanical insecticides.
"

issues <- "
	There is no yield.
	The planting date is approximate; it is the survey date minus the age of the crop given by the farmer.
	Weddiness is described as a percentage, but only has the values 2, 3 and 4.
	The numbers used for the growth stage of many plants (0 to 7) are not explained.
	The coordinates of ID 3701 (Ntui) and 14151 (Mamfe) are about 80 km from the other fields there.
	The active ingredients of about 20 insecticide brands are not known.
"

notes <- "
	Missing: yield, yield_moisture, irrigated, harvest_date
	There is one record per field; the pest counts on 50 plants (5 plots of 10) per field are in the long table.
	In 13 fields in the North and Far North there is only the total number of insects on 50 plants.
	Values that differ between the rows of a field (4 fields) are those of the first row.
	In survey II one enumerator wrote dates as year/day/month (40 fields; e.g. 2017/3/6 is 3 June).
	For the same reason 2017/7/3 (ID 19051) in survey I is 7 March, and 2017/8/12 (ID 4701) is 12 September.
	Coordinates of ID 7501, 10201 and 11101 were wrong (values in the wrong column or a typo) and were corrected.
	Coordinates of ID 6901, 9251 and 19501 were one degree off compared to nearby fields and were corrected.
	ID 201 has no coordinates; those of the nearby fields in Akometam were used.
	The latitude of ID 8551 (Nkongsamba) is in Nigeria; the coordinates of the town were used.
	The variety column also has grain colors; these are in grain_color.
	Insecticide brands were changed to active ingredients; brands that could not be identified are 'unknown'.
	Not processed: Farmer, CNI, telephone and Sampler, which identify people.
	Not processed: Time, Location (where the team stayed), PltingDate, IncDamDu_yrs, Recent_Change_in_damage and Frequency.
	Not processed: Weddiness, Pupae, Others, and the numbers used for the growth stage, as they are not explained.
	Not processed: the presence/absence columns and Cooccurence, which can be derived from the counts.
"

	uri <- "doi:10.25502/40vn-jf91/d"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;IRAD",
		publication = "doi:10.1371/journal.pone.0215749",
		project = "Agricultural Investments and Market Development Project (PIDMA)",
		design = "three surveys of maize fields in the 10 regions of Cameroon; 5 plots per field and 10 plants per plot",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "pest_incidence",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "maize-survey-database.csv"]
	r <- read.csv(f, fileEncoding="latin1")

	# 407 fields with 50 rows, and 13 fields with one row
	single <- is.na(r$Plot)
	field <- cumsum(single | (r$Plot %in% 1 & r$Plant_no == 1))
	r1 <- r[!duplicated(field), ]

	date <- as.Date(r1$Date, "%Y/%m/%d")
	i <- grepl("^[0-9]+/[0-9]+/2017$", r1$Date)
	date[i] <- as.Date(r1$Date[i], "%d/%m/%Y")
	# year/day/month
	i <- (r1$Survey == "II" & grepl("^albe", r1$Sampler, ignore.case=TRUE) & grepl("^2017/[0-9]+/6$", r1$Date)) | r1$ID == 19051
	date[i] <- as.Date(r1$Date[i], "%Y/%d/%m")
	date[r1$ID == 4701] <- as.Date("2017-09-12")

	region <- c("Adamawa" = "Adamaoua", "Centre" = "Centre", "East" = "Est", "Far North" = "Extrême-Nord",
		"Littoral" = "Littoral", "North" = "Nord", "Northwest" = "Nord-Ouest", "South" = "Sud",
		"Southwest" = "Sud-Ouest", "West" = "Ouest")

	village <- trimws(r1$Village)
	village[village %in% c("", "0", "/")] <- NA

	d <- data.frame(
		record_id = 1:nrow(r1),
		plot_id = as.character(1:nrow(r1)),
		country = "Cameroon",
		adm1 = region[trimws(r1$Region)],
		location = carobiner::fix_name(village, "title"),
		latitude = r1$latitude,
		longitude = r1$longitude,
		elevation = r1$elevation,
		geo_from_source = TRUE,
		geo_uncertainty = NA,
		geo_source = NA,
		date = as.character(date),
		planting_date = as.character(date - r1$age_day),
		crop = "maize",
		yield_part = "grain",
		field_size = r1$FieldSize_sqrm / 10000,
		stress = "pests",
		on_farm = TRUE,
		is_survey = TRUE
	)

	# latitude is in the longitude column, and longitude in the elevation column
	i <- r1$ID %in% c(10201, 11101)
	d$latitude[i] <- r1$longitude[i]
	d$longitude[i] <- r1$elevation[i]
	d$elevation[i] <- NA
	# one degree off compared to the nearby fields (Santa, Pouma and Foumbot)
	i <- r1$ID %in% c(6901, 9251)
	d$latitude[i] <- d$latitude[i] + 1
	i <- r1$ID == 19501
	d$longitude[i] <- d$longitude[i] - 1
	# as in the other fields in Eyanchang
	i <- r1$ID == 7501
	d$longitude[i] <- 9.2371
	d$geo_from_source[i] <- FALSE
	d$geo_uncertainty[i] <- 3000
	d$geo_source[i] <- "other fields in the village"
	i <- r1$ID == 201
	d$latitude[i] <- 3.4668
	d$longitude[i] <- 11.5504
	d$geo_from_source[i] <- FALSE
	d$geo_uncertainty[i] <- 3000
	d$geo_source[i] <- "other fields in the village"
	i <- r1$ID == 8551
	d$latitude[i] <- 4.95
	d$longitude[i] <- 9.94
	d$geo_from_source[i] <- FALSE
	d$geo_uncertainty[i] <- 10000
	d$geo_source[i] <- "LLM memory"

	v <- tolower(trimws(r1$Variety))
	color <- c("blanche" = "white", "blanc" = "white", "white" = "white", "jaune" = "yellow", "yellow" = "yellow",
		"kasai(yellow)" = "yellow", "red" = "red", "rouge" = "red", "mixed" = "mixed",
		"blanche/jaune" = "white;yellow", "yellow/white" = "white;yellow")
	d$grain_color <- color[v]
	variety <- c("local" = "local", "tout venant" = "local", "acro06tzl" = "ACR06TZL", "cha001" = "CHA001",
		"chi002/chi001a" = "CHI002;CHI001A", "cms" = "CMS", "cms 8501" = "CMS 8501", "cms8501" = "CMS 8501",
		"cms 8704" = "CMS 8704", "cms8704" = "CMS 8704", "kasai(yellow)" = "Kasai", "kassai" = "Kasai",
		"kasimira" = "Kasimira", "pana" = "Pannar", "panar" = "Pannar", "pannae" = "Pannar", "pannar" = "Pannar",
		"pva sync" = "PVA Syn C", "pvasyn6" = "PVA Syn6", "shaba" = "Shaba", "swedq" = "swedq")
	d$variety <- variety[v]

	s <- tolower(trimws(r1$Seed_source))
	d$seed_source <- NA
	d$seed_source[s %in% c("marche", "marché", "market", "maeche", "seed store", "agric post", "agric kumba")] <- "market"
	d$seed_source[s %in% c("self", "propre", "maison", "réc préc")] <- "own"
	d$seed_source[s %in% c("irad", "iita")] <- "research institute"
	d$seed_source[s %in% c("minader", "mideno", "medino", "pidma", "sewda")] <- "government"
	d$seed_source[s == "cooperative"] <- "cooperative"
	d$seed_source[s %in% c("producers", "productors")] <- "other farmers"

	# pesticides
	product <- gsub(", star", " star", tolower(trimws(r1$product)))
	product <- lapply(strsplit(product, "[/,;]"), trimws)
	n <- lengths(product)
	brand <- data.frame(field = rep(seq_along(n), n), name = unlist(product))
	herbicide <- c("gramazone" = "paraquat dichloride", "herbicide (gramazone)" = "paraquat dichloride", "herbimaïs" = "unknown", "antimais" = "unknown")
	fungicide <- c("pencozeb 80wp" = "mancozeb", "monchamp 72wp" = "metalaxyl;mancozeb")
	insecticide <- c(
		"caïman" = "emamectin benzoate", "caiman" = "emamectin benzoate", "caïman b" = "emamectin benzoate",
		"caiman b" = "emamectin benzoate", "emacot" = "emamectin benzoate", "emamectin benzoate" = "emamectin benzoate",
		"cigogne" = "cypermethrin", "cigogne 360" = "cypermethrin", "la cigogne" = "cypermethrin",
		"cypercal" = "cypermethrin", "cypercal 2" = "cypermethrin", "cypercot" = "cypermethrin",
		"dusban" = "chlorpyrifos", "piriforce" = "chlorpyrifos", "chlorot 480ec" = "chlorpyrifos",
		"pyramine" = "chlorpyrifos", "pynfose" = "chlorpyrifos",
		"furadan" = "carbofuran", "marshal" = "carbosulfan", "tiodan" = "endosulfan", "bomec 18 ec" = "abamectin",
		"k-optimal" = "acetamiprid;lambda-cyhalothrin", "k optimal" = "acetamiprid;lambda-cyhalothrin",
		"k-optimal  lamdacythrinet" = "acetamiprid;lambda-cyhalothrin", "optimal" = "acetamiprid;lambda-cyhalothrin",
		"pacha" = "acetamiprid;lambda-cyhalothrin", "lamida gold" = "imidacloprid;lambda-cyhalothrin",
		"kohinor star" = "imidacloprid", "gamalin" = "lindane", "wood ash" = "wood ash"
	)
	brand$insecticide <- insecticide[brand$name]
	brand$herbicide <- herbicide[brand$name]
	brand$fungicide <- fungicide[brand$name]
	i <- is.na(brand$insecticide) & is.na(brand$herbicide) & is.na(brand$fungicide)
	brand$insecticide[i] <- "unknown"
	used <- tolower(trimws(r1$Pesticide)) %in% c("yes", "oui")
	brand <- brand[used[brand$field], ]

	for (v in c("insecticide", "herbicide", "fungicide")) {
		b <- brand[!is.na(brand[[v]]), ]
		p <- tapply(b[[v]], b$field, function(x) paste(sort(unique(unlist(strsplit(x, ";")))), collapse=";"))
		p <- as.vector(p[as.character(d$record_id)])
		# yes, but without a product
		if (v == "insecticide") p[used & !(d$record_id %in% brand$field)] <- "unknown"
		d[[paste0(v, "_used")]] <- !is.na(p)
		d[[paste0(v, "_product")]] <- ifelse(is.na(p), "none", p)
	}
	freq <- tolower(trimws(r1$Freq_month))
	freq[!d$insecticide_used | freq %in% c("", "0", "monchamp")] <- NA
	freq[freq == "twice a week"] <- "twice per week"
	freq[freq == "one every 3 weeks"] <- "every 3 weeks"
	freq[freq == "every two weeks"] <- "every 2 weeks"
	freq[freq == "one month"] <- "monthly"
	d$insecticide_frequency <- freq

	# the product is sometimes in the first column
	fert <- tolower(paste(r1$Fertilizer, r1$product.1))
	npk <- grepl("[0-9]+[: -][0-9]+[: -][0-9]+", fert)
	urea <- grepl("urea|uree|urée", fert)
	type <- paste0(ifelse(npk, "NPK;", ""), ifelse(urea, "urea;", ""), ifelse(grepl("sulphate", fert), "sulphate;", ""),
		ifelse(grepl("agrovert", fert), "unknown;", ""))
	type <- gsub(";$", "", type)
	d$foliar_fertilizer_used <- grepl("foliar", fert)
	d$OM_type <- ifelse(grepl("fiente", fert), "poultry manure", ifelse(grepl("manure", fert), "farmyard manure", NA))
	yes <- grepl("yes|oui|inconu", fert)
	no <- grepl("^ *(no|non) ", fert) & type == ""
	type[type == "" & yes & is.na(d$OM_type)] <- "unknown"
	type[type == "" & (no | !is.na(d$OM_type))] <- "none"
	type[type == ""] <- NA
	d$fertilizer_type <- type
	d$fertilizer_used <- type != "none"
	d$OM_used <- ifelse(is.na(d$OM_type), NA, TRUE)
	d$foliar_fertilizer_used[is.na(type)] <- NA
	d$N_fertilizer <- d$P_fertilizer <- d$K_fertilizer <- ifelse(d$fertilizer_used, NA, 0)

	# French and English names of plants
	plants <- c("agrume" = "citrus", "agrumes" = "citrus", "citron" = "citrus", "citronier" = "citrus", "pamplemousse" = "citrus",
		"orchard (avocado" = "avocado", "avocado" = "avocado", "arachide" = "groundnut", "arachides" = "groundnut",
		"arachid" = "groundnut", "groundnut" = "groundnut", "groundnuts" = "groundnut", "groundnots" = "groundnut",
		"african nightshade" = "african nightshade", "banana" = "banana", "banane" = "banana", "bean" = "common bean",
		"beans" = "common bean", "ean" = "common bean", "haricot" = "common bean", "cacao" = "cocoa", "cocoa" = "cocoa",
		"caffee" = "coffee", "caffea" = "coffee", "coffee" = "coffee", "canne à sucre" = "sugarcane", "canne àsucre" = "sugarcane",
		"sugar cane" = "sugarcane", "carrot" = "carrot", "cassava" = "cassava", "manioc" = "cassava", "manios" = "cassava",
		"choux" = "cabbage", "coconut" = "coconut", "colocasia" = "taro", "colocacia" = "taro", "colocacsia" = "taro",
		"macabo" = "tannia", "cocoyam" = "taro", "cocyam" = "taro", "conconbre" = "cucumber", "cucumber" = "cucumber",
		"coton" = "cotton", "cowpea" = "cowpea", "niébé" = "cowpea", "curcubit" = "pumpkin", "curcubits" = "pumpkin",
		"curcubite" = "pumpkin", "curcubits (egussi" = "melon", "egg plant" = "eggplant", "gombo" = "okra", "okra" = "okra",
		"goyavier" = "guava", "igname" = "yam", "yam" = "yam", "jutemallow" = "jute mallow", "legume" = "vegetable",
		"legumes" = "vegetable", "maize" = "maize", "mais" = "maize", "maïs" = "maize", "manguier" = "mango", "mangoes" = "mango",
		"mil" = "millet", "oignon" = "onion", "oigno" = "onion", "oil palm" = "oil palm", "oilpalm" = "oil palm",
		"palmier" = "oil palm", "plamier" = "oil palm", "oseille" = "roselle", "oseille de guinée" = "roselle",
		"oscille ouirée" = "roselle", "foléré" = "roselle", "papaya" = "papaya", "papaye" = "papaya",
		"patate" = "sweetpotato", "pattate" = "sweetpotato", "sweet potato" = "sweetpotato", "sweet potatoe" = "sweetpotato",
		"pepper" = "pepper", "poivron" = "bell pepper", "plantain" = "plantain", "plum trees" = "plum", "plum" = "plum",
		"poids de terre" = "bambara groundnut", "potato" = "potato", "potatoe" = "potato", "riz" = "rice", "salade" = "lettuce",
		"soybean" = "soybean", "tomate" = "tomato", "tomato" = "tomato", "vernonia" = "bitter leaf", "water melon" = "watermelon")
	vegetation <- c("foret" = "forest", "forest" = "forest", "forêt" = "forest", "savane" = "savanna", "mangrove" = "mangrove",
		"penicetum" = "Pennisetum purpureum", "pennisetum purpureum" = "Pennisetum purpureum", "purpureum" = "Pennisetum purpureum",
		"elephant grass" = "Pennisetum purpureum", "elephant grasses" = "Pennisetum purpureum",
		"thitonia" = "Tithonia", "tithonia" = "Tithonia", "chromolaena odorata" = "Chromolaena odorata",
		"chromolena odorata" = "Chromolaena odorata", "chromolaina odorata" = "Chromolaena odorata", "chromolena" = "Chromolaena odorata",
		"imperata cylindrica" = "Imperata cylindrica", "imperat cylindrica" = "Imperata cylindrica",
		"pannicum maximum" = "Panicum maximum", "p. maximum" = "Panicum maximum", "ageratum" = "Ageratum", "mimosa" = "Mimosa", "mimusa" = "Mimosa",
		"mucuna" = "Mucuna", "eucalyptus" = "Eucalyptus", "eucamyptus" = "Eucalyptus", "nimier" = "neem",
		"grasses" = "grass", "graases" = "grass", "herbes" = "grass", "weed" = "weeds")

	inside <- tolower(trimws(r1$Within_Field_veg))
	x <- strsplit(inside, "[/,;.)]| et | and |(?<=manioc) ", perl=TRUE)
	x <- sapply(x, function(i) paste(sort(setdiff(plants[trimws(i)], c("maize", NA))), collapse=";"))
	x[x == ""] <- NA
	# only weeds, or nothing
	x[is.na(x) & !(inside %in% c("", "/"))] <- "none"
	d$intercrops <- x

	x <- strsplit(tolower(paste(r1$SurrVege, r1$Surrounding_Vege2, sep=";")), "[/,;.)]")
	x <- sapply(x, function(i) paste(sort(setdiff(c(plants, vegetation)[trimws(i)], NA)), collapse=";"))
	x[x == ""] <- NA
	d$surrounding_vegetation <- x

	stage <- c("veg" = "vegetative", "flo" = "flowering", "tas" = "tasseling")[tolower(trimws(r$maize_dev._stage))]
	r$Dia_cm[!grepl("[0-9]", r$Dia_cm)] <- NA
	diameter <- as.numeric(r$Dia_cm)
	diameter[diameter > 5] <- NA
	enemies <- gsub(", ", ";", tolower(trimws(r$nat_en)))
	enemies[enemies == ""] <- NA
	enemies[enemies == "0"] <- "none"

	dd <- data.frame(
		record_id = field,
		plot_id = as.character(r$Plot),
		plant_number = ifelse(single, NA, r$Plant_no),
		plants_sampled = ifelse(single, 50, 1),
		growth_stage = stage,
		stem_diameter = diameter,
		natural_enemies = enemies
	)
	dd <- rbind(
		data.frame(dd, pest_species = "Spodoptera frugiperda", pest_incidence = r$FAW),
		data.frame(dd, pest_species = "stem borer", pest_incidence = r$stem_borer)
	)
	dd <- dd[!is.na(dd$pest_incidence), ]

	carobiner::write_files(path, meta, d, long = dd, issues = issues, notes = notes)
}
