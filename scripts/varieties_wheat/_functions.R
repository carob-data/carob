
# to do: extract more variables of interest. 
# not yet included from raw$Trait.name
# AGRONOMIC_SCORE, SELECTED_CHECK_MARK, LODGING_PERCENT_HARVESTED_AREA, TEST_WEIGHT, YRWarriorRace, SPIKE_LENGTH, GERMINATION_%, CHLOROPHYLL, GRAIN_PROTEIN, Normalized Difference Vegetation Index, GRAIN APPEARANCE SCORE, PHENOL REACTION SCORE, Canopy Temperature, ABOVE_GROUND_BIOMASS, TILLERS BY METER, GRAINS/SPIKE, TILLERS BY M2, SPIKES_M2, GLUTEN_CONTENT, GRAIN_MOISTURE, SEDIMENTATION_INDEX "EMERGENCE_DELAY_BY_DRY_SEED_BED", "FOLIAR_DISEASE_DEVELOPMENT" "FROST_DAMAGE_SPIKE"  # "INSECT_DAMAGE" "LENGTH_OF_ROWS_HARVESTED" "LODGING"  "NO_OF_ROWS_HARVESTED"    "OTHER_CHEMICAL(S)"[37] "OTHER_COMMENTS_AND_OBSERVATIONS" "OTHER_MICRONUTRIENT_TOXICITY/DEFICIENCY_Y/N"   "ROOT_DISEASE_DEVELOPMENT"  "SOIL_ALUMINIUM_TOXICITY"    "SPACE_BTN_ROWS_HARVESTED"  "SPIKE_DISEASE_DEVELOPMENT"  "WEATHER_COMMENTS"           "WEED_PROBLEM"  "YIELD_FACTOR"  "LODGING"  


proc_wheat <- function(ff) {

# not yet used
#	fgeno <- ff[basename(ff) == "29 HRWYT_Genotypes_Data.xls"]
#	fgrn <- ff[basename(ff) == "29 HRWYT_GrnYld.xls"]
#	geno <- read.csv(fgeno, sep = "\t")
#	grn <- read.csv(fgrn, sep = "\t")
# MeanVal, empty field books, germplasm DOI tables, and nursery archives are not read.

	fenv <- ff[grep("EnvData.xls", basename(ff))]
	floc <- ff[grep("Loc_data.xls", basename(ff))]
	fraw <- ff[grep("RawData.xls", basename(ff))]

	if (carobiner::is_excel(floc)) {
		loc <- carobiner::read.excel(floc)
		if (basename(fraw) %in% c("30TH IBWSN_RawData.xlsx", "31ST IBWSN_RawData.xlsx", "7HRWSN_RawData.xlsx", "4HRWYT_RawData.xlsx", "5HRWYT_RawData.xlsx", "4TH HTWYT_RawData.xlsx", "5TH HTWYT_RawData.xlsx")) {
			suppressWarnings(raw <- carobiner::read.excel(fraw, na=c("", "-")))
		} else {
			raw <- carobiner::read.excel(fraw, na=c("", "-", "."))
		}
		env <- carobiner::read.excel(fenv)
		colnames(raw) <- gsub(" ", ".", colnames(raw))
		colnames(env) <- gsub(" ", ".", colnames(env))
	} else {
		loc <- read.csv(floc, sep = "\t", fileEncoding = "latin1")
		raw <- read.csv(fraw, sep = "\t", fileEncoding = "latin1")	
		env <- read.csv(fenv, sep = "\t", fileEncoding = "latin1")
	}

	# 'Cid', 'Sid', 	
	vars <- c( 'Trait.name', 'Value', 'Trial.name', 'Loc_no', 'Country', 'Loc_desc', 'Cycle', 'Gen_name', 'Rep', 'Plot')
	raw <- raw[, vars]

	raw$Value <- trimws(raw$Value)
	raw$Value[raw$Value %in% c("-", ".", "", "NORMAL", "SPARSE", "MIX", "DENSE")] <- NA
	raw$Value[grep("\\+|\\*|-|B|R", raw$Value)] <- NA   
	raw$Value[raw$Value == "FALSE"] <- 0
	raw$Value <- as.numeric(raw$Value)
	raw <- raw[!(is.na(raw$Trait.name) | is.na(raw$Value)), ]

	i <- colSums(!is.na(raw))
	raw <- raw[, i > 0]
	for (v in vars[-c(1:2)]) {
		if (!is.null(raw[[v]])) {
		# for aggeregate cannot have NAs
			raw[[v]][is.na(raw[[v]])] <- -99
		}
	}

	raw <- aggregate(Value ~ ., data=raw, mean, na.rm=FALSE)
	##i <- match(c("Trait.name", "Trial.name"), names(raw))
	
	vars <- vars[vars %in% colnames(raw)]
	raw <- reshape(raw, idvar=vars[-c(1:2)], timevar = "Trait.name", direction = "wide")
	colnames(raw) <- gsub("Value.","", colnames(raw))

	loc$latitude <- loc$Lat_degress + loc$Lat_minutes / 60 
	loc$longitude <- loc$Long_degress + loc$Long_minutes / 60 
	
	W <- grep("W", loc$Longitud, ignore.case=TRUE)
	loc$longitude[W] <- -loc$longitude[W]
	S <- grep("S", loc$Latitud, ignore.case=TRUE)
	loc$latitude[S] <- -loc$latitude[S]
	
	# Merge raw and loc tables to get latlon variables
	raw <- merge(raw, loc[, c("Loc_no", "longitude", "latitude")], by ="Loc_no", all.x = TRUE)

	envvars <- c('Trait.name', 'Value', 'Trial.name', 'Loc_no', 'Country', 'Cycle')
	env <- unique(env[,envvars])
	# take the first in case of duplicates
	env <- aggregate(Value ~ ., data=env, \(i) i[1])
	env <- reshape(env, idvar=envvars[-c(1:2)], timevar = "Trait.name", direction = "wide")
	colnames(env) <- gsub("Value.","", colnames(env))

	r <- merge(raw, env, by = c("Country", "Loc_no", "Trial.name", "Cycle"), all.x = TRUE)
	colnames(r) <- tolower(colnames(r))
	
	r <- r[!grepl("null", r$country, ignore.case=TRUE), ]

	
	d <- data.frame(
		crop = "wheat",
		yield_part = "grain",
		on_farm = FALSE,
		is_survey = FALSE,
		trial_id = r$trial.name,
		country = carobiner::fix_name(r$country, "title"),
		location = gsub(" - ", ", ", r$loc_desc),
		rep = as.integer(r$rep),
		variety_code = r$gen_name,
		longitude = r$longitude,
		latitude = r$latitude
	)
	

	if (!is.null(r$grain_yield)) d$yield = as.numeric(r$grain_yield) * 1000
	if (!is.null(r$sowing_date)) {
		d$planting_date = as.Date(r$sowing_date, "%b %d %Y")
	} else {
		d$planting_date <- NA
	}
	
	d$variety_code[d$variety_code == ""] <- NA
	
	if (!is.null(r$precipitation_on_crop)) {
		d$rain <- as.numeric(r$precipitation_on_crop)
	}
	if (!is.null(r$estimate_of_total_water_applied_by_irrigation)) {
		d$irrigation_amount <- as.numeric(r$estimate_of_total_water_applied_by_irrigation)
	}
	irn1 <- r$number_pre_sowing_irrigations
	irn2 <- r$number_post_sowing_irrigations
	if (!is.null(irn1) | !is.null(irn2)) {
		if (is.null(irn1)) irn1 <- 0
		if (is.null(irn2)) irn2 <- 0
		d$irrigation_number <- as.integer(irn1) + as.integer(irn2)
		d$irrigation_number[d$irrigation_number > 50] <- NA
	}
	
	if (!is.null(r$emergence_date)) {
		d$emergence_date <- as.character(as.Date(r$emergence_date, "%b %d %Y"))
	}

	if (!is.null(r$harvest_starting_date)) {
		d$harvest_date <- as.Date(r$harvest_starting_date, "%b %d %Y")
	} else if (!is.null(r$harvest_finishing_date)){
		d$harvest_date <- as.Date(r$harvest_finishing_date, "%b %d %Y")
	}
	
	d$heading_days <- r$days_to_heading
	if (!is.null(d$harvest_date)) {
		if (!is.null(d$heading_days)) {
			d$heading_days[d$heading_days == 0] <- NA
			season <- as.numeric(d$harvest_date - d$planting_date)	
			h <- which((d$heading_days > 150) & (d$heading_days > (season + 15)))
			d$heading_days[h] <- NA
		}
		d$harvest_date <- as.character(d$harvest_date)
	}
	d$planting_date <- as.character(d$planting_date)
	i <- is.na(d$planting_date)
	d$planting_date[i] <- as.character(r$cycle[i])

	d$maturity_days <- r$days_to_maturity
		
	if (is.null(r$irrigated))  {
		d$irrigated <- as.logical(NA)	
	} else {
		# should look for yes?
		d$irrigated <- tolower(r$irrigated) == "yes"
	}

	if (is.null(r$space_btn_rows_sown)) {
		d$row_spacing <- as.numeric(NA)	
	} else {
		d$row_spacing <- as.numeric(r$space_btn_rows_sown)
		d$row_spacing[d$row_spacing == 0] <- NA
	}


#chile, gm, sesbania, jhanttar, melon
 
	m <- matrix(byrow=TRUE, ncol=2, c(
		"amaranthus caudatus", "foxtail amaranth",
		"buck wheat", "buckwheat",
		"bw", NA,
		"brassica", NA, # perhaps add brassica to crops?
		"cruciferas", NA,
		"rough pro", NA, 
		"zallon", NA,
		"jumcean", NA,
		"intercroping", NA,
		"feet ollowed by mu", NA,	
		"feet followed by mu", NA,
		"no crop", "none",
		"beans, cow peas", "common bean;cowpea",
		"ajos", "garlic",
		"ajo", "garlic",
		"alfa alfa", "lucerne",
		"alfalfa", "lucerne",
		"gorsyhium hirsulu", "cotton",
		"g-hirtusum", "cotton",
		"algodon", "cotton",		
		"algodón", "cotton",
		"algodonero", "cotton",			  
		"algodaon", "cotton",
		"alubias", "common bean",
		"allium cepa", "onion",
		"amaranto", "amaranth",
		"amaranthus", "amaranth",
		"arvejas para congelado", "pea",
		"arveja", "pea",
		"vicia-aven", "oats;vetch", 
		"avena+vici", "oats;vetch", 
		"avena+vicia", "oats;vetch", 
		"avena + vicia", "oats;vetch", 
		"avena-vicia", "oats;vetch",
		"avena vicia", "oats;vetch", 
		"avena / vicia", "oats;vetch", 
		"avena", "oats",
		"avena sativa", "oats",
		"baira", "pearl millet",
		"bajra", "pearl millet",
		"bajwa", "pearl millet",
		"pearl millet", "pearl millet",
		"pearl-mill", "pearl millet",
		"beans&potatoes", "common bean;potato",
		"potato and rapeseed", "potato;rapeseed",
		"beet", "sugar beet",
		"berseem (fodder)", "berseem clover",
		"berseen", "berseem clover",
		"egyption", "berseem clover",
		"trifolium alexandrinum", "berseem clover",
		"blend", NA,
		"b napus", "rapeseed",		
		"b. napus", "rapeseed",		
		"nape seed", "rapeseed",		
		"brasica napus", "rapeseed",
		"rape-seed", "rapeseed",
		"cartamo", "safflower",
		"carthamus t.", "safflower",
		"canola", "rapeseed",
		"cebada", "barley",
		"hordeum vulgare", "barley",
		"cebolla", "onion",
		"ceral", "cereal",
		"cereals", "cereal",
		"cereal (magi)", "cereal",  #ragi?
		"cereal (mayil)", "cereal", #rice?
		"ceareals", "cereal",
		"cereales", "cereal",
		"cicer arietinum", "chickpea",
		"cicer  arietinum", "chickpea",
		"check pea", "chickpea",
		"checkpea", "chickpea",
		"chick pen", "chickpea",
		"chick pea", "chickpea",
		"chikpea", "chickpea",
		"chickpean", "chickpea",
		"chick-pea", "chickpea",
		"chile", "chili pepper",
		"chocho", "tarwi",		
		"clasterbean", "guar", 
		"clusterbean", "guar", 
		"clasverbeen", "guar", 
		"claslerbeen", "guar",  # cluster bean	
		"cyamopsis letraqonoloba", "guar", 
		"cyomipsis spps.", "guar", 
		"cyonopsis", "guar", 
		"coe pea", "cowpea", 
		"cow peas", "cowpea",
		"cojenus", "pigeon pea", 
		"cojanus", "pigeon pea", 
		"cojenus cojon", "pigeon pea", 
		"cajones", "pigeon pea",
		"pegion pea", "pigeon pea",		
		"compositea", NA, 
		"compositae", NA, 
		"corn", "maize",
		"maize cerial", "maize",
		"costan", "cotton",
		"sugar  beet-maize", "sugar beet; maize",	
		"cotton/vegetable", "cotton; vegetable",
		"cotlon", "cotton",
		"cottan", "cotton",
		"cottoon", "cotton",
		"cowpeas", "cowpea",
		"cow pea", "cowpea",
		"crototeria (abono verde)", "crotalaria", 		
		"crototeria", "crotalaria",
		"dehneha", NA,
		"durum wheat", "durum wheat",
		"t.aestivum", "wheat",
		"bread wheat", "wheat",
		"trigo hari", "wheat",
		"weed free fallow", "none",
		"fellow", "none",		
		"fallow", "none",
		"weedy fallow", "none",
		"fallowed", "none",
		"fababean", "faba bean",
		"faba been", "faba bean",
		"faba vulgaris", "faba bean",
		"fabaceae", "faba bean",
		"vicia faba", "faba bean",
		"legume: faba bean", "faba bean",
		"legume, faba bean", "faba bean",
		"vicia faba", "faba bean", 
		"faba vulgaris, vicia faba", "faba bean", 
		"fababeen", "faba bean", 
		"fabae bean", "faba bean", 
		"faba vulgaris", "faba bean", 
		"vicia laba", "faba bean",
		"vecia faba", "faba bean", 
		"habas", "faba bean",	
		"pisum sativm", "pea",
		"pistivum", "pea",
		"field peas", "pea",
		"peas barby blend", "pea",
		"field bean", "lablab",
		"field beans", "lablab",
		"pulses (faba bean and field pea)", "faba bean;pea", 
		"soja y poroto", "soybean;common bean",
		"fodder", "forage legume",
		"food legumes", "legume",
		"food legume", "legume",
		"leguminuos", "legume",
		"legums", "legume",
		"p. / legume", "legume",
		"frijol-mai", "common bean;maize",
		"legums.", "legume",
		"frijol", "common bean",
		"g. hirsutum", "cotton",
		"grasses", "forage legume",
		"green manuity", "green manure",
		"guisante", "pea",
		"maricot bean", "common bean",
		"haricot bean", "common bean",
		"chaincha", "common bean", #chaucha
		"beans", "common bean",
		"dry bean", "common bean",		
		"irish potato", "potato",
		"posoto", "potato",
		"lablab (legume)", "lablab",
		"lab.lab", "lablab",
		"lab-lab", "lablab",
		"lablab purpureus (cover crop)", "lablab",
		"lablab purpureus", "lablab",		
		"leaves vegetable followed by maize", "vegetable; maize",
		"lechuga", "lettuce",
		"legumes", "legume", 
		"legume", "legume",
		"leguminous", "legume",
		"leguminosa", "legume",
		"leguminosas", "legume",
		"leguminosae", "legume",
		"lentils", "lentil",
		"lino", "flax",
		"linseed", "flax",
		"lolium", "rye grass",
		"rye cover", "rye",
		"lupins", "white lupin",
		"lupinus albus", "white lupin",
		"lupino", "white lupin", #?
		"granpea", "grass pea",
		"grasspea", "grass pea",		
		"gramineae", "maize; rice",
		"areen manure", "green manure", 
		"green manude", "green manure", 
		"green maneme", "green manure", 
		"gree manure", "green manure", 
		"green manuring", "green manure", 
		"greem manure", "green manure", 
		"green manwe", "green manure", 
		"green manwere", "green manure",
		"green mamure", "green manure", 		
		"green mamude", "green manure", 
		"green monming", "green manure", 
		"grundnut", "groundnut",		
		"g'nut", "groundnut",		
		"ground nut", "groundnut",
		"ground nuts", "groundnut",
		"peanut (arachis)", "groundnut",				
		"main season", NA, 
		"maize", "maize", 
		"maiz/soja", "maize; soybean",
		"maiz", "maize",
		"maiz fodder", "maize",
		"maize (fodder)", "maize",
		"maíz", "maize",
		"zea mays l.", "maize",
		"zea mays", "maize",
		"maiz, bajo", "maize",
		"nung bean", "mung bean",
		"mung- pulses", "mung bean",
		"green gram", "mung bean",
		"green grame", "mung bean",
		"green grain", "mung bean",		
		"moung bean", "mung bean",
		"vigna radiata", "mung bean", 
		"vigra radiata", "mung bean", 
		"v. radiata moong", "mung bean", 	
		"vigra radiata", "mung bean", 		
		"maize,mung bean", "maize; mung bean",
		"maize-wheat", "maize; wheat",
		"maiz/papa", "maize;potato",
		"malinbean", NA,  # mung bean??
		"medcin plants", NA,
		"milicima aterrina", NA,
		"monsoon", "rice",
		"monsson rice", "rice",
		"munje wheat", "wheat",		
		"mung-pulses", "mung bean",
		"mung- pulse", "mung bean",
		"main baen", "mung bean", 
		"main bean", "mung bean", 
		"mung beans", "mung bean", 
		"mung baen", "mung bean", 
		"mung been", "mung bean", 
		"mung", "mung bean",
		"mustafara", NA,
		"mong bean", "mung bean",
		"moong bean", "mung bean",		
		"mong (v. radiata)", "mung bean",
		"mong", "mung bean",
		"moong", "mung bean",
		"moongbean", "mung bean",
		"munghean", "mung bean",
		"mungbeam", "mung bean",
		"mungbean", "mung bean",
		"mang bean", "mung bean",
		"mang beeb", "mung bean",
		"mangbean", "mung bean",
		"mann bean", "mung bean",
		"mandy seteria", "foxtail millet",
		"miaze", "maize",
		"o. sativa", 'rice',
		"oat", "oats", 
		"oilseed", "rapeseed", 
		"oliseed", "rapeseed", 
		"oil seed", "rapeseed",
		"oil crops", "rapeseed", 
		"oil crop", "rapeseed", 
		"palsan", "jute",
		"papa", "potato", 
		"papper crop", "pepper", 
		"patato", "potato",
		"potatoes", "potato",
		"potato and rape seed", "potato; rapeseed",
		"peas", "pea",
		"perco", NA,
		"pennisetum typhoides", "pearl millet",
		"pennisetum", "pearl millet",
		"peael millele", "pearl millet",
		"pearl mill", "pearl millet",
		"pearli miller", "pearl millet",
		"phacelia tanacetifolia", 'phacelia',
		"phaseolus vulgaris", "common bean",
		"phascows", "common bean", # maybe
		"pisum sativum", "pea",
		"pnlees", NA,
		"poroto", "common bean", 
		"pulsec", "pulse", 
		"pea for grain", "pea", 
		"pulses", "pulse", 
		"pulse", "pulse", 
		"pulse crop", "pulse", 		
		"purperureus", "lablab",
		"quinua", "quinoa", 
		"rape", "rapeseed",
		"rape seed", "rapeseed",
		"rape seat", "rapeseed",
		"raphanus spp", "radish",
		"raphanus spp.", "radish", 
		"rapha nus spp", "radish",
		"raphanus satirus l", "radish",
		"raphanus sativus l.", "radish",
		"aman rice", "rice",
		"aman rcie", "rice",		
		"cereal (rice)", "rice",
		"cereal  (rice)", "rice",		
		"upland ric", "rice",
		"lowland rice", "rice",
		"ric", "rice",
		"rice (cereals)", "rice",
		"rice-cereal", "rice",
		"rice, cereal", "rice",
		"rice seed production", 'rice',
		"rice/paddy", "rice",
		"rice/graimineae", "rice",
		"rice wheat", "rice;wheat",		
		"monsoon rice", "rice",
		"rice (cereal)", "rice",
		"cereal rice", "rice",
		"oryza sativa l.", "rice", 
		"oryza sativa", "rice",
		"o sativa", "rice",
		"paddy legume", "rice",
		"paddy", "rice",
		"paddy (rice)", "rice",
		"paady", "rice",
		"root", "root crop", 
		"saf flower", "safflower",
		"seaome", "sesame",		
		"dhaincha", "sesbania",
		"dantcha", "sesbania",
		"dencha", "sesbania",
		"dhencha", "sesbania",
		"gm, sesbania", "sesbania",
		"jhanttar", "sesbania",		
		"cesbania", "sesbania",
		"sesbania i", "sesbania",
		"sesbania indica", "sesbania",
		"sesbania sp.", "sesbania",
		"sesbaniasp", "sesbania",
		"sesbania\\", "sesbania",
		"sesbania aculeata", "sesbania",
		"sesbania as gm", "sesbania",
		"gm by sesbania", "sesbania",
		"serbania", "sesbania",
		"seed production", NA,
		"sinapis", "mustard",
		"siga", NA,
		"sogo", "sorghum",
		"sorgo", "sorghum", 
		"sorgo forr", "sorghum", 
		"sorgo forrage", "sorghum", 
		"sorgo forrajero", "sorghum", 		
		"forage sorghum", "sorghum", 
		"lagume crop(soyabean)", "soybean",
		"soja bean", "soybean",
		"glycin max", "soybean",
		"giycin max", "soybean",
		"sayabean", "soybean", 
		"soja beans", "soybean", 
		"soybean js-335", "soybean", 
		"soybean-js 335", "soybean", 
		"soy bean", "soybean", 
		"soybeans", "soybean", 
		"soybean", "soybean",
		"soyabean", "soybean",
		"soyabeen", "soybean",
		"soyabeam", "soybean",
		"soybea", "soybean",
		"soybaean", "soybean", 
		"soya beans", "soybean", 
		"soya bean", "soybean",
		"soyasean", "soybean",
		"soy bean", "soybean",
		"soybean (glycine max)", "soybean",
		"soy been", "soybean",
		"soya- oilseed", "soybean;oilseed",
		"soyabeans", "soybean",
		"sugar cane", "sugarcane",
		"sugar came", "sugarcane",
		"sugar beet-maize", "sugar beet; maize",
		"suger beet", "sugar beet",
		"sugar beet", "sugar beet",
		"sugerbeet", "sugar beet",
		"sugarr beets", "sugar beet",
		"sugar beat", "sugar beet",
		"sugor beet", "sugar beet",
		"sugar beattrefoil", "sugar beet",			
		"sija", "soybean",
		"soja", "soybean",
		"soja ciclo corto", "soybean",
		"soya", "soybean",
		"soyben", "soybean",
		"soya-oil seed", "soybean",
		"soya- oil seed", "soybean",
		"sunflover", "sunflower",
		"sunflower (helianthus annuus l)", "sunflower",
		"sunflower; compositae", "sunflower",
		"helianthus annuus", "sunflower",
		"helianthus annus", "sunflower",
		"girasol", "sunflower",
		"sun flower", "sunflower",		
		"sunhanp", "sunn hemp",
		"samhamp", "sunn hemp",
		"sannhemp", "sunn hemp",
		"sanphemp", "sunn hemp",
		"sandaemp", "sunn hemp",
		"sunnhamp", "sunn hemp",
		"sunhemo", "sunn hemp",
		"srunhemp", "sunn hemp",
		"sunhavop", "sunn hemp",
		"sunhemp (flax)", "sunn hemp",
		"sunhimp (flax)", "sunn hemp",
		"sun-hamp", "sunn hemp", 
		"sunhamp", "sunn hemp",
		"sunhamn", "sunn hemp", 
		"sun-hamp", "sunn hemp", 
		"sanhamp", "sunn hemp", 
		"sun hemp", "sunn hemp", 
		"sunnhemp", "sunn hemp", 
		"sunhimp", "sunn hemp", 
		"sunhamp", "sunn hemp",
		"sunhemp", "sunn hemp",
		"sunheop", "sunn hemp",
		"sumhemp", "sunn hemp",
		"sunhead", "sunn hemp",
		"sun heuf", "sunn hemp",
		"sunyhemp", "sunn hemp",
		"synhemp", "sunn hemp",
		"synheme", "sunn hemp",
		"symhemp", "sunn hemp",
		"super beat", "sugar beet",
		"sweet potatos", "sweetpotato",
		"sweet potatoes", "sweetpotato",
		"tramanrice", "rice",
		"trebol blanco", "white clover", 
		"trebol rojo", "red clover",
		"trifolium platense", "red clover", 		
		"trefoil", "clover",		
		"trefoil clover", "clover",		
		"trebol-soja", "clover; soybean",
		"trigo", "wheat", 
		"trigo harinero", "wheat",
		"trifolium alexandrium", "berseem clover", 
		"trifolium alexandium", "berseem clover", 
		"trifolium repens", "white clover", 
		"trifolim repens", "white clover", 
		"trifolium rpn", "white clover", 
		"trifolium ppn", "white clover", 
		"trypholium subterraneum", "subterranean clover",
		"triticale", "triticale",
		"triticum", "wheat",
		"t. aestivum", "wheat",
		"upland rice", "rice",
		"pulse (v. mungo)", "black gram", 		
		"urdbean (black gram)", "black gram",
		"urdbean", "black gram",
		"urdbean- pulses", "black gram",
		"urdbean-pulses", "black gram",
		"black-gram", "black gram",	
		"ves", "vetch",
		"beza", "vetch",
		"veza", "vetch",
		"vegetable", "vegetable",
		"vegateables", "vegetable",
		"water melon", "watermelon",
		"spring wheat", "wheat",			
		"weeds", "none",
		"cereal", "cereal", 		
		"beans", "common bean",
		"bean", "common bean",
		"onions", "onion",
		"vegetables", "vegetable",
		"mayz-nabo-trigo", "maize;turnip;wheat",
		"crop", NA)
	)

	if (is.null(r$use_of_field_specify_crop)) {
		d$previous_crop <- as.character(NA)	
	} else {
		prcrop <- trimws(gsub("\\s+", " ", tolower(r$use_of_field_specify_crop)))
		h <- cbind(1:nrow(r), match(prcrop, m[,1])) |> na.omit()
		prcrop[h[,1]] <- m[h[,2], 2]
		d$previous_crop <- prcrop
	}
	if (is.null(r$`1000_grain_weight`)) {
		d$seed_weight <- as.numeric(NA)	
	} else {
		d$seed_weight <- as.numeric(r$`1000_grain_weight`)
	}
	
	# Extract columns with NPK fertilizers
	fertfun <- function(x, v) {
		i <- grep(v, colnames(x))
		#if (length(i) == 0) return(cbind(NA, NA))
		rn <- x[,i,drop=FALSE]
		rn[rn==0] <- NA
		fert <- apply(rn, 1, \(i) sum(as.numeric(i), na.rm=T))
		test <- grepl("P2O5", colnames(rn))
		if (all(test)) {
			fert <- fert / 2.29
		} else if (any(test)) { stop("?") }
		test <- grepl("K2O", colnames(rn))
		if (all(test)) {
			fert <- fert / 1.21
		} else if (any(test)) { stop("?") }
		splits <- apply(rn, 1, \(i) sum(as.numeric(i) > 0, na.rm=T))
		cbind(fert, splits)
	}
	
	
	
	x <- fertfun(r, "fertilizer_%n")
	d$N_fertilizer <- x[,1]
	d$N_splits <- as.integer(x[,2])
	d$P_fertilizer <- fertfun(r, "fertilizer_%p")[,1]
	d$K_fertilizer <- fertfun(r, "fertilizer_%k")[,1]

#	d$fertilizer_used <- NA 
#	if (!is.null(r$fertilizer_applied))
	
	if (!is.null(r$soil_percent_organic_matter)) {
		d$soil_SOC <- as.numeric(r$soil_percent_organic_matter) * 0.58
		d$soil_SOC[d$soil_SOC == 0] <- NA
	}
	if (!is.null(r$soil_ph_actual_value)) {
		d$soil_pH <- as.numeric(r$soil_ph_actual_value)
		d$soil_pH[d$soil_pH == 0] <- NA
	}

	d$country[d$country== "Dem Rep of Congo"] <- "Democratic Republic of the Congo"
	d$country[d$country== "U A Emirates"] <- "United Arab Emirates"
	d$country[d$country== "Swaziland"] <- "Eswatini"
	d$country[d$country == "Bosnia"] <- "Bosnia and Herzegovina"
	d$country[d$country == "Viet Nam"] <- "Vietnam"


	# more could be done. But we should not keep ALL CAPS
	d$location <- carobiner::fix_name(d$location, "title")
	d$location <- gsub(" Ltd$", " LTD", d$location)

	d$geo_from_source <- TRUE
	d$geo_from_source[is.na(d$latitude)|is.na(d$longitude)] <- NA
	
	i <- which(d$location == "Aurangabad, Gangapur, Ajeet Seeds LTD")
	d$longitude[i] <- 75.0822
	d$latitude[i] <- 19.6927
	d$geo_from_source[i] <- FALSE
	
	i <- which(d$location == "Black Sea  A.R.I.")
	d$longitude[i] <- 36.4889
	d$latitude[i] <- 41.2335
	d$geo_from_source[i] <- FALSE

	i <- which(d$location == "Sanliurfa-Akcakale,  A.R.I")
	d$latitude[i] <- 36.72
	d$geo_from_source[i] <- FALSE

	i <- d$location == "Bagh-E-Zakherah Taloqan, Aria"
	d$longitude[i] <- 69.48988
	d$geo_from_source[i] <- FALSE

	i <- d$location == "Bardc, Quetta"
	d$latitude[i] <- 30.193
	d$geo_from_source[i] <- FALSE

	i <- which(d$location == "Exp.Farm Kasapa, U.Lubumbashi")
	d$location[i] <- "Exp. Farm Kasapa, University of Lubumbashi"
	d$longitude[i] <- 27.4144
	d$latitude[i] <- -11.5657
	d$geo_from_source[i] <- FALSE

	i <- which(d$location == "Lyamungo")
	d$longitude[i] <- 37.249
	d$latitude[i] <- -3.248
	d$geo_from_source[i] <- FALSE

	i <- grep("Karaj", d$location)
	d$latitude[i] <- 35.802
	d$geo_from_source[i] <- FALSE

	i <- (d$location == "Giza Res. Inst." & d$latitude == 31.00) |
			(d$location == "Cairo-Kalobia-Giza" & round(d$latitude,2) == 30.03)	
	
	d$latitude[i] <- 31.1922
	d$longitude[i] <- 30.0247 
	d$geo_from_source[i] <- FALSE
	
	i <- d$country == "Turkey" & d$location == "Ankara Universty Haymana" & d$longitude == 33
	d$latitude[i] <- 39.43111 # https://en.wikipedia.org/wiki/Haymana
	d$longitude[i] <- 32.49556
	d$geo_from_source[i] <- FALSE

	i <- d$country == "Iraq" & d$location == "Al-Tuwaitha" & d$longitude == 45
	d$latitude[i] <- 33.1995 # https://bamwor.com/en/countries/iraq/cities/qaryatattuwaythah
	d$longitude[i] <- 44.5119
	d$geo_from_source[i] <- FALSE
	
	i <- d$country == "Iran" & d$location == "Kelardasht Cereal Res." & d$longitude == 50
	d$latitude[i] <- 36.4833 # google
	d$longitude[i] <- 51.1
	d$geo_from_source[i] <- FALSE
	
	i <- d$country == "Zambia" & d$location == "Malashi-Mpika" & d$longitude == 31
	d$latitude[i] <- -11.78333 # from other records in this group
	d$longitude[i] <- 31.45 
	d$geo_from_source[i] <- FALSE

# other stations with 0 minutes in latitude or longitude 
# Wheat Testing Station, BARI (Bangladesh; 25N 89E), Kulumsa, Misurata, Ain Nzagh and Gachsaran (Gachsaran longitude 50E may be ~80 km west of the actual station).


  # coordinates with 0 minutes in source become whole degrees; may be missing minutes (up to ~1 degree ~ 111 km)
  #d$geo_uncertainty <- as.numeric(NA)
  #i <- which(d$latitude %% 1 == 0 | d$longitude %% 1 == 0)
  #d$geo_uncertainty[i] <- 111000
  
	tolow <- function(x) if (is.null(x)) NULL else tolower(x)

	d$plant_height <- r$plant_height
	d$sterility_index <- r$sterility_index		
	d$bird_damage <- tolow(r$bird_damage)
	d$hail_damage <- tolow(r$hail_damage)
	d$soil_type <- tolow(r$soil_clasification)
	if (!is.null(r$soil_aluminium_toxicity)) d$soil_aluminium_toxicity <- tolower(r$soil_aluminium_toxicity) == "yes"

	d$sterility_index <- r$sterility_index
	d$grain_Fe <- r$feconcentration
	d$grain_Zn <- r$znconcentration
	d$weed_species <- tolow(r$major_weed_species)

	if (!is.null(r$fungicide)) d$fungicide_used <- tolower(r$fungicide) == "yes"
	if (!is.null(r$pesticide)) d$insecticide_used <- tolower(r$pesticide) == "yes"
	if (!is.null(r$herbicide)) d$herbicide_used <- tolower(r$herbicide) == "yes"
	d$herbicide_damage <- tolow(r$herbicide_damage)
	
	clean_product <- function(x) {
		if (!is.null(x)) {
			x <- gsub(" and | \\+ |, | - | y | amd ", ";", tolower(x))
			x <- gsub("  ", " ", x)
		}
		x
	}
	
	#d$herbicide_product <- clean_product(r$`herbicide_product(s)`)	
	#d$fungicide_product <- clean_product(r$`fungicide_product(s)`)
	#d$insecticide_product <- clean_product(r$`insecticide_product(s)`)
	
	d$yield_moisture <- as.numeric(NA)
	d$yield_isfresh <- NA

	d$record_id <- r$record_id <- 1:nrow(d)
	x <- d["record_id"]
	x$blast_severity <- r$blast_severity 
	x$blast_severity <- r$`blast severity`
	x$blast_intensity <- r$blast_intensity
	x$blast_intensity <- r$`blast intensity`
	x$powdery_mildew <- r$powdery_mildew
	x$stem_rust <- r$stem_rust
	x$leaf_rust <- r$leaf_rust
	x$fusarium_scab_spike <- r$fusarium_scab_spike
	x$fusarium_graminearum <- r$`Fusarium graminearum severity`
	x$fusarium_spp <- r$fusarium_spp
	x$helminthosporium_sativum_leaf <- r$helminthosporium_sativum_leaf
	x$septoria_tritici_blotch <- r$septoria_tritici_blotch 
	x$septoria_spp <- r$septoria_species 
	x$stripe_rust_on_leaf <- r$stripe_rust_on_leaf 
	x$pyrenophora_tritici_repentis <- r$h_tritici_repentis

	if (ncol(x) > 1) {
		nms <- names(x)[-1]
		x <- reshape(x, varying=nms,times=nms, direction="long", v.names="value")
		x <- x[!is.na(x$value), ]
		x$id <- NULL
		rownames(x) <- NULL
		colnames(x)[2] <- "disease"
		x$disease <- gsub("_", " ", x$disease) 
	} else {
		x <- NULL
	}
	
	list(wide=unique(d), long=unique(x))
}

