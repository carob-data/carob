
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
		"coton", "cotton",
		"cottan", "cotton",
		"cottoon", "cotton",
		"cowpeas", "cowpea",
		"cow pea", "cowpea",
		"crototeria (abono verde)", "crotalaria", 		
		"crototeria", "crotalaria",
		"dehneha", NA,
		"durum whea", "durum wheat",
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
		"sugorbeet", "sugar beet",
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
		"vegetabls", "vegetable",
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
	d <- fill_missing_geo(d)
	
	i <- which(d$location %in% c("Aurangabad, Gangapur, Ajeet Seeds LTD", "Gangapur Ryd Center"))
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

	# Sign error: Spain "Juan Luis" has +6.2833 E (Mediterranean Sea) instead of -6.2833 W (Cadiz)
	i <- which(d$country == "Spain" & d$location == "Juan Luis" & d$longitude > 0)
	d$longitude[i] <- -d$longitude[i]
	d$geo_from_source[i] <- FALSE

	# Resolve inconsistent coordinates across Loc_no where one coordinate is clearly superior
	# (done prior to whole-degree fixes; pairs representing genuinely distinct stations are left as-is)
	i <- which(d$country == "Ethiopia" & d$location == "Adet" & d$longitude > 37.6)
	d$longitude[i] <- 37 + 28/60 # Adet ARC (11.27N, 37.47E); Loc_no 12219 (37.82E, 11.45N) is ~43 km NE
	d$latitude[i] <- 11 + 16/60
	d$geo_from_source[i] <- FALSE

	i <- which(d$country == "Ethiopia" & d$location == "Debre Zeit" & d$latitude > 8.85)
	d$longitude[i] <- 39.0 # Debre Zeit ARC, Bishoftu (8.75N, 38.99E); Loc_no 12206 (8.92N) is ~17 km N
	d$latitude[i] <- 8 + 46/60
	d$geo_from_source[i] <- FALSE

	i <- which(d$country == "Ethiopia" & d$location == "Melkassa" & d$longitude < 39.25)
	d$longitude[i] <- 39 + 20/60 # Melkassa ARC (8.40N, 39.35E); Loc_no 12220 (39.20E) is ~15 km W
	d$latitude[i] <- 8 + 23/60
	d$geo_from_source[i] <- FALSE

	i <- which(d$country == "Mexico" & d$location == "Ciano" & d$latitude < 27.36)
	d$longitude[i] <- -(109 + 56/60) # CENEB/CIANO Norman Borlaug (27.37N, -109.93W)
	d$latitude[i] <- 27 + 23/60
	d$geo_from_source[i] <- FALSE

	# Fix rough whole-degree (0' or invalid 60') coordinates from Loc_data
	# Columns: country, location, latitude, longitude, geo_uncertainty (m, or NA)
	gfix <- matrix(byrow=TRUE, ncol=5, c(
		# Both lat and lon whole in source
		"Egypt", "Giza Res. Inst.", 30.0247, 31.1922, NA, # Giza ARC (source 31N 30E had lat/lon swapped)
		"Egypt", "Qualubiya, Fcri", 30.1333, 31.2667, NA, # Bahtim FCRI/ARC (matches Bahtim, Fcri; source 30N 27E is 400 km W in desert)
		"Turkey", "Ankara Universty Haymana", 39.43111, 32.49556, 10000, # https://en.wikipedia.org/wiki/Haymana (source 39d60'N 32d60'E)
		"Iran", "Kelardasht Cereal Res.", 36.4833, 51.1, NA, # google (matches Kelardasht, Spii)
		"Zambia", "Malashi-Mpika", -11.78333, 31.45, NA, # from other records in this group (source 9S 31E is ~300 km N)
		"Norway", "Staur Exp. Stn.", 60.71804, 11.19414, 7000, # https://en.wikipedia.org/wiki/Stangebyen; Staur farm ~7 km W (https://snl.no/Staur)
		"Libya", "Kufra Production Project", 24.183, 23.283, NA, # Kufra center-pivot project (source 25N 23E is ~94 km N)
		"Cameroon", "Ira-Bambui/upper Farm", 6.066, 10.266, NA, # IRAD Bambui Upper Farm (alt ~2000 m)
		"India", "Rrs, Faridkot", 30.6763, 74.7504, NA, # PAU RRS Faridkot (source 30d60'N 74d60'E)
		"Spain", "Cida \"\"las Torres\"\"", 37.5167, -5.9667, NA, # IFAPA Centro Las Torres, Alcala del Rio (matches Cida-Las Torres; alt 8 m)
		"Spain", "Cida Las Torres", 37.5167, -5.9667, NA, # IFAPA Centro Las Torres, Alcala del Rio (alt 8 m)
		# Single axis whole in source and clearly off (>= ~17 km or invalid 60')
		"Iran", "Gachsaran -Agric. Res. Stn, Dari", 30.3333, 50.8333, NA, # DARI Gachsaran is 30d20'N 50d50'E (source 50E is ~80 km W)
		"Iran", "Gachsaran", 30.3333, 50.8333, NA, # DARI Gachsaran is 30d20'N 50d50'E (source 50E is ~80 km W)
		"Argentina", "Criadero Buck", -38.3333, -59.6667, NA, # matches Jose Buck in this group (source 59W missing 40' W, ~58 km E)
		"Italy", "S. Michele", 39.397, 9.088, NA, # AGRIS Sardegna Azienda San Michele, Ussana (source 39d10'N 9E is in sea/Cagliari)
		"India", "Rars Shillangami Nagaon", 26.3547, 92.6303, NA, # AAU RARS Shillongani, Nagaon, Assam (source 26N 90d45'E is ~190 km W)
		"Nigeria", "Kadawa", 11.65, 8.43, NA, # IAR/ABU Kadawa Irrigation Res. Stn., Kano (source 12N 8d36'E is ~43 km N)
		"Thailand", "Maejo University", 18.8953, 99.0136, NA, # Maejo University, Chiang Mai (source 18d39'N 99E is ~28 km S)
		"China", "Cheng De Inst. of Agric. Sci.", 40.954, 117.963, NA, # Chengde, Hebei (source 41d57'N has 1-deg lat typo, ~113 km N)
		"Canada", "Univ. of Guelph", 43.533, -80.226, NA, # University of Guelph, Ontario (source 43N 80d25'W is ~60 km S)
		"China", "Zhang Bei", 41.150, 114.700, NA, # Zhangbei County, Hebei, alt ~1400 m (source 41d8'N 113E is ~142 km W)
		"Italy", "Ottava (sassari)", 40.733, 8.517, NA, # Univ. di Sassari experimental farm, Ottava, alt 80 m (source 9E is ~43 km E)
		"Nepal", "Nepal Arc Hill Crops", 27.6391, 86.1409, NA, # NARC HCRP Kabre, Dolakha, alt 1750 m (source 86d60'E is ~85 km E)
		"Brazil", "Est. Exp. Rio Paranaiba-Saogotardo", -19.31, -46.05, NA, # Sao Gotardo / Rio Paranaiba, MG (alt ~1100 m)
		"Germany", "Saatzuchtstation Langenstein", 51.85, 10.99, NA, # Langenstein, Halberstadt (source 51d42'N is ~17 km S)
		"Egypt", "El-Kasr", 31.367, 27.150, NA, # Al-Qasr, Marsa Matrouh, FCRI/ARC (source 31d14'N 27E is ~25 km SW)
		"Tanzania", "Hai", -3.2333, 37.21, NA, # SARI Hai/Lyamungo area (source 37E is ~23 km W)
		"France", "Ferme De Loudes", 43.325, 2.000, NA # Limagrain Ferme de Loudes, Castelnaudary (source 43d30'N is ~19 km N)

		# Borderline cases needing verification before enabling:
		# ,"Bangladesh", "Wheat Testing Station", 25.6333, 88.6500, NA # BARI/BWMRI alt 28 m (source 25N 89E); likely WRC Nashipur/Dinajpur (matches Dinajpur, Wrc, Bari) or Rangpur/Bogra
		# ,"France", "Verneuil L'etang", 48.644, 2.838, NA # Verneuil-l'Etang near Paris; source 43d20'N 2E alt 165 m matches Limagrain Castelnaudary - verify actual trial site
		# ,"Algeria", "Zakaria", 35.40, 1.57, NA # ITGC alt 980 m; source 34d36'N 1E is in desert ~100 km SW of ITGC Tiaret - verify
		# ,"Egypt", "Tag El-Ezz", 30.95, 31.53, NA # ARC Tag El-Ezz, Temay El-Amdid, Dakahlia (source 31d1'N 31E is ~50 km W) - verify exact station pin
	))

	is_whole <- !is.na(d$latitude) & !is.na(d$longitude) &
		(d$latitude %% 1 == 0 | d$longitude %% 1 == 0)
	for (k in seq_len(nrow(gfix))) {
		i <- which(is_whole & d$country == gfix[k, 1] & d$location == gfix[k, 2])
		if (length(i) > 0) {
			d$latitude[i] <- as.numeric(gfix[k, 3])
			d$longitude[i] <- as.numeric(gfix[k, 4])
			d$geo_from_source[i] <- FALSE
			if (!is.na(gfix[k, 5])) {
				if (is.null(d$geo_uncertainty)) d$geo_uncertainty <- as.numeric(NA)
				d$geo_uncertainty[i] <- as.numeric(gfix[k, 5])
			}
		}
	}

	# Other stations with whole-degree coordinates in Loc_data whose exact farm pin could not be verified:
	# Criadero Thomas (Argentina, -36, -60), Pannar (South Africa, -26.33, 29), Unsan (North Korea, 39.38, 126),
	# Plant Immunology Lab. (Kazakhstan, 43.5, 75),
	# Nadirogullari Farm (Turkey, 38.13, 41), Junhu (China, 43d60'N 87d1'E), Oldafo (Zimbabwe, -19.75, 30).
	# Note: ~31 other single-whole-degree stations (e.g. Kulumsa, Pantnagar, Zamorano, Chokwe, Miramar, Volcani)
	# genuinely lie within ~1-14 km of a whole-degree meridian/parallel, so blanket 111 km uncertainty is not applied.

	gnew <- data.frame(
		country = c("Egypt", "Egypt", "Bangladesh", "India", "Egypt", "Italy", "Nepal", "Sudan", "Zambia", "Iraq", "Bangladesh",
			"Indonesia", "Kenya", "Thailand", "Iran", "Iran", "France", "Iran", "India"),
		location = c("Nobaria", "Gemmeiza A.R.S.", "Rajshahi A.R.S.", "Anguthi Kaveri Seed", "Sakha", "Argelato", "Khumaltar A.R.I.", "Hudeiba", "Mt Makulu Research Sta", "Al-Tuwaitha", "Ishurdi Reg. A.R.S.", "Sulawesi-Malino", "Npbrc-Njoro", "Phrae", "Darab Agric. Res. Stn.",
			"Parsabad, Moghan Ars -Spii", "Allonnes", "Zabol, Zahak Stn., Spii", "Karnal, Rice Farm, Syngenta"),
		lon = c(30.23, 31.1256, 88.6011, 77.88, 30.9472, 11.3436, 85.3289, 33.9333, 28.2717, 44.5119, 89.0628, 119.8567, 35.9444, 100.1411, 54.5406,
			47.9175, 1.6561, 61.6803, 76.9844),
		lat = c(30.69, 30.7892, 24.3739, 27.17, 31.0889, 44.6401, 27.6547, 17.55, -15.5706, 33.1994, 24.1306, -5.2475, -0.33, 18.1458, 28.7517,
			39.6483, 48.3306, 30.8939, 29.6919)
	)
	for (k in seq_len(nrow(gnew))) {
		i <- which(d$country == gnew$country[k] & d$location == gnew$location[k])
		if (length(i) > 0) {
			d$longitude[i] <- gnew$lon[k]
			d$latitude[i] <- gnew$lat[k]
			d$geo_from_source[i] <- FALSE
		}
	}
  
	tolow <- function(x) if (is.null(x)) NULL else tolower(x)

	d$plant_height <- r$plant_height
	d$sterility_index <- r$sterility_index		
	d$bird_damage <- tolow(r$bird_damage)
	d$hail_damage <- tolow(r$hail_damage)
	d$soil_type <- tolow(r$soil_clasification)
	if (!is.null(r$soil_aluminium_toxicity)) d$soil_aluminium_toxicity <- tolower(r$soil_aluminium_toxicity) == "yes"

	d$sterility_index <- r$sterility_index
	if (!is.null(r$feconcentration)) {
		d$grain_Fe <- r$feconcentration / 1000
		d$grain_Fe[d$grain_Fe == 0] <- NA
	}
	if (!is.null(r$znconcentration)) {
		d$grain_Zn <- r$znconcentration / 1000
		d$grain_Zn[d$grain_Zn == 0] <- NA
	}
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


fill_missing_geo <- function(d) {
	miss <- is.na(d$longitude) | is.na(d$latitude)
	if (!any(miss)) return(d)

	# Coordinates from other varieties_wheat datasets for stations missing lon/lat in some Loc_data files
	# Columns: country, location, longitude, latitude
	gmiss <- matrix(byrow=TRUE, ncol=4, c(
		"Afghanistan", "Shesham Bagh", 70.45, 34.41667,
		"Argentina", "Criadero Cereales Aca", -61.96667, -38.58333,
		"Argentina", "El Recuerdo", -61.15, -33.73333,
		"Argentina", "Marcos Juarez, Eea, Inta", -62.11667, -32.7,
		"Azerbaijan", "Res. Inst.", 48.08333, 40.08333,
		"Bangladesh", "Jamalpur", 89.91667, 24.93333,
		"Brazil", "C. Exp. Pesquisa Fundacep Feco", -53.6, -28.63333,
		"Brazil", "Cnp-Soja", -51.18333, -23.2,
		"Brazil", "E.E. Tatui", -47.85, -23.36667,
		"Brazil", "Londrina", -51.16667, -23.36667,
		"Brazil", "Ocepar-Palotina", -53.83333, -24.28333,
		"China", "Hubei Academy of Agricultural Sciences", 114.33333, 31.08333,
		"China", "Laomancheng", 87.58333, 43.76667,
		"China", "Xindu County Dafong Sit", 103.81667, 30.93333,
		"China", "Xinjiang Academy of Agricultural", 86.03333, 44.31667,
		"France", "Lochow Petkus", 1.13333, 48.83333,
		"Georgia", "Tserovani", 44.65, 41.86667,
		"India", "Karnal, Iiwbr", 77.03333, 29.66667,
		"India", "Ugar Sugar Factory Res. Farm", 75.11667, 15.43333,
		"Iran", "Moghan Cereal Res.", 48.3, 38.25,
		"Mexico", "Ciano Stn.", -109.93333, 27.35,
		"North Korea", "Unsan Exp. Stn, Ifc", 126, 39.38333,
		"Romania", "Iccpt-Fundulea", 26.53333, 44.4,
		"Spain", "Gimenells", 0.53333, 41.58333,
		"Switzerland", "Chang Ins", 6.23333, 46.4,
		"Turkey", "Diyarbakir, Southe.Anatolian -A.R.I.", 40.2, 37.91667,
		"Turkey", "Harran Univ., Fac. of Agric.", 38.93333, 36.7,
		"United States", "Oklahoma State Univ.", -97.06667, 36.1,
		"Uruguay", "Erro", -58.08333, -33.71667
	))

	for (k in seq_len(nrow(gmiss))) {
		i <- which(miss & d$country == gmiss[k, 1] & d$location == gmiss[k, 2])
		if (length(i) > 0) {
			d$longitude[i] <- as.numeric(gmiss[k, 3])
			d$latitude[i] <- as.numeric(gmiss[k, 4])
			d$geo_from_source[i] <- FALSE
		}
	}
	d
}

