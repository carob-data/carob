# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# crop_production: household production of the crop (kg)
# crop_amount_consumed: amount of the crop consumed by the household (kg)
# crop_amount_seed: amount of the crop saved for seed (kg)
# residue_use: what the residue (haulms) of the crop is used for
# farm_income_share: share of the household income that comes from farming (class)
# hh_assets: goods owned by the household

carob_script <- function(path) {

"N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project. The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries."

issues <- "
	The areas and amounts have no units in the source. These are assumed to be ha and kg.
	Were the records of 290 households in Nigeria copied, or were these group interviews? See the notes.
	Are the legume areas below 0.001 ha (15, mostly in Rwanda) in another unit? The yields would be above 50000 kg/ha.
	Not clear if crops in the same field were grown as intercrops. The yield of non-legumes in shared fields is NA.
	Mozambique: 'b.bean' could be boer bean (pigeon pea) or butter bean (common bean); the crop is 'pulse'. 'm.bean' is not identified.
	The grade of 'NPK' and of the compounds is mostly not given, so N, P and K are only known for some fertilizers.
	The codes for the source and share of income in Mozambique and Rwanda are not explained. The order of the answers is assumed.
	What is 'dragon' (169 records in Nigeria), a herbicide that was used with atrazine?
"

notes <- "
	Baseline survey in 8 countries in 2010-2011. There is one record for each crop of a household.
	Legume yields use the area of the legume. If not given, and for other crops, it is the area of the fields with only that crop.
	The yield of non-legumes is NA if the crop was also grown in a field with other crops.
	The yield is NA if above 5000 (legumes), 10000 (cereals), 60000 (roots, tubers, banana, sugarcane) or 20000 kg/ha (other).
	Legume areas of 100 or more in Zimbabwe (ZIM171, 176, 184, 196, 197) are in m2. Area above 20 ha is NA (MW184, NIG326, NIG327, NIG556).
	Yields and input rates are not computed for areas below 0.001 ha, because these are not possible.
	290 households in Nigeria have the same production, use and sales of all crops as another household.
	Most also have the same fields, inputs and livestock, but other members. Only the first household of each set is used.
	Zero production is a missing value.
	Records of legumes without area, inputs and production are not used. Most are for DRC, where all legumes were listed.
	Mozambique: n.bean is nhemba bean (cowpea), j.bean is jugo bean (bambara groundnut), o.bean is oloco bean (mung bean).
	Zimbabwe: mashava is (red) sorghum and rapoko is finger millet.
	Apron, Seedrex, Seedlex and Fernkill were entered as inoculants, but these are seed treatments.
	Blank fertilizer, manure and inoculant fields are 'none'. In most countries, 'no' was not entered at all.
	Amounts in the text (for example 'NPK, 50Kg') were used for the crops other than legumes.
	Fertilizer rates above 1000 kg/ha and manure rates above 50000 kg/ha are NA.
	'Ammonia' in Ghana is sulphate of ammonia.
	Household size above 50 (eight in Nigeria) and 0 are NA. No more than 15 members were listed in most cases.
	Missing coordinates are the median of the village, or from GeoNames.
	Coordinates that are more than 0.3 degrees from the median of the village (many by exactly 1 degree) are replaced by that median.
	Hired labour is FALSE if a household has no labour records.
	The amounts consumed, sold and used for seed are NA if larger than the production.
	Households without crop records (24) are not used.
	Livestock numbers are in the long table.
	NOT PROCESSED
	a3, a4: membership of organisations, and the education and work of household members
	c_labour: days, workers and wages. It is not clear if the days are per worker, and the currency is not given
	d_hh: housing, cooking fuel, storage, irrigation equipment and livestock facilities
	h1-h3: food, meals and how often legumes are eaten
	i_markets: costs of transport and what is traded; decisions on land and harvest (f, g3, g5)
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
		response_vars = "yield",
		carob_completion = 85,
		carob_contributor = "Mitchelle Njukuya",
		carob_date = "2026-06-11",
		carob_effort = NA,
		carob_LLM = "Claude Opus 5.6",
		design = NA
	)

	f1 <- ff[basename(ff) == "general.csv"]
	f2 <- ff[basename(ff) == "a1_a3_demographic.csv"]
	f3 <- ff[basename(ff) == "a4_demographic.csv"]
	f4 <- ff[basename(ff) == "b_income.csv"]
	f5 <- ff[basename(ff) == "c_labour.csv"]
	f6 <- ff[basename(ff) == "d_hh_power.csv"]
	f7 <- ff[basename(ff) == "d_hh_water_source.csv"]
	f8 <- ff[basename(ff) == "e_livestock_ownership.csv"]
	f9 <- ff[basename(ff) == "f_land_holding.csv"]
	f10 <- ff[basename(ff) == "g2_cult_legumes.csv"]
	f11 <- ff[basename(ff) == "g3_production_legumes.csv"]
	f12 <- ff[basename(ff) == "g4_inputs_other.csv"]
	f13 <- ff[basename(ff) == "g5_prod_major_crops.csv"]
	f14 <- ff[basename(ff) == "h4_legumes_hauls.csv"]
	f15 <- ff[basename(ff) == "i_markets.csv"]
	f16 <- ff[basename(ff) == "location.csv"]
	f17 <- ff[basename(ff) == "d_hh_equipment.csv"]
	f18 <- ff[basename(ff) == "d_hh_transport.csv"]
	f19 <- ff[basename(ff) == "d_hh_farm_tools.csv"]

	nas <- c("", "NA", "-9999", "-88", "-77")
	r1 <- read.csv(f1, na.strings=nas)
	r2 <- read.csv(f2, na.strings=nas)
	r3 <- read.csv(f3, na.strings=nas)
	r4 <- read.csv(f4, na.strings=nas)
	r5 <- read.csv(f5, na.strings=nas)
	r6 <- read.csv(f6, na.strings=nas)
	r7 <- read.csv(f7, na.strings=nas)
	r8 <- read.csv(f8, na.strings=nas)
	r9 <- read.csv(f9, na.strings=nas)
	r10 <- read.csv(f10, na.strings=nas)
	r11 <- read.csv(f11, na.strings=nas)
	r12 <- read.csv(f12, na.strings=nas)
	r13 <- read.csv(f13, na.strings=nas)
	r14 <- read.csv(f14, na.strings=nas)
	r15 <- read.csv(f15, na.strings=nas)
	r19 <- read.csv(f16)
	r17 <- read.csv(f17, na.strings=nas)
	r18 <- read.csv(f18, na.strings=nas)
	r20 <- read.csv(f19, na.strings=nas)

	# Standardize crop names consistently across all modules before joining on (hhid, crop)
	clean_crop <- function(x) {
		x <- tolower(trimws(as.character(x)))
		x[grepl("common bean|bush bean|beans, bush beans|string bean|voluble beans|wax bean|w\\.bean|creeper bean|sugarbeans", x)] <- "common bean"
		x[grepl("climbing bean|climbing beans|common beans/bush beans", x)] <- "common bean"
		x[grepl("^soybeans?$|^soja$", x)] <- "soybean"
		x[grepl("^cowpeas?$", x)] <- "cowpea"
		x[grepl("^groundnuts?$", x)] <- "groundnut"
		x[grepl("bambara nuts|bambara groundnut|bambara groundnuts|bambara beans|mbande|j\\.bean|jugo bean|^bambara$", x)] <- "bambara groundnut"
		x[grepl("greengram|o\\.bean|olocobean", x)] <- "mung bean"
		x[grepl("garden peas|green peas|petit pois", x)] <- "pea"
		x[grepl("pigeonpeas|nandolo|boer", x)] <- "pigeon pea"
		x[grepl("nhemba|n\\.bean", x)] <- "cowpea"
		x[grepl("fava bean", x)] <- "faba bean"
		x[grepl("^maize$|msize|^hybrid maize$|^local maize$", x)] <- "maize"
		x[grepl("^rice$", x)] <- "rice"
		x[grepl("^wheat$", x)] <- "wheat"
		x[grepl("sorghum|sorhum|soghun|guinea corn|mapfunde|mashava", x)] <- "sorghum"
		x[grepl("pearl millet", x)] <- "pearl millet"
		x[grepl("rapoko", x)] <- "finger millet"
		x[grepl("^milllet$|^millet$", x)] <- "millet"
		x[grepl("^cassava$|^manioc$", x)] <- "cassava"
		x[grepl("sweet potato|wweet potato", x)] <- "sweetpotato"
		x[grepl("irish potato|irish patato|irish poatato|^potato$|^irish$", x)] <- "potato"
		x[grepl("^yam$|^yams$|^igname$", x)] <- "yam"
		x[grepl("cocoyam|colocase|colocasse|taro|madhumbe", x)] <- "taro"
		x[grepl("^sunflower$|^tournesol$", x)] <- "sunflower"
		x[grepl("^sesame$|^sesmae$", x)] <- "sesame"
		x[grepl("^cotton$", x)] <- "cotton"
		x[grepl("^tomato$", x)] <- "tomato"
		x[grepl("^onion$|^inion$", x)] <- "onion"
		x[grepl("^carrot$|^carrots$", x)] <- "carrot"
		x[grepl("eggplant|egglplant|aubergine", x)] <- "eggplant"
		x[grepl("^cabbage$|^cavage$|^choux$", x)] <- "cabbage"
		x[grepl("^okra$|^okfro$|^okro$", x)] <- "okra"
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
		x[grepl("^b\\.be", x)] <- "pulse"
		x[x == "g/corn"] <- "sorghum"
		x[x == "pumpkins"] <- "pumpkin"
		x[x == "potatoes"] <- "potato"
		x[x == "irish potatoes"] <- "potato"
		x[x == "peanuts"] <- "groundnut"
		x[x == "macaco bean"] <- "velvet bean"
		x[grepl(",|/", x)] <- NA
		x[x == "kales"] <- "kale"
		x[x == "lengalenga"] <- "amaranth"
		x[x == "lentils"] <- "lentil"
		x[x == "fruits"] <- "fruit"
		x[x == "vegetables"] <- "vegetable"
		x[x %in% c("", " ", "other (specify)", "soil", "crop", "trees", "straws", "millet stock", "kanannado",
			"kanan nabo", "dek", "moti", "mito", "spya", "sota", "arbre", "cana", "mexoeira",
			"mallaqueta", "mallauqeta", "malaguetta", "tigernut", "tiger nut", "mice", "na", "nothing", "fallow", "woodlot", "forest", "eucalyptus", "m.bean", "tomato cavage", "desmodium",
			"no crop legume planted last season", "coals", "masiya")] <- NA_character_
		x
	}

	paste_unique <- function(x) {
		x <- unique(unlist(strsplit(as.character(x[!is.na(x)]), ";")))
		# none is only used if there is nothing else
		if (length(x) > 1) x <- x[x != "none"]
		if (length(x) == 0) NA else paste(sort(x), collapse = ";")
	}
	sum_na <- function(x) if (all(is.na(x))) NA else sum(x, na.rm = TRUE)

### copied records in Nigeria: the first household of each set is used
	x <- r11[, c("farm_id", "legume", "total_production", "amount_for_household", "amount_sold")]
	y <- r13[, c("farm_id", "crop", "total_production_ls", "amount_for_household", "amount_sold")]
	names(x) <- names(y) <- c("hhid", "crop", "production", "household", "sold")
	x <- rbind(x, y)
	x <- x[which(grepl("^NIG", x$hhid) & x$production > 0), ]
	x$record <- paste(x$crop, x$production, x$household, x$sold)
	# only for households with three or more crops
	x <- x[ave(x$production, x$hhid, FUN = length) >= 3, ]
	x <- aggregate(record ~ hhid, x, \(i) paste(sort(i), collapse = ";"))
	copied <- x$hhid[duplicated(x$record)]

### households
	d1 <- data.frame(
		hhid = r1$farm_id,
		interview_date = ifelse(r1$date_interview_yyyy == 0, NA, sprintf("%04d-%02d-%02d", r1$date_interview_yyyy, r1$date_interview_mm, r1$date_interview_dd)),
		survey_year = ifelse(r1$date_interview_yyyy == 0, NA, r1$date_interview_yyyy)
	)
	i <- which(r1$date_interview_mm == 0 | r1$date_interview_dd == 0 | r1$date_interview_mm > 12)
	d1$interview_date[i] <- as.character(d1$survey_year[i])

	d2 <- data.frame(
		hhid = r2$farm_id,
		hh_size = r2$household_number_of_people,
		cooperative_member = r2$household_affiliated == "Yes"
	)
	d2$hh_size[which(d2$hh_size == 0 | d2$hh_size > 50)] <- NA

	d3 <- data.frame(
		hhid = r3$farm_id,
		hh_child_18 = as.integer(r3$age < 18),
		hh_adult_women = as.integer(r3$age >= 18 & tolower(r3$gender) == "female"),
		hh_adult_men = as.integer(r3$age >= 18 & tolower(r3$gender) == "male"),
		hh_elders = as.integer(r3$age > 65)
	)
	d3 <- aggregate(. ~ hhid, d3, sum, na.action = na.pass)
	# the list of household members is not complete
	i <- match(d3$hhid, d2$hhid)
	n <- as.vector(table(r3$farm_id)[d3$hhid])
	d3[which(n != d2$hh_size[i] | is.na(d2$hh_size[i])), -1] <- NA

	x <- gsub(" +", " ", tolower(trimws(r4$main_source_income)))
	src <- c("1" = "cropping", "2" = "livestock", "3" = "trade", "4" = "off-farm income", "5" = "remittances", "6" = "other",
		"(petty) trade" = "trade", "croping" = "cropping", "1,4" = "cropping;off-farm income", "1,5" = "cropping;remittances",
		"salarier" = "off-farm income", "driver" = "off-farm income", "civil servant" = "off-farm income", "guard" = "off-farm income",
		"tractor operation" = "off-farm income", "couture" = "off-farm income", "building" = "off-farm income", "capintry" = "off-farm income",
		"casual work (ganyu)" = "off-farm income", "casual labour (ganyu)" = "off-farm income", "gold panning" = "off-farm income",
		"garden" = "cropping", "gardening" = "cropping", "begging" = "other", "pension" = "other",
		"cropping and livestock" = "cropping;livestock", "cropping & remittances" = "cropping;remittances",
		"cropping and off farm" = "cropping;off-farm income")
	i <- x %in% names(src)
	x[i] <- src[x[i]]
	y <- tolower(trimws(r4$income))
	y[y %in% c("s", "6")] <- NA
	y[grep("^all.*from farming|^1$", y)] <- "all"
	y[grep("^about quarter from off|small part from off|^2$", y)] <- "three quarters"
	y[grep("half|^3$", y)] <- "half"
	y[grep("^about quarter from farming|^more from off|^4$", y)] <- "one quarter"
	y[grep("^all from off|^5$", y)] <- "none"
	d4 <- data.frame(hhid = r4$farm_id, hh_income_source = x, farm_income_share = y)

	d5 <- data.frame(hhid = r5$farm_id, hired_labour = r5$labour_hired == "Yes")
	d5 <- rbind(d5, data.frame(hhid = setdiff(r1$farm_id, d5$hhid), hired_labour = FALSE))
	d5 <- aggregate(hired_labour ~ hhid, d5, any)

	# torches, batteries, and lamps are not included
	d6 <- data.frame(hhid = r6$farm_id, electricity = grepl("electric|generator|solar", tolower(r6$type)))
	d6 <- aggregate(electricity ~ hhid, d6, any)

	x <- tolower(trimws(gsub("\\(.*\\)", "", r7$type)))
	x <- gsub("^other: ", "", x)
	x[grepl("neighbo|neghbour|next door", x)] <- "well or tap of a neighbour"
	x[grepl("river", x)] <- "surface water"
	x[grepl("dam$", x)] <- "dam"
	x[x == "school borehole"] <- "community borehole"
	x[grepl("bucket|watering", x)] <- NA
	d7 <- aggregate(water_source ~ hhid, data.frame(hhid = r7$farm_id, water_source = x), paste_unique)

	x <- data.frame(hhid = c(r17$farm_id, r18$farm_id, r20$farm_id), type = tolower(trimws(gsub("\\(.*\\)|\\(if.*$", "", c(r17$type, r18$type, r20$type)))), n = c(r17$type_no, r18$type_no, r20$type_no))
	x <- x[which(x$n > 0), ]
	goods <- c("cell phone" = "mobile phone", "radio" = "radio", "television" = "television", "fridge" = "refrigerator",
		"bicycle" = "bicycle", "motorbike" = "motorcycle", "car or pick-up" = "car", "truck" = "truck",
		"tractor" = "tractor", "plough" = "plough", "ox plough" = "plough", "ox cart, donkey cart" = "animal cart",
		"ox-cart" = "animal cart", "animal cart" = "animal cart", "donkey cart" = "animal cart", "wheel barrow" = "wheelbarrow")
	x$hh_assets <- goods[x$type]
	d8 <- aggregate(hh_assets ~ hhid, x, paste_unique)

### livestock
	x <- tolower(trimws(r8$livestock))
	animals <- c(cattle = "cattle|cattke|cows|caows|oxen|calves", goat = "goat|goast|gaots|^kids?$", sheep = "^sheep$",
		chicken = "chicken|broiler", turkey = "turkey", duck = "duck|canard", goose = "goose", "guinea fowl" = "guinea fowl",
		pigeon = "pigeon", "guinea pig" = "guinea pigs|cobay", pig = "^pigs$", rabbit = "rabbit", bee = "^bees$",
		donkey = "donkey", horse = "horse", dog = "^dogs$")
	animal <- rep(NA, length(x))
	for (a in names(animals)) animal[is.na(animal) & grepl(animals[a], x)] <- a
	purpose <- rep(NA, length(x))
	purpose[grepl("dairy", x)] <- "milk"
	purpose[grepl("draft|oxen", x)] <- "draft-power"
	purpose[grepl("meat|broiler", x)] <- "meat"
	dlong <- data.frame(hhid = r8$farm_id, animal = animal, purpose = purpose, heads = r8$total_no)
	# many households have a row with 0 for each type of animal
	dlong <- dlong[which(!is.na(dlong$animal) & dlong$heads > 0), ]

### land
	land <- data.frame(hhid = r9$farm_id, area = r9$area, ownership = tolower(r9$ownership), used_for = tolower(r9$used_for))
	land$area[which(land$area <= 0)] <- NA
	land$ownership[is.na(land$ownership)] <- "unknown"
	land$area[is.na(land$area)] <- NA
	out <- land$ownership %in% c("rented out", "lend to someone else")
	k <- cbind(
		farmland = ifelse(out, 0, land$area),
		farmland_owned = ifelse(out | land$ownership %in% c("own field", "own land"), land$area, 0),
		farmland_rentedin = ifelse(land$ownership == "rented field", land$area, 0),
		farmland_rentedout = ifelse(land$ownership == "rented out", land$area, 0),
		cropland_fallow = ifelse(land$used_for %in% c("fallow", "fallow8"), land$area, 0)
	)
	# NA if the area of a field is not known
	d9 <- aggregate(as.data.frame(k), land["hhid"], sum)
	i <- land$hhid[land$ownership == "unknown"]
	d9[d9$hhid %in% i, c("farmland_owned", "farmland_rentedin", "farmland_rentedout")] <- NA
	x <- c("own field" = "own", "own land" = "own", "rented field" = "rented", "borrowed from someone" = "borrowed")
	x <- data.frame(hhid = land$hhid, land_tenure = x[land$ownership])
	d9 <- merge(d9, aggregate(land_tenure ~ hhid, x, paste_unique), by = "hhid", all.x = TRUE)

	# area by crop, for crops that are alone in a field
	crops <- as.matrix(r9[, paste0("crop_", 1:4, "_ls")])
	ncrops <- rowSums(!is.na(crops))
	# one entry can have more than one crop
	ncrops[grepl(",|/", crops[, 1]) & ncrops == 1] <- 2
	dcrop <- data.frame(hhid = land$hhid, crop = clean_crop(as.vector(crops)), shared = ncrops > 1, area = land$area)
	dcrop <- dcrop[!is.na(dcrop$crop) & !out, ]
	dcrop <- merge(aggregate(area ~ hhid + crop, dcrop, sum, na.action = na.pass), aggregate(shared ~ hhid + crop, dcrop, any), by = c("hhid", "crop"))
	dcrop$area[dcrop$shared] <- NA
	dcrop$intercropped <- ifelse(dcrop$shared, NA, FALSE)
	names(dcrop)[names(dcrop) == "area"] <- "field_area"
	dcrop$shared <- NULL

### markets
	x <- tolower(gsub(" ", "", r15$distance))
	num <- grepl("^[0-9.]+(km|kms|min|mins|minutes|h|hr|hrs|hour|hours)$", x)
	v <- rep(NA, length(x))
	v[num] <- as.numeric(gsub("[a-z]", "", x[num]))
	y <- tolower(trimws(r15$means_transport))
	tr <- c(foot = "walk|foot|pied|trec?k", bicycle = "bicycle|velo|^bike", motorcycle = "motor ?cyc|motor ?bike|moto$|m/cycle|^motor$",
		bus = "bus|public|matatu", truck = "truck|lorry", car = "\\bcar\\b|pick ?up|taxi|vehi|motor vehicle", "animal cart" = "cart|donkey|bullock")
	trans <- rep("", length(y))
	for (m in names(tr)) {
		i <- grepl(tr[m], y)
		trans[i] <- paste0(trans[i], ifelse(trans[i] == "", "", ";"), m)
	}
	x <- data.frame(
		hhid = r15$farm_id,
		market_name = carobiner::fix_name(trimws(r15$place_name), "title"),
		market_transport = ifelse(trans == "", NA, trans),
		market_distance = ifelse(grepl("km", x), v, NA),
		market_timeto = ifelse(grepl("min", x), v, ifelse(grepl("h", x), 60 * v, NA))
	)
	x$market_distance[which(x$market_distance > 200)] <- NA
	d10 <- aggregate(x[, c("market_name", "market_transport")], x["hhid"], paste_unique)
	# to the nearest market
	x <- aggregate(x[, c("market_distance", "market_timeto")], x["hhid"], \(i) if (all(is.na(i))) NA else min(i, na.rm = TRUE))
	d10 <- merge(d10, x, by = "hhid")

### inputs
	fix_fertilizer <- function(x) {
		x <- tolower(trimws(x))
		x[x %in% c("yes", "inknown", "chemicals", "chemical", "top dressing", "majimaji", "golden", "mavuno", "compound g", "compound x", "ero", "cn")] <- "unknown"
		x[grepl("^(no|n0|0|none|noi|`)$", x)] <- "none"
		p <- c("npk|n\\.p\\.k|n p k|npl|15-15-15|^17", "NPK", "urea|uera|uree|^u$", "urea", "\\bdap\\b|d p a", "DAP", "ssp|s\\.s\\.p|^spp$|^sss$|^super$", "SSP",
			"\\btsp|t/s", "TSP", "\\bcan\\b", "CAN", "^an$|ammonium nitrate", "AN", "sulph?ate of am|^sa:|^ammonia", "DAS", "\\bmap\\b", "MAP",
			"23:?21|32:21|chitowe|^nps$", "NPS", "compound d|d-compound$|d. compound", "D-compound", "compound c|cianate", "C-compound", "compound l", "L-compound",
			"gypsum", "gypsum", "^lime$", "lime", "unknown", "unknown", "^none$", "none")
		out <- rep("", length(x))
		for (i in seq(1, length(p), 2)) {
			j <- grepl(p[i], x)
			out[j] <- paste0(out[j], ifelse(out[j] == "", "", ";"), p[i+1])
		}
		out[out == ""] <- NA
		out
	}
	fix_OM <- function(x) {
		x <- tolower(trimws(x))
		x[grepl("^(no|n0|0|none)$", x)] <- "none"
		x[grepl("^[0-9]", x) | grepl("kombat|cabaryl|gramm?azoe|para force|copper|drogon|dao|animal feed|mineral|^local$|seed$|^lame$|^farill$", x)] <- NA
		p <- c("compost|composite|dechet|debris", "compost", "cattle|catlle|cow ?dung|vache", "cattle dung", "poultry|chicken|fowl", "poultry manure",
			"goat|giat|pig|porcs|chevre|cobaye|^dung|^dang|animal|livestock|bouse$|ordure", "animal dung", "farm ?-?yard|kraal|organic|murakwani$", "farmyard manure",
			"litter manure|little|woodlands? litter", "leaf litter", "vert$|^green$", "green manure", "residues|fodder|haul|paillage", "crop residue",
			"ash|cendres", "wood ashes", "toilet", "sludge", "anthill|ant hill|termit|buntu|engrais$", "unknown", "^none$", "none")
		out <- rep("", length(x))
		for (i in seq(1, length(p), 2)) {
			j <- grepl(p[i], x)
			out[j] <- paste0(out[j], ifelse(out[j] == "", "", ";"), p[i+1])
		}
		# "manure" and "fumier" without a source
		out[out == "" & grepl("manure|fumier", x)] <- "farmyard manure"
		out[out == ""] <- NA
		out
	}
	# kg in the text, for example "NPK, 50Kg"
	get_kg <- function(x) {
		x <- tolower(x)
		i <- grepl("[0-9]+ *kgs?\\)?$", x)
		out <- rep(NA, length(x))
		out[i] <- as.numeric(gsub(".*?([0-9]+) *kgs?\\)?$", "\\1", x[i], perl = TRUE))
		out
	}
	inputs <- function(r) {
		m <- r[, paste0("m_fert_", 1:3)]
		o <- r[, paste0("o_fert_", 1:3)]
		# manure in the mineral fertilizer columns, and the other way around
		om <- sapply(m, \(x) grepl("manure|compos|dung|organic|poultry", tolower(x)))
		ftype <- sapply(m, fix_fertilizer)
		ftype[om] <- NA
		otype <- cbind(sapply(o, fix_OM), ifelse(om[, 1], fix_OM(m[, 1]), NA), ifelse(om[, 2], fix_OM(m[, 2]), NA), ifelse(om[, 3], fix_OM(m[, 3]), NA))
		data.frame(fertilizer_type = apply(ftype, 1, paste_unique), OM_type = apply(otype, 1, paste_unique))
	}

	x <- data.frame(hhid = r10$farm_id, crop = clean_crop(r10$legume_type), rawcrop = tolower(r10$legume_type), field_size = r10$area, variety = trimws(r10$variety))
	i <- which(startsWith(x$hhid, "ZIM") & x$field_size >= 50)
	# ZIM197 also has 50 m2
	x$field_size[i] <- x$field_size[i] / 10000
	x$field_size[which(x$field_size > 20 | x$field_size <= 0)] <- NA
	x <- cbind(x, inputs(r10))
	x$fert_kg <- rowSums(r10[, paste0("m_fert_", 1:3, "_amount")])
	x$fert_kg[which(x$fert_kg <= 0)] <- NA
	x$om_kg <- rowSums(r10[, paste0("o_fert_", 1:3, "_amount")])
	x$om_kg[which(x$om_kg <= 0)] <- NA
	st <- tolower(r10$inoculant)
	x$seed_treatment <- NA
	x$seed_treatment[grep("apr|pron", st)] <- "Apron"
	x$seed_treatment[grep("seed ?rex|seedlex", st)] <- "Seedrex"
	x$seed_treatment[grep("fernkill", st)] <- "Fernkill"
	x$inoculated <- grepl("noculant|rhizobium|legume fix|^yes$", st) | grepl("rhizatex", tolower(r10$m_fert_1))
	x$variety_type <- NA
	x$variety_type[grep("climbing", x$rawcrop)] <- "climbing"
	x$variety_type[grep("bush", x$rawcrop)] <- "bush"
	# legumes that were not grown
	i <- is.na(x$field_size) & is.na(x$variety) & !(x$fertilizer_type %in% setdiff(x$fertilizer_type, c(NA, "none"))) & !(x$OM_type %in% setdiff(x$OM_type, c(NA, "none")))
	# but keep one if there is production and the area was not given
	k <- paste(x$hhid, x$crop)
	i <- i & !(k %in% paste(r11$farm_id, clean_crop(r11$legume))[which(r11$total_production > 0)] & !(k %in% k[!i]))
	x <- x[!i & !is.na(x$crop), ]
	# blank is none
	x$fertilizer_type[is.na(x$fertilizer_type)] <- "none"
	x$OM_type[is.na(x$OM_type)] <- "none"
	x$variety[grepl("^[0-9.]*$", x$variety)] <- NA
	i <- grepl("^local( v.*| seed| mix)?$", x$variety, ignore.case = TRUE)
	j <- grepl("^improv[a-z]*( v.*)?$", x$variety, ignore.case = TRUE)
	x$variety_type[i] <- ifelse(is.na(x$variety_type[i]), "local", paste0(x$variety_type[i], ";local"))
	x$variety_type[j] <- ifelse(is.na(x$variety_type[j]), "improved", paste0(x$variety_type[j], ";improved"))
	x$variety[i | j] <- NA
	x$variety[grepl("^c ?g ?7$", x$variety, ignore.case = TRUE)] <- "CG 7"
	x$variety[grepl("^tax 1448", x$variety, ignore.case = TRUE)] <- "TGx 1448-2E"
	x$variety <- gsub("^TGX ?", "TGx ", x$variety)
	x$variety <- gsub("^SAM-?NUT *", "SAMNUT ", x$variety, ignore.case = TRUE)
	k <- grepl("^[A-Z' ]+$", x$variety) & nchar(x$variety) > 4
	x$variety[k] <- carobiner::fix_name(tolower(x$variety[k]), "title")

	key <- x[, c("hhid", "crop")]
	d11 <- merge(aggregate(x[, c("field_size", "fert_kg", "om_kg")], key, sum),
			aggregate(x[, c("variety", "variety_type", "fertilizer_type", "OM_type", "seed_treatment")], key, paste_unique), by = c("hhid", "crop"))
	d11 <- merge(d11, aggregate(x["inoculated"], key, any), by = c("hhid", "crop"))

	# other crops
	x <- data.frame(hhid = r12$farm_id, crop = clean_crop(r12$crop))
	x <- cbind(x, inputs(r12))
	x$fert_kg <- apply(sapply(r12[, paste0("m_fert_", 1:3)], get_kg), 1, sum_na)
	x$om_kg <- apply(sapply(r12[, paste0("o_fert_", 1:3)], get_kg), 1, sum_na)
	# the amount is not given for all fertilizers
	i <- rowSums(!is.na(sapply(r12[, paste0("m_fert_", 1:3)], get_kg))) != rowSums(!is.na(r12[, paste0("m_fert_", 1:3)]))
	x$fert_kg[i] <- NA
	x$fertilizer_type[is.na(x$fertilizer_type)] <- "none"
	x$OM_type[is.na(x$OM_type)] <- "none"

	# pesticides are in six columns
	p <- apply(r12[, c(paste0("bio_pest_", 1:3), paste0("other_", 1:3))], 1, \(i) paste(tolower(i[!is.na(i)]), collapse = ";"))
	find_product <- function(p, products) {
		out <- rep("", length(p))
		for (n in names(products)) {
			i <- grepl(products[n], p)
			out[i] <- paste0(out[i], ifelse(out[i] == "", "", ";"), n)
		}
		out[out == ""] <- NA
		out
	}
	x$herbicide_product <- find_product(p, c(atrazine = "atraz|atras|atriz|atrax|attraz|attaz|altraz|adraz|afraz|tatraz|patraz",
		"paraquat dichloride" = "\\bgram|para ?-?f|dara force|paraquat|paracot|parafora", glyphosate = "round-up|sarosate", butachlor = "but+[ae]r? ?force|buto ?force|buta[ck]"))
	other <- "dragon|h[ae]rbicide|hab+icide|hercide|weed ?icide|weed off|weed well|condem|kon?dem|selecti?v?e?|st[au]mp|caliherb|shavit|mildrex"
	i <- grepl(other, p) & is.na(x$herbicide_product)
	x$herbicide_product[i] <- "unknown"
	x$insecticide_product <- find_product(p, c(carbaryl = "caba?ry|carbaryl|carborly|caborly|\\bseven", cypermethrin = "cyper|cypameth|cymeth|dymeth|sipmeth|seprine|lip[ic]+od|lipcord",
		DDT = "\\bddt", trichlorfon = "diptex", fenvalerate = "sumicombi|si[mn]ek|simocombe", deltamethrin = "deltamet", dimethoate = "dimothaete|\\broge?[ar]\\b", chlorpyrifos = "durbuban",
		endosulfan = "thiod|tiod|theodan", methidathion = "methodidate", methomyl = "lannet", "lambda-cyhalothrin" = "karate", "pirimiphos-methyl" = "actellic|attalick", unknown = "insecticide|insectant|diasol|fernkill|tamaron|themaron"))
	x$fungicide_product <- find_product(p, c(mancozeb = "dith|dethan|distane", metalaxyl = "ridom|ridon|rhidan|rhidon|lidom", benomyl = "benl|bentale|benbte", copper = "\\bcoop?per|copper"))
	x$pesticide_used <- grepl("pest", p) | !is.na(x$herbicide_product) | !is.na(x$insecticide_product) | !is.na(x$fungicide_product)
	x <- x[!is.na(x$crop), ]
	key <- x[, c("hhid", "crop")]
	d12 <- merge(aggregate(x[, c("fert_kg", "om_kg")], key, sum_na),
			aggregate(x[, c("fertilizer_type", "OM_type", "herbicide_product", "insecticide_product", "fungicide_product")], key, paste_unique), by = c("hhid", "crop"))
	d12 <- merge(d12, aggregate(x["pesticide_used"], key, any), by = c("hhid", "crop"))

### production
	x <- r11[, c("farm_id", "legume", "total_production", "amount_for_household", "amount_for_seeding", "amount_sold")]
	y <- r13[, c("farm_id", "crop", "total_production_ls", "amount_for_household", "amount_for_seed_etc", "amount_sold")]
	names(x) <- names(y) <- c("hhid", "crop", "crop_production", "crop_amount_consumed", "crop_amount_seed", "crop_amount_sold")
	x$crop <- clean_crop(x$crop)
	y$crop <- clean_crop(y$crop)
	# some legumes are in both tables
	y <- y[!(paste(y$hhid, y$crop) %in% paste(x$hhid, x$crop)[which(x$crop_production > 0)]), ]
	x <- x[!(paste(x$hhid, x$crop) %in% paste(y$hhid, y$crop)[which(y$crop_production > 0)]), ]
	x <- rbind(x, y)
	x <- x[!is.na(x$crop), ]
	x[which(x$crop_production <= 0 | x$crop_production > 50000), 3:6] <- NA
	for (v in c("crop_amount_consumed", "crop_amount_seed", "crop_amount_sold")) {
		x[which(x[[v]] > x$crop_production), v] <- NA
	}
	d13 <- aggregate(x[, 3:6], x[, 1:2], sum_na)

	x <- tolower(r14$hauls_purpose)
	use <- find_product(x, c("fed to livestock" = "feed|fedd|fodder|livestock|betail|animal|animl|cattle|poultry|fatt|goat|sheep|hay|stock$|aliment",
		"compost or manure" = "comp|manur|kraal|pit|fumier|dung|engrais|farm ?yard", "mulch" = "mulch|paillage|litter|bedding|cover",
		"left on the field" = "left (in|on) (the )?(field|farm|garden|thefield)|left to rot|leave|fertili[sz]|soil fertility|enfouis|spread|green manure|decompose",
		"sold" = "sale|sell|sold|market", "burned" = "burn|bunt|born$|ash |salt|magadi|cook", "discarded" = "dispos|throw|thrown away|waste|bin$|rubbish"))
	x <- data.frame(hhid = r14$farm_id, crop = clean_crop(r14$legume), residue_use = use)
	d14 <- aggregate(residue_use ~ hhid + crop, x, paste_unique)

### location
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

	# coordinates far from the other farms in the village
	k <- paste(d19$country, d19$adm2, d19$location)
	mlon <- ave(d19$longitude, k, FUN = \(i) median(i, na.rm = TRUE))
	mlat <- ave(d19$latitude, k, FUN = \(i) median(i, na.rm = TRUE))
	i <- which(d19$geo_from_source & !is.na(d19$location) & (abs(d19$longitude - mlon) > 0.3 | abs(d19$latitude - mlat) > 0.3))
	d19$longitude[i] <- mlon[i]
	d19$latitude[i] <- mlat[i]
	d19$elevation[i] <- NA
	d19$geo_from_source[i] <- FALSE

	d19$geo_source <- ifelse(!is.na(d19$latitude) & !d19$geo_from_source, "median of the other households in the village", NA)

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
	d19$geo_uncertainty <- ifelse(d19$geo_from_source, NA, 5000)
	for (lv in c("adm4", "adm3", "adm2", "adm1")) {
		a <- adm[adm$level == lv, ]
		k <- if (lv == "adm4") ifelse(d19$action == "mudete", "mudete", NA) else tolower(d19[[lv]])
		i <- match(paste(d19$country, k), paste(a$country, tolower(a$name)))
		j <- is.na(d19$latitude) & !is.na(i)
		d19$latitude[j] <- as.numeric(a$lat[i[j]])
		d19$longitude[j] <- as.numeric(a$lon[i[j]])
		d19$geo_uncertainty[j] <- as.numeric(a$unc[i[j]])
	}
	d19$geo_source[!d19$geo_from_source & is.na(d19$geo_source) & !is.na(d19$latitude)] <- "GeoNames"
	d19$geo_uncertainty[is.na(d19$latitude)] <- NA
	d19$geo_from_source[is.na(d19$latitude)] <- NA
	for (v in c("location", "adm3")) {
		i <- !is.na(d19[[v]])
		d19[[v]][i] <- carobiner::fix_name(d19[[v]][i], "title")
	}
	d19$action <- NULL
	d19 <- d19[!duplicated(d19$hhid), ]

### combine
	d <- merge(d11, d12, by = c("hhid", "crop"), all = TRUE)
	# for the legumes that are in both tables
	for (v in c("fertilizer_type", "OM_type", "fert_kg", "om_kg")) {
		x <- d[[paste0(v, ".x")]]
		y <- d[[paste0(v, ".y")]]
		d[[v]] <- ifelse(is.na(x) | (x == "none" & !is.na(y)), y, x)
		d[[paste0(v, ".x")]] <- d[[paste0(v, ".y")]] <- NULL
	}
	d <- merge(d, d13, by = c("hhid", "crop"), all = TRUE)
	d <- merge(d, d14, by = c("hhid", "crop"), all.x = TRUE)
	d <- merge(d, dcrop, by = c("hhid", "crop"), all.x = TRUE)

	legumes <- c("common bean", "soybean", "groundnut", "cowpea", "bambara groundnut", "mung bean", "pigeon pea", "pea", "faba bean", "lentil", "velvet bean", "pulse")
	i <- is.na(d$field_size)
	d$field_size[i] <- d$field_area[i]
	d$field_area <- NULL

	# very small areas are kept, but not used to compute yields and rates
	area <- ifelse(d$field_size < 0.001, NA, d$field_size)
	d$yield <- d$crop_production / area
	mx <- rep(20000, nrow(d))
	mx[d$crop %in% legumes] <- 5000
	mx[d$crop %in% c("maize", "sorghum", "millet", "pearl millet", "finger millet", "rice", "wheat")] <- 10000
	mx[d$crop %in% c("cassava", "sweetpotato", "potato", "yam", "taro", "banana", "sugarcane")] <- 60000
	d$yield[which(d$yield > mx)] <- NA
	d$percentage_sold <- 100 * d$crop_amount_sold / d$crop_production

	d$fertilizer_amount <- ifelse(d$fertilizer_type == "none", 0, d$fert_kg / area)
	d$fertilizer_amount[which(d$fertilizer_amount > 1000)] <- NA
	d$OM_used <- d$OM_type != "none"
	d$OM_amount <- ifelse(d$OM_used, d$om_kg / area, 0)
	d$OM_amount[which(d$OM_amount > 50000)] <- NA
	d$fert_kg <- d$om_kg <- NULL

	# N, P2O5, K2O; the grade of NPK and of the compounds is not known
	comp <- data.frame(type = c("none", "urea", "DAP", "SSP", "TSP", "CAN", "AN", "DAS", "gypsum", "lime"),
		N = c(0, 46, 18, 0, 0, 27, 34, 21, 0, 0), P = c(0, 0, 46, 18, 46, 0, 0, 0, 0, 0), K = 0)
	i <- match(d$fertilizer_type, comp$type)
	rate <- function(p) ifelse(p == 0, 0, d$fertilizer_amount * p / 100)
	d$N_fertilizer <- rate(comp$N[i])
	d$P_fertilizer <- rate(comp$P[i]) / 2.29
	d$K_fertilizer <- rate(comp$K[i])

	d$herbicide_used <- !is.na(d$herbicide_product)
	d$insecticide_used <- !is.na(d$insecticide_product)
	d$fungicide_used <- !is.na(d$fungicide_product)
	i <- is.na(d$pesticide_used)
	d[i, c("herbicide_used", "insecticide_used", "fungicide_used")] <- NA
	# type not known
	i <- which(d$pesticide_used & !d$herbicide_used & !d$insecticide_used & !d$fungicide_used)
	d[i, c("herbicide_used", "insecticide_used", "fungicide_used")] <- NA

	d$yield_part <- NA_character_
	d$yield_part[d$crop %in% c(legumes, "sunflower", "sesame", "coffee", "cocoa")] <- "seed"
	d$yield_part[d$crop %in% c("maize", "sorghum", "millet", "pearl millet", "finger millet", "rice", "wheat")] <- "grain"
	d$yield_part[d$crop %in% c("cassava", "sweetpotato", "carrot", "turnip")] <- "roots"
	d$yield_part[d$crop %in% c("potato", "yam", "taro")] <- "tubers"
	d$yield_part[d$crop %in% c("onion", "garlic")] <- "bulbs"
	d$yield_part[d$crop == "ginger"] <- "rhizome"
	d$yield_part[d$crop %in% c("kale", "amaranth", "cabbage", "lettuce", "forage legume", "napier grass", "tea", "tobacco", "vegetable")] <- "leaves"
	d$yield_part[d$crop %in% c("banana", "tomato", "watermelon", "pineapple", "mango", "eggplant", "pepper", "okra", "pumpkin", "cucumber", "cotton", "fruit")] <- "fruit"
	d$yield_part[d$crop == "sugarcane"] <- "stems"
	d$yield_isfresh <- ifelse(is.na(d$yield), NA, TRUE)

	d <- merge(d19, d, by = "hhid")
	d <- d[!(d$hhid %in% copied), ]
	for (x in list(d1, d2, d3, d4, d5, d6, d7, d8, d9, d10)) {
		d <- merge(d, x, by = "hhid", all.x = TRUE)
	}

	# the household is the unit of the survey
	d$trial_id <- d$hhid
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	dlong <- dlong[dlong$hhid %in% d$hhid, ]

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}
