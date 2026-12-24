# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# crop: roman, cactus, feto, green pepper, kazmir, custard apple
# crop: sacred basil, timiz kimem, white lumin, grazing land, temporary grass
# crop: forest land/ eucalyptus tree, comtatie, nl20f, boye/yam
# crop: mego, pijapin, keenkech, amboshika, giramta
# crop: wechino, wepal, achino
# crop: other case crops, other cereal, other fruits, other land
# crop: other oil seed, other pulses, other root crops, other spices, other vegetable, others
# yield_part: bolls

## NEW VARIABLES
# crop_area: area allocated to the crop, in hectares.

carob_script <- function(path) {

"
Ethiopia - Socioeconomic Survey 2013-2014

The Ethiopian Socioeconomic Survey (ESS) is a collaborative project between the Central Statistics Agency of Ethiopia (CSA) and the World Bank Living Standards Measurement Study- Integrated Surveys on Agriculture (LSMS-ISA) team. The objective of the LSMS-ISA is to collect multi-topic panel household level data with a special focus on improving agriculture statistics and the link between agriculture and other sectors of the economy. The project also aims to build capacity, share knowledge across countries, and improve survey methodologies and technology. The specific objectives of the ESS are: - Development of an innovative model for collecting agricultural data in conjunction with household data; - Strengthening the capacity to generate a sustainable system for producing accurate and timely information on agricultural households in Ethiopia; - Development of a model of inter-institutional collaboration between the CSA and relevant federal and local government agencies as well as national and international research and development partners; and - Comprehensive analysis of household income, well-being, and socio-economic characteristics of households in rural areas and small towns. The ESS contains several innovative features: - Integration of household welfare data with agricultural data; - Creation of a panel data set that can be used to study welfare dynamics, the role of agriculture in development and the changes over time in health, education and labor activities, inter alia;. - Collection of information on the network of buyers and sellers of goods with which the household interacts; - Expanding the use of GPS units for measuring agricultural land areas; - Involvement of multiple actors in government, academia and the donor community in the development of the survey and its contents as well as its implementation and analysis; - Creation of publicly available micro data sets for researchers and policy makers;
"

	issues <- "
	MILLET is kept as millet; the crop list does not name the species.
	RED PEPPER and GREEN PEPPER are kept as reported; the crop list does not separate chili and sweet pepper.
	Boye/yam is kept as boye/yam; the crop list does not separate the crops.
	Forest land/ eucalyptus tree is kept as reported; the crop list does not separate them.
	DAP grade is not stated; N and P use the carob DAP grade.
	The kilogram harvest estimate disagrees with the conversion factor for some local units.
	Rope-and-compass area and GPS area disagree on many fields.
	Very small field areas give extreme yields; kept as reported.
	Holder-level tree, fruit, and root harvest is not split across fields.
	Published offset coordinates fall in Sudan; kept as published.
"

	notes <- "
	Public coordinates are offset EA averages; the BID sets the known offset range to 10 km.
	Household id is household_id2, the key used by the geovariable file.
	Field area uses GPS square metres, otherwise rope-and-compass area, otherwise farmer area.
	The BID treats rope-and-compass area as a standard land measure; it is stored as square metres.
	Farmer hectares and square metres are converted; timad, boy, senga, and kert use the woreda conversion file.
	Local-unit farmer area stays missing when the woreda conversion file has no matching factor.
	Harvest kilograms use Crop_CF_Wave2 regional factors and the conversion-factor unit code.
	Kilogram and quintal harvests are kilograms and 100 kg when the conversion-factor unit is missing.
	The kilogram harvest estimate is not used.
	Exact duplicate harvest rows agree and are dropped once.
	Planting dates convert Ethiopian-calendar year and month codes to Gregorian year-month.
	GODERE is stored as taro; HARICOT BEANS is stored as common bean; HORSE BEANS is stored as faba bean.
	NUEG is stored as niger; CHAT is stored as khat; BEER ROOT is stored as beetroot; BLACK PEPPER is stored as pepper.
	DATES is stored as date palm; SISAL is stored as sisal.
	Harvest rows with a blank crop name use the crop-code label.
	Planting years outside Ethiopian years 1953-2006 are set to missing.
	Urea nitrogen uses 46 percent N.
	Urea and DAP quantities are kilograms on the questionnaire.
	Irrigation other-specify borehole and piped water use the matching irrigation-source terms.
	Section 12 harvest is kilograms and is used only when the holder has one field of that crop and the holder-crop key is unique.
	MISSING: harvest year, harvest moisture, organic fertilizer quantity, irrigation method.
	NOT PROCESSED: crop-unit pairs without a conversion factor, seed quantities, labour, sales, livestock, household modules.
	NOT PROCESSED: tilm and other-specify area units.
	NOT PROCESSED: section 12 harvests with repeated holder-crop keys or more than one field of the crop.
"

	uri <- "doi:10.48529/td1q-et67"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group, protocol = "LSMS")
	if (is.null(ff)) return(TRUE)

	meta <- carobiner::get_metadata(uri, path, group, major = 1, minor = 0,
		data_organization = "ESS; WB",
		publication = NA,
		project = "LSMS-ISA",
		design = NA,
		data_type = "survey",
		treatment_vars = NA,
		response_vars = "yield",
		carob_contributor = NA,
		carob_LLM = "GPT-6 Luna",
		carob_date = "202?-??-??",
		carob_completion = 50,
		carob_effort = 0,
		data_citation = "Central Statistical Agency; Living Standards Measurement Study Team. Ethiopia - Socioeconomic Survey 2013-2014. World Bank. https://doi.org/10.48529/td1q-et67"
	)

	f3 <- ff[basename(ff) == "sect3_pp_w2.csv"]
	f4 <- ff[basename(ff) == "sect4_pp_w2.csv"]
	f9 <- ff[basename(ff) == "sect9_ph_w2.csv"]
	f12 <- ff[basename(ff) == "sect12_ph_w2.csv"]
	fpg <- ff[basename(ff) == "Pub_ETH_PlotGeovariables_Y2.csv"]
	fg <- ff[basename(ff) == "Pub_ETH_HouseholdGeovars_Y2.csv"]
	fc <- ff[basename(ff) == "ET_local_area_unit_conversion.csv"]
	fk <- ff[basename(ff) == "Crop_CF_Wave2.csv"]

	r3 <- read.csv(f3, stringsAsFactors = FALSE, colClasses = "character")
	r4 <- read.csv(f4, stringsAsFactors = FALSE, colClasses = "character")
	r9 <- read.csv(f9, stringsAsFactors = FALSE, colClasses = "character")
	r12 <- read.csv(f12, stringsAsFactors = FALSE, colClasses = "character")
	rg <- read.csv(fg, stringsAsFactors = FALSE, colClasses = "character")
	rpg <- read.csv(fpg, stringsAsFactors = FALSE, colClasses = "character")
	rcf <- read.csv(fc, stringsAsFactors = FALSE, colClasses = "character")
	rk <- read.csv(fk, stringsAsFactors = FALSE, colClasses = "character")
	# Exact duplicate harvest rows agree on the harvest fields.
	r9 <- r9[!duplicated(r9), ]

	num <- function(x) {
		x <- trimws(x)
		x[x == ""] <- NA
		as.numeric(x)
	}

	# Ethiopian month codes use Gregorian month names; the year is Ethiopian.
	ec_ym <- function(year, month) {
		out <- rep(NA_character_, length(year))
		ok <- !is.na(year) & !is.na(month) & year >= 1953 & year <= 2006 & month %in% 1:13
		gy <- year[ok] + ifelse(month[ok] <= 4, 7, 8)
		gm <- ifelse(month[ok] <= 4, month[ok] + 8, ifelse(month[ok] == 13, 9, month[ok] - 4))
		out[ok] <- sprintf("%d-%02d", gy, gm)
		out
	}

	# BID: multiply quantity by the regional crop conversion factor; the region columns already fall back to the national factor.
	crop_kg <- function(crop, unit, qty, region) {
		key <- paste(num(rk$crop_code), num(rk$unit_cd))
		i <- match(paste(num(crop), num(unit)), key)
		cf <- num(rk$mean_cf_nat)[i]
		reg <- as.character(num(region))
		cf[reg == "1"] <- num(rk$mean_cf1)[i[reg == "1"]]
		cf[reg == "2"] <- num(rk$mean_cf2)[i[reg == "2"]]
		cf[reg == "3"] <- num(rk$mean_cf3)[i[reg == "3"]]
		cf[reg == "4"] <- num(rk$mean_cf4)[i[reg == "4"]]
		cf[reg == "6"] <- num(rk$mean_cf6)[i[reg == "6"]]
		cf[reg == "7"] <- num(rk$mean_cf7)[i[reg == "7"]]
		cf[reg == "12"] <- num(rk$mean_cf12)[i[reg == "12"]]
		cf[reg %in% c("5", "13", "15")] <- num(rk$mean_cf99)[i[reg %in% c("5", "13", "15")]]
		qty * cf
	}

	code_name <- c(
		"1" = "BARLEY", "2" = "MAIZE", "3" = "MILLET", "4" = "OATS", "5" = "RICE", "6" = "SORGHUM",
		"7" = "TEFF", "8" = "WHEAT", "9" = "ROMAN", "10" = "CASSAVA", "11" = "CHICK PEAS",
		"12" = "HARICOT BEANS", "13" = "HORSE BEANS", "14" = "LENTILS", "15" = "FIELD PEAS",
		"16" = "VETCH", "17" = "GIBTO", "18" = "SOYA BEANS", "19" = "CACTUS", "20" = "FENNEL",
		"21" = "CASTOR BEANS", "22" = "COTTON SEED", "23" = "LINESEED", "24" = "GROUND NUTS",
		"25" = "NUEG", "26" = "RAPE SEED", "27" = "SESAME", "28" = "SUNFLOWER", "29" = "MEGO",
		"30" = "SAVORY", "31" = "BLACK CUMIN", "32" = "BLACK PEPPER", "33" = "CARDAMON",
		"34" = "CHILIES", "35" = "CINNAMON", "36" = "FENUGREEK", "37" = "GINGER", "38" = "RED PEPPER",
		"39" = "TUMERIC", "40" = "WHITE LUMIN", "41" = "APPLES", "42" = "BANANAS", "43" = "GRAPES",
		"44" = "LEMONS", "45" = "MANDARINS", "46" = "MANGOS", "47" = "ORANGES", "48" = "PAPAYA",
		"49" = "PINAPPLES", "50" = "CITRON", "51" = "BEER ROOT", "52" = "CABBAGE", "53" = "CARROT",
		"54" = "CAULIFLOWER", "55" = "GARLIC", "56" = "KALE", "57" = "LETTUCE", "58" = "ONION",
		"59" = "GREEN PEPPER", "60" = "POTATOES", "61" = "PUMPKINS", "62" = "SWEET POTATO",
		"63" = "TOMATOES", "64" = "GODERE", "65" = "GUAVA", "66" = "PEACH", "67" = "MUSTARD",
		"68" = "FETO", "69" = "SPINACH", "70" = "GREEN BEANS", "71" = "CHAT", "72" = "COFFEE",
		"73" = "COTTON", "74" = "ENSET", "75" = "GESHO", "76" = "SUGAR CANE", "77" = "TEA",
		"78" = "TOBACCO", "79" = "CORIANDER", "80" = "SACRED BASIL", "81" = "RUE", "82" = "GISHITA",
		"83" = "WATERMELON", "84" = "AVOCADOS", "85" = "GRAZING LAND", "86" = "TEMPORARY GR",
		"89" = "Forest land/ eucalyptus tree", "95" = "Boye/yam", "97" = "PIJAPIN", "98" = "OTHER ROOT C",
		"99" = "OTHER LAND", "100" = "NL20F", "101" = "WECHINO", "103" = "WEPAL", "104" = "KEENKECH",
		"106" = "DATES", "107" = "ACHINO", "108" = "AMBOSHIKA", "109" = "SISAL", "110" = "GIRAMTA",
		"111" = "COMTATIE", "112" = "KAZMIR", "113" = "STRAWBERRY", "114" = "SHIFERAW",
		"115" = "OTHER FRUITS", "116" = "TIMIZ KIMEM", "117" = "OTHER SPICES", "118" = "OTHER PULSES",
		"119" = "OTHER OIL SEED", "120" = "OTHER CEREAL", "121" = "OTHER CASE CROPS",
		"122" = "OTHERS", "123" = "OTHER VEGETABLE"
	)

	crop_map <- c(
		"APPLES" = "apple", "AVOCADOS" = "avocado", "BANANAS" = "banana", "BARLEY" = "barley",
		"BEER ROOT" = "beetroot", "BLACK CUMIN" = "black cumin", "BLACK PEPPER" = "pepper",
		"CABBAGE" = "cabbage", "CARDAMON" = "cardamom", "CARROT" = "carrot", "CASSAVA" = "cassava",
		"CASTOR BEANS" = "castor bean", "CAULIFLOWER" = "cauliflower", "CHAT" = "khat",
		"CHICK PEAS" = "chickpea", "CHILIES" = "chili pepper", "CINNAMON" = "cinnamon",
		"CITRON" = "citron", "COFFEE" = "coffee", "CORIANDER" = "coriander", "COTTON" = "cotton",
		"ENSET" = "enset", "FENNEL" = "fennel", "FENUGREEK" = "fenugreek", "FIELD PEAS" = "pea",
		"GARLIC" = "garlic", "GESHO" = "gesho", "GINGER" = "ginger", "GODERE" = "taro",
		"GRAPES" = "grape", "GROUND NUTS" = "groundnut", "GUAVA" = "guava",
		"HARICOT BEANS" = "common bean", "HORSE BEANS" = "faba bean", "KALE" = "kale",
		"LEMONS" = "lemon", "LENTILS" = "lentil", "LETTUCE" = "lettuce", "LINESEED" = "linseed",
		"MAIZE" = "maize", "MANDARINS" = "mandarin", "MANGOS" = "mango", "MILLET" = "millet",
		"MUSTARD" = "mustard", "NUEG" = "niger", "OATS" = "oats", "ONION" = "onion",
		"ORANGES" = "orange", "PAPAYA" = "papaya", "PEACH" = "peach", "PINAPPLES" = "pineapple",
		"POTATOES" = "potato", "PUMPKINS" = "pumpkin", "RAPE SEED" = "rapeseed", "RICE" = "rice",
		"SESAME" = "sesame", "SORGHUM" = "sorghum", "SOYA BEANS" = "soybean", "SPINACH" = "spinach",
		"STRAWBERRY" = "strawberry", "SUGAR CANE" = "sugarcane", "SUNFLOWER" = "sunflower",
		"SWEET POTATO" = "sweetpotato", "TEA" = "tea", "TEFF" = "teff", "TOBACCO" = "tobacco",
		"TOMATOES" = "tomato", "TUMERIC" = "turmeric", "VETCH" = "vetch", "WATERMELON" = "watermelon",
		"WHEAT" = "wheat", "TEMPORARY GR" = "temporary grass", "OTHER ROOT C" = "other root crops",
		"OTHER ROOT CROPS" = "other root crops", "FOREST LAND" = "forest land", "COMTATIE" = "comtatie",
		"DATES" = "date palm", "SISAL" = "sisal", "RUE" = "rue"
	)

	part_map <- c(
		"apple" = "fruit", "avocado" = "fruit", "banana" = "fruit", "barley" = "grain",
		"beetroot" = "roots", "black cumin" = "seed", "pepper" = "seed", "cabbage" = "leaves",
		"cardamom" = "seed", "carrot" = "roots", "cassava" = "roots", "castor bean" = "seed",
		"cauliflower" = "flowers", "khat" = "leaves", "chickpea" = "seed", "chili pepper" = "fruit",
		"cinnamon" = "stems", "citron" = "fruit", "coffee" = "seed", "coriander" = "seed",
		"cotton" = "bolls", "enset" = "rhizome", "fennel" = "seed", "fenugreek" = "seed",
		"pea" = "seed", "garlic" = "bulbs", "gesho" = "leaves", "ginger" = "rhizome",
		"taro" = "roots", "grape" = "fruit", "groundnut" = "seed", "guava" = "fruit",
		"common bean" = "seed", "faba bean" = "seed", "kale" = "leaves", "lemon" = "fruit",
		"lentil" = "seed", "lettuce" = "leaves", "linseed" = "seed", "maize" = "grain",
		"mandarin" = "fruit", "mango" = "fruit", "millet" = "grain", "mustard" = "seed",
		"niger" = "seed", "oats" = "grain", "onion" = "bulbs", "orange" = "fruit",
		"papaya" = "fruit", "peach" = "fruit", "pineapple" = "fruit", "potato" = "tubers",
		"pumpkin" = "fruit", "rapeseed" = "seed", "rice" = "grain", "rue" = "leaves",
		"sesame" = "seed", "sorghum" = "grain", "soybean" = "seed", "spinach" = "leaves",
		"strawberry" = "fruit", "sugarcane" = "stems", "sunflower" = "seed", "sweetpotato" = "roots",
		"tea" = "leaves", "teff" = "grain", "tobacco" = "leaves", "tomato" = "fruit",
		"turmeric" = "rhizome", "vetch" = "aboveground biomass", "watermelon" = "fruit",
		"wheat" = "grain", "date palm" = "fruit", "sisal" = "leaves"
	)

	farm_qty <- num(r3$pp_s3q02_a)
	unit <- num(r3$pp_s3q02_c)
	farm_ha <- rep(NA_real_, nrow(r3))
	farm_ha[!is.na(unit) & unit == 1] <- farm_qty[!is.na(unit) & unit == 1]
	farm_ha[!is.na(unit) & unit == 2] <- farm_qty[!is.na(unit) & unit == 2] / 10000
	cf_key <- paste(num(rcf$region), num(rcf$zone), num(rcf$woreda), num(rcf$local_unit))
	cf_m2 <- num(rcf$conversion)
	loc <- !is.na(unit) & unit %in% 3:6
	cf_i <- match(paste(num(r3$saq01), num(r3$saq02), num(r3$saq03), num(r3$pp_s3q02_c))[loc], cf_key)
	farm_ha[loc] <- farm_qty[loc] * cf_m2[cf_i] / 10000
	farm_ha[!is.na(farm_ha) & farm_ha <= 0] <- NA

	gps_ha <- num(r3$pp_s3q05_a) / 10000
	gps_ha[is.na(gps_ha) | gps_ha <= 0] <- NA
	rope_ha <- num(r3$pp_s3q08_b) / 10000
	rope_ha[is.na(rope_ha) | rope_ha <= 0] <- NA
	plot_ha <- gps_ha
	plot_ha[is.na(plot_ha)] <- rope_ha[is.na(plot_ha)]
	plot_ha[is.na(plot_ha)] <- farm_ha[is.na(plot_ha)]

	urea <- num(r3$pp_s3q16_a)
	dap <- num(r3$pp_s3q19_a)
	used_urea <- r3$pp_s3q15 == "1"
	used_dap <- r3$pp_s3q18 == "1"
	used_oth <- r3$pp_s3q20a == "1"
	amt <- rowSums(cbind(urea, dap), na.rm = TRUE)
	amt[is.na(urea) & is.na(dap)] <- NA
	amt[(used_urea & is.na(urea)) | (used_dap & is.na(dap)) | used_oth] <- NA
	n_kg <- ifelse(!is.na(urea), urea * 0.46, 0) + ifelse(!is.na(dap), dap * 0.18, 0)
	p_kg <- ifelse(!is.na(dap), dap * 0.201, 0)
	n_kg[(used_urea & is.na(urea)) | (used_dap & is.na(dap)) | used_oth] <- NA
	p_kg[(used_dap & is.na(dap)) | used_oth] <- NA
	none_fert <- r3$pp_s3q14 == "2"
	amt[none_fert] <- 0
	n_kg[none_fert] <- 0
	p_kg[none_fert] <- 0
	lab <- rep(NA_character_, nrow(r3))
	lab[used_urea] <- "urea"
	lab[used_dap] <- ifelse(is.na(lab[used_dap]), "DAP", paste(lab[used_dap], "DAP", sep = "; "))
	lab[used_oth] <- ifelse(is.na(lab[used_oth]), "other chemical fertilizer", paste(lab[used_oth], "other chemical fertilizer", sep = "; "))
	lab[none_fert] <- "none"

	om <- rep(NA, nrow(r3))
	om[r3$pp_s3q21 == "1" | r3$pp_s3q23 == "1" | r3$pp_s3q25 == "1"] <- TRUE
	om[r3$pp_s3q21 == "2" & r3$pp_s3q23 == "2" & r3$pp_s3q25 == "2"] <- FALSE

	src <- rep(NA_character_, nrow(r3))
	src[r3$pp_s3q13 == "1"] <- "river"
	src[r3$pp_s3q13 == "2"] <- "lake"
	src[r3$pp_s3q13 == "3"] <- "pond"
	src[r3$pp_s3q13 == "4"] <- "harvested rainwater"
	oth_src <- trimws(r3$pp_s3q13_other)
	src[r3$pp_s3q13 == "5" & grepl("borehole", oth_src, ignore.case = TRUE)] <- "groundwater"
	src[r3$pp_s3q13 == "5" & grepl("piped", oth_src, ignore.case = TRUE)] <- "piped supply"
	src[r3$pp_s3q13 == "5" & grepl("spring", oth_src, ignore.case = TRUE)] <- "spring"
	src[r3$pp_s3q13 == "5" & grepl("harvest", oth_src, ignore.case = TRUE)] <- "harvested rainwater"
	src[r3$pp_s3q13 == "5" & is.na(src)] <- "unknown"

	adm <- c("1" = "Tigray", "2" = "Afar", "3" = "Amhara", "4" = "Oromia", "5" = "Somali",
		"6" = "Benshangul-Gumaz", "7" = "Southern Nations, Nationalities",
		"12" = "Gambela Peoples", "13" = "Harari People", "14" = "Addis Abeba", "15" = "Dire Dawa")

	d3 <- data.frame(
		holder_id = r3$holder_id,
		hhid = r3$household_id2,
		parcel_id = r3$parcel_id,
		field_id_raw = r3$field_id,
		adm1 = unname(adm[as.character(num(r3$saq01))]),
		field_size = plot_ha,
		irrigated = ifelse(r3$pp_s3q12 == "1", TRUE, ifelse(r3$pp_s3q12 == "2", FALSE, NA)),
		irrigation_source = src,
		fertilizer_amount_kg = amt,
		N_kg = n_kg,
		P_kg = p_kg,
		fertilizer_type = lab,
		OM_used = om,
		stringsAsFactors = FALSE
	)
	# stopifnot(!anyDuplicated(d3[, c("holder_id", "parcel_id", "field_id_raw")]))

	share <- num(r4$pp_s4q03) / 100
	share[r4$pp_s4q02 == "1" & is.na(share)] <- 1
	share[!is.na(share) & (share <= 0 | share > 1)] <- NA
	raw_crop <- trimws(r4$pp_s4q01_a)
	raw_crop[raw_crop == "" | is.na(raw_crop)] <- unname(code_name[as.character(num(r4$crop_code[raw_crop == "" | is.na(raw_crop)]))])
	crop <- unname(crop_map[raw_crop])
	crop[is.na(crop)] <- tolower(raw_crop[is.na(crop)])
	crop[crop == ""] <- NA
	bioc <- rep(NA, nrow(r4))
	bioc[r4$pp_s4q05 == "1" | r4$pp_s4q06 == "1" | r4$pp_s4q07 == "1"] <- TRUE
	bioc[r4$pp_s4q05 == "2" & r4$pp_s4q06 == "2" & r4$pp_s4q07 == "2"] <- FALSE
	d4 <- data.frame(
		holder_id = r4$holder_id,
		hhid = r4$household_id2,
		parcel_id = r4$parcel_id,
		field_id_raw = r4$field_id,
		crop_code = as.character(num(r4$crop_code)),
		crop = crop,
		share = share,
		planting_date = ec_ym(num(r4$pp_s4q12_b), num(r4$pp_s4q12_a)),
		variety_type = ifelse(r4$pp_s4q11 == "1", "local", ifelse(r4$pp_s4q11 == "2", "improved", NA)),
		biocide_used = bioc,
		stringsAsFactors = FALSE
	)
	# stopifnot(!anyDuplicated(d4[, c("holder_id", "parcel_id", "field_id_raw", "crop_code")]))

	prod <- crop_kg(r9$crop_code, r9$ph_s9q04_b_cf, num(r9$ph_s9q04_a), r9$saq01)
	miss_cf <- is.na(num(r9$ph_s9q04_b_cf))
	kg_row <- miss_cf & !is.na(num(r9$ph_s9q04_b)) & num(r9$ph_s9q04_b) == 1
	qt_row <- miss_cf & !is.na(num(r9$ph_s9q04_b)) & num(r9$ph_s9q04_b) == 2
	prod[kg_row] <- num(r9$ph_s9q04_a)[kg_row]
	prod[qt_row] <- num(r9$ph_s9q04_a)[qt_row] * 100
	prod[r9$ph_s9q03 == "2"] <- NA
	raw_h <- trimws(r9$ph_s9q0d)
	raw_h[raw_h == "" | is.na(raw_h)] <- unname(code_name[as.character(num(r9$crop_code[raw_h == "" | is.na(raw_h)]))])
	d9 <- data.frame(
		holder_id = r9$holder_id,
		hhid = r9$household_id2,
		parcel_id = r9$parcel_id,
		field_id_raw = r9$field_id,
		crop_code = as.character(num(r9$crop_code)),
		crop_h = raw_h,
		prod_kg = prod,
		stringsAsFactors = FALSE
	)
	# stopifnot(!anyDuplicated(d9[, c("holder_id", "parcel_id", "field_id_raw", "crop_code")]))

	d <- merge(d4, d9, by = c("holder_id", "hhid", "parcel_id", "field_id_raw", "crop_code"), all = TRUE)
	miss_crop <- is.na(d$crop) | d$crop == ""
	d$crop[miss_crop] <- unname(crop_map[d$crop_h[miss_crop]])
	still <- miss_crop & (is.na(d$crop) | d$crop == "")
	d$crop[still] <- tolower(d$crop_h[still])
	d$crop[d$crop == ""] <- NA

	# Section 12 harvest is kilograms for the holder, not the field.
	prod12 <- num(r12$ph_s12q03)
	d12 <- data.frame(
		holder_id = r12$holder_id,
		crop_code = as.character(num(r12$crop_code)),
		prod12 = prod12,
		stringsAsFactors = FALSE
	)
	d12 <- d12[!is.na(d12$prod12) & d12$crop_code != "" & !is.na(d12$crop_code), ]
	d12 <- d12[!duplicated(d12[, c("holder_id", "crop_code")]) & !duplicated(d12[, c("holder_id", "crop_code")], fromLast = TRUE), ]
	nfield <- ave(rep(1, nrow(d)), d$holder_id, d$crop_code, FUN = length)
	one <- nfield == 1 & is.na(d$prod_kg)
	hit <- match(paste(d$holder_id, d$crop_code), paste(d12$holder_id, d12$crop_code))
	d$prod_kg[one] <- d12$prod12[hit[one]]

	d <- merge(d, d3, by = c("holder_id", "hhid", "parcel_id", "field_id_raw"), all.x = TRUE)
	dgeo <- data.frame(
		hhid = rg$household_id2,
		longitude = num(rg$lon_dd_mod),
		latitude = num(rg$lat_dd_mod),
		elevation = num(rg$srtm),
		stringsAsFactors = FALSE
	)
	# stopifnot(!anyDuplicated(dgeo$hhid))
	d <- merge(d, dgeo, by = "hhid", all.x = TRUE)
	# Prefer the published plot elevation where the plot identifiers match.
	plot_key <- paste(rpg$holder_id, rpg$parcel_id, rpg$field_id, sep = "_")
	field_key <- paste(d$holder_id, d$parcel_id, d$field_id_raw, sep = "_")
	plot_elevation <- num(rpg$plot_srtm)[match(field_key, plot_key)]
	d$elevation[!is.na(plot_elevation)] <- plot_elevation[!is.na(plot_elevation)]

	d$yield_part <- unname(part_map[d$crop])
	d$crop_area <- d$field_size * d$share
	d$yield <- d$prod_kg / d$crop_area
	d$fertilizer_amount <- d$fertilizer_amount_kg / d$field_size
	d$N_fertilizer <- d$N_kg / d$field_size
	d$P_fertilizer <- d$P_kg / d$field_size
	d$K_fertilizer <- ifelse(!is.na(d$fertilizer_amount) & d$fertilizer_type %in% c("none", "urea", "DAP", "urea; DAP"), 0, NA)
	d$country <- "Ethiopia"
	d$geo_from_source <- !is.na(d$longitude) & !is.na(d$latitude)
	d$geo_uncertainty <- ifelse(d$geo_from_source, 10000, NA)
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_isfresh <- NA
	d$plot_id <- paste(d$holder_id, d$parcel_id, d$field_id_raw, sep = "_")
	d$field_id <- d$plot_id
	d$intercropped <- FALSE
	# Crop names checked against regional references.
	# https://agris.fao.org/search/en/providers/125088/records/68514ae8aab9439e79fc030e
	# https://apps.worldagroforestry.org/usefultrees/pdflib/Annona_senegalensis_ETH.pdf (also used for other custard apples)
	# https://repository.ju.edu.et/bitstream/handle/123456789/2721/Mitiku%20Mununda.pdf?sequence=1
	crop_translation <- c(
		"gishita" = "custard apple",
		"shiferaw" = "moringa",
		"gibto" = "white lupin"
	)
	translated_crop <- match(d$crop, names(crop_translation))
	d$crop[!is.na(translated_crop)] <- unname(crop_translation[translated_crop[!is.na(translated_crop)]])
	d$intercrops <- NA_character_
	key <- d$plot_id
	for (i in split(seq_along(key), key)) {
		crops <- unique(d$crop[i])
		crops <- crops[!is.na(crops)]
		if (length(crops) > 1) {
			d$intercropped[i] <- TRUE
			for (j in i) {
				d$intercrops[j] <- paste(setdiff(crops, d$crop[j]), collapse = ";")
			}
		}
	}
	d$trial_id <- make.unique(paste(d$hhid, d$plot_id, d$crop, sep = "_"))

	d[c("N_kg", "P_kg", "crop_code", "crop_h", "fertilizer_amount_kg", "field_id_raw", "holder_id", "parcel_id", "prod_kg", "share")] <- NULL
	# stopifnot(!anyDuplicated(d$trial_id))

	carobiner::write_files(path, meta, d, notes = notes, issues = issues)
}
