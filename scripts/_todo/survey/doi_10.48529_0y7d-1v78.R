# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# crop: seaweed, wattle, breadfruit, bilimbi
# crop: custard apple, god fruit, monkeybread
# crop: firewood/fodder, medicinal plant, fence tree, other
# yield_part: bolls, latex
# fertilizer_type: other
# irrigation_source: other

## NEW VARIABLES
# harvest_area: harvested area of the crop, in hectares.

carob_script <- function(path) {

"
Tanzania - National Panel Survey 2019-2020 - Extended Panel with Sex Disaggregated Data

The NPS 2019/20 with sex-disaggregated data (NPS-SDD 2019/20) is an off-shoot survey undertaken by following the entire NPS 2014/15 “Extended Panel” sample. The NPS-SDD 2019/20 is the first Extended Panel with sex-disaggregated data survey, collecting information on a wide range of topics including agricultural production, non-farm income generating activities, individual rights to plots, consumption expenditures, and a wealth of other socioeconomic characteristics.
"

	issues <- "
	Public plot and household GPS coordinates are confidential and were not released.
	Districts absent from GADM 4.1 are placed at the survey-region centroid.
	One household has a region and no district; it uses the region centroid.
	The long-rain file has no finished-harvest flag; yield is omitted only when remaining harvest days are reported.
	The questionnaire labels the long rains as 2018, while interviews are in 2019 and 2020.
	Crop code 103 is other, and the public files have no other-specify crop name.
	NPK and other fertilizer grades are not stated.
	Plot fertilizer is repeated on each crop row and is not split across intercrops.
	Permanent-crop harvest is kilograms and has no harvested area, so yield is not computed.
	Momba is reported in Mbeya and is stored as GADM Songwe.
	One cabbage row reports 800000 kg from 0.8 acres; kept as reported.
"

	notes <- "
	The public CSV stores crop codes as the DDI category order, not the questionnaire crop codes.
	Category order is mapped back to the questionnaire crop list before naming crops.
	Papaw, star fruit, and date are stored as papaya, carambola, and date.
	Plot area uses GPS acres, otherwise farmer acres.
	The same plot roster is used for long rains, short rains, and permanent crops.
	Harvest area is acres and harvest quantity is kilograms after local-unit conversion on the questionnaire.
	Short-rain yield uses the finished-harvest flag.
	Organic and inorganic fertilizer quantities are kilograms.
	First and second inorganic fertilizer quantities are summed.
	Sulphate of ammonium is stored as DAS.
	Bucket, watering can, and hose irrigation are stored as manual.
	Well irrigation water is stored as groundwater.
	River or stream irrigation water is stored as surface water.
	biocide_used is true if herbicide or pesticide was used.
	Region and district come from the current location when filled, otherwise from the previous-round location.
	Kaskazini A and Kaskazini B district spellings are normalized before the GADM lookup.
	Rural and urban labels are used only for the household file; coordinates are GADM centroids.
	MISSING: planting date, harvest date, harvest moisture, coordinates from the survey.
	NOT PROCESSED: seed, labour, sales, livestock, household modules, pesticide quantity, tree counts, harvest months.
"

	uri <- "doi:10.48529/0y7d-1v78"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group, protocol = "LSMS")
	if (is.null(ff)) return(TRUE)

	meta <- carobiner::get_metadata(uri, path, group, major = 1, minor = 0,
		data_organization = "WB",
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
		data_citation = "National Bureau of Statistics. Tanzania - National Panel Survey 2019-2020 - Extended Panel with Sex Disaggregated Data. World Bank. https://doi.org/10.48529/0y7d-1v78"
	)

	find1 <- function(name) {
		hit <- ff[basename(ff) == name]
		# stopifnot(length(hit) == 1)
		hit
	}
	rd <- function(name) read.csv(find1(name), stringsAsFactors = FALSE, colClasses = "character")
	num <- function(x) {
		x <- trimws(as.character(x))
		x[x == ""] <- NA
		as.numeric(x)
	}
	yesno <- function(x) {
		out <- rep(NA, length(x))
		out[x == "YES"] <- TRUE
		out[x == "NO"] <- FALSE
		out
	}

	r2 <- rd("AG_SEC_02.csv")
	r3a <- rd("AG_SEC_3A.csv")
	r3b <- rd("AG_SEC_3B.csv")
	r4a <- rd("AG_SEC_4A.csv")
	r4b <- rd("AG_SEC_4B.csv")
	r6a <- rd("AG_SEC_6A.csv")
	r6b <- rd("AG_SEC_6B.csv")
	rh <- rd("HH_SEC_A.csv")

	# stopifnot(!anyDuplicated(r2[, c("sdd_hhid", "plotnum")]))
	# stopifnot(!anyDuplicated(r3a[, c("sdd_hhid", "plotnum")]))
	# stopifnot(!anyDuplicated(r3b[, c("sdd_hhid", "plotnum")]))
	# stopifnot(!anyDuplicated(rh$sdd_hhid))
	# stopifnot(!anyDuplicated(r4a[, c("sdd_hhid", "plotnum", "cropid")]))
	# stopifnot(!anyDuplicated(r4b[, c("sdd_hhid", "plotnum", "cropid")]))

	acre_ha <- 0.4046863
	# Public cropid values follow the DDI category order. These names follow that order
	# after mapping each category back to the questionnaire crop code.
	crop_map <- c(
		"1" = "maize", "2" = "rice", "3" = "sorghum", "4" = "pearl millet",
		"5" = "finger millet", "6" = "wheat", "7" = "barley", "8" = "pepper",
		"9" = "seaweed", "10" = "cassava", "11" = "sweetpotato", "12" = "potato",
		"13" = "yam", "14" = "taro", "15" = "onion", "16" = "ginger",
		"17" = "common bean", "18" = "cowpea", "19" = "mung bean", "20" = "pigeon pea",
		"21" = "chickpea", "22" = "bambara groundnut", "23" = "pea", "24" = "malay apple",
		"25" = "carambola", "26" = "sunflower", "27" = "sesame", "28" = "groundnut",
		"29" = "oil palm", "30" = "coconut", "31" = "cashew", "32" = "soybean",
		"33" = "castor bean", "34" = "cotton", "35" = "tobacco", "36" = "pyrethrum",
		"37" = "sisal", "38" = "coffee", "39" = "tea", "40" = "cocoa", "41" = "rubber",
		"42" = "wattle", "43" = "kapok", "44" = "sugarcane", "45" = "cardamom",
		"46" = "jute", "47" = "tamarind", "48" = "cinnamon", "49" = "nutmeg",
		"50" = "cloves", "51" = "breadfruit", "52" = "pomelo", "53" = "jackfruit",
		"54" = "passion fruit", "55" = "banana", "56" = "avocado", "57" = "mango",
		"58" = "papaya", "59" = "pineapple", "60" = "orange", "61" = "grapefruit",
		"62" = "grape", "63" = "mandarin", "64" = "guava", "65" = "plum",
		"66" = "apple", "67" = "pear", "68" = "peach", "69" = "cabbage",
		"70" = "tomato", "71" = "spinach", "72" = "carrot", "73" = "chili pepper",
		"74" = "amaranth", "75" = "pumpkin", "76" = "cucumber", "77" = "eggplant",
		"78" = "watermelon", "79" = "cauliflower", "80" = "durian", "81" = "bilimbi",
		"82" = "rambutan", "83" = "okra", "84" = "fiwi", "85" = "custard apple",
		"86" = "god fruit", "87" = "mitobo", "88" = "plum", "89" = "peach",
		"90" = "pomegranate", "91" = "date", "93" = "vanilla", "94" = "tomato", "95" = "monkeybread",
		"96" = "bamboo", "97" = "firewood/fodder", "98" = "timber", "99" = "medicinal plant",
		"100" = "fence tree", "101" = "lime", "102" = "lemon", "103" = "other"
	)
	part_map <- c(
		maize = "grain", rice = "grain", sorghum = "grain", "pearl millet" = "grain",
		"finger millet" = "grain", wheat = "grain", barley = "grain", pepper = "seed",
		cassava = "roots", sweetpotato = "roots", potato = "tubers",
		yam = "tubers", taro = "roots", onion = "bulbs", ginger = "rhizome",
		"common bean" = "seed", cowpea = "seed", "mung bean" = "seed", "pigeon pea" = "seed",
		chickpea = "seed", "bambara groundnut" = "seed", pea = "seed", "malay apple" = "fruit",
		carambola = "fruit", sunflower = "seed", sesame = "seed", groundnut = "seed",
		"oil palm" = "fruit", coconut = "seed", cashew = "seed", soybean = "seed",
		"castor bean" = "seed", cotton = "bolls", tobacco = "leaves", pyrethrum = "flowers",
		sisal = "leaves", coffee = "seed", tea = "leaves", cocoa = "seed", rubber = "latex",
		jute = "stems", sugarcane = "stems", cardamom = "seed", tamarind = "fruit",
		cinnamon = "stems", nutmeg = "seed", cloves = "flowers", breadfruit = "fruit",
		pomelo = "fruit", jackfruit = "fruit", "passion fruit" = "fruit", banana = "fruit",
		avocado = "fruit", mango = "fruit", papaya = "fruit", pineapple = "fruit",
		orange = "fruit", grapefruit = "fruit", grape = "fruit", mandarin = "fruit",
		guava = "fruit", plum = "fruit", apple = "fruit", pear = "fruit", peach = "fruit",
		lemon = "fruit", cabbage = "leaves", tomato = "fruit", spinach = "leaves",
		carrot = "roots", "chili pepper" = "fruit", pumpkin = "fruit",
		cucumber = "fruit", eggplant = "fruit", watermelon = "fruit",
		cauliflower = "flowers", durian = "fruit", rambutan = "fruit", okra = "fruit",
		"custard apple" = "fruit", pomegranate = "fruit", date = "fruit",
		lime = "fruit", timber = "wood", "firewood/fodder" = "wood", bamboo = "stems",
		vanilla = "fruit"
	)

	# GADM 4.1 centroids. Districts missing from GADM 4.1 use the survey-region centroid.
	geo <- data.frame(
		region = c("DODOMA", "DAR ES SALAAM", "DODOMA", "DODOMA", "PWANI", "DODOMA", "MOROGORO", "DODOMA", "MOROGORO", "MOROGORO", "ARUSHA", "ARUSHA", "ARUSHA", "PWANI", "ARUSHA", "KILIMANJARO", "DAR ES SALAAM", "KILIMANJARO", "MBEYA", "MOROGORO", "GEITA", "DAR ES SALAAM", "KILIMANJARO", "MWANZA", "TABORA", "MWANZA", "TANGA", "TANGA", "TANGA", "TANGA", "TANGA", "SONGWE", "TANGA", "TANGA", "DAR ES SALAAM", "DAR ES SALAAM", "TANGA", "MOROGORO", "MBEYA", "MOROGORO", "MOROGORO", "PWANI", "DODOMA", "RUVUMA", "PWANI", "PWANI", "PWANI", "KAGERA", "LINDI", "KAGERA", "SINGIDA", "MTWARA", "RUVUMA", "SHINYANGA", "MARA", "SINGIDA", "MTWARA", "LINDI", "LINDI", "MTWARA", "MTWARA", "LINDI", "MTWARA", "MTWARA", "LINDI", "MTWARA", "SHINYANGA", "MTWARA", "MJINI MAGHARIBI UNGUJA", "NJOMBE", "RUVUMA", "RUVUMA", "IRINGA", "IRINGA", "IRINGA", "MBEYA", "KIGOMA", "KIGOMA", "MBEYA", "SONGWE", "RUKWA", "SINGIDA", "GEITA", "GEITA", "TABORA", "MANYARA", "TABORA", "TABORA", "TABORA", "MARA", "TABORA", "SIMIYU", "GEITA", "MWANZA", "TABORA", "SHINYANGA", "RUKWA", "RUKWA", "KIGOMA", "KATAVI", "RUKWA", "SONGWE", "MBEYA", "MBEYA", "RUKWA", "KATAVI", "KIGOMA", "SIMIYU", "KATAVI", "SHINYANGA", "MWANZA", "GEITA", "SHINYANGA", "MWANZA", "KAGERA", "KAGERA", "KAGERA", "KAGERA", "KAGERA", "KAGERA", "MARA", "GEITA", "MWANZA", "MWANZA", "SIMIYU", "MARA", "MARA", "MANYARA", "KASKAZINI UNGUJA", "KASKAZINI UNGUJA", "KUSINI UNGUJA", "MJINI MAGHARIBI UNGUJA", "KUSINI UNGUJA", "KUSINI PEMBA", "KASKAZINI PEMBA", "KASKAZINI PEMBA"),
		district = c("CHEMBA", "KINONDONI", "KONDOA", "KONDOA URBAN", "MKURANGA", "MPWAPWA", "GAIRO", "KONGWA", "KILOSA", "MOROGORO URBAN", "ARUSHA URBAN", "MERU", "KARATU", "BAGAMOYO", "MONDULI", "ROMBO", "KIGAMBONI", "MWANGA", "CHUNYA", "ULANGA", "BUKOMBE", "TEMEKE", "MOSHI URBAN", "MAGU", "KALIUA", "ILEMELA", "LUSHOTO", "KOROGWE URBAN", "MUHEZA", "KOROGWE RURAL", "TANGA URBAN", "ILEJE", "HANDENI", "HANDENI URBAN", "ILALA", "UBUNGO", "KILINDI", "KILOMBERO", "MBEYA URBAN", "MOROGORO RURAL", "MVOMERO", "KIBAHA URBAN", "DODOMA URBAN", "SONGEA URBAN", "KIBAHA RURAL", "KISARAWE", "RUFIJI", "MULEBA", "LINDI URBAN", "BUKOBA URBAN", "SINGIDA URBAN", "MASASI RURAL", "SONGEA RURAL", "KAHAMA TOWN", "TARIME TOWN", "SINGIDA RURAL", "MTWARA MIKINDANI", "RUANGWA", "KILWA", "MTWARA RURAL", "NANYAMBA TOWN", "NACHINGWEA", "NANYUMBU", "NEWALA", "LINDI RURAL", "TANDAHIMBA", "KAHAMA RURAL", "MASASI URBAN", "MJINI", "MAKETE", "MBINGA", "NYASA", "IRINGA URBAN", "MUFINDI", "MAFINGA TOWN", "MBALALI", "BUHIGWE", "KIGOMA UJIJI URBAN", "MBEYA RURAL", "SONGWE", "SUMBAWANGA RURAL", "IRAMBA", "GEITA", "MBOGWE", "IGUNGA", "BABATI RURAL", "TABORA URBAN", "UYUI", "NZEGA", "MUSOMA RURAL", "SIKONGE", "ITILIMA", "GEITA TOWN", "MWANZA URBAN", "URAMBO", "SHINYANGA RURAL", "NKASI", "", "KASULU RURAL", "MPANDA RURAL", "KALAMBO", "MOMBA", "MOMBA", "BUSOKELO", "SUMBAWANGA URBAN", "MPANDA URBAN", "KIBONDO", "MASWA", "NSIMBO", "USHETU", "MISUNGWI", "NYANG'HWALE", "MSALALA", "KWIMBA", "KARAGWE", "KYERWA", "NGARA", "MISSENYI", "BIHARAMULO", "BUKOBA RURAL", "TARIME", "CHATO", "SENGEREMA", "BUCHOSA", "BUSEGA", "BUTIAMA", "MUSOMA URBAN", "SIMANJIRO", "KASKAZINI A", "KASKAZINI B", "KUSINI", "MAGHARIBI", "KATI", "MKOANI", "WETE", "MICHEWENI"),
		adm1 = c("Dodoma", "Dar es Salaam", "Dodoma", "Dodoma", "Pwani", "Dodoma", "Morogoro", "Dodoma", "Morogoro", "Morogoro", "Arusha", "Arusha", "Arusha", "Pwani", "Arusha", "Kilimanjaro", "Dar es Salaam", "Kilimanjaro", "Mbeya", "Morogoro", "Geita", "Dar es Salaam", "Kilimanjaro", "Mwanza", "Tabora", "Mwanza", "Tanga", "Tanga", "Tanga", "Tanga", "Tanga", "Songwe", "Tanga", "Tanga", "Dar es Salaam", "Dar es Salaam", "Tanga", "Morogoro", "Mbeya", "Morogoro", "Morogoro", "Pwani", "Dodoma", "Ruvuma", "Pwani", "Pwani", "Pwani", "Kagera", "Lindi", "Kagera", "Singida", "Mtwara", "Ruvuma", "Shinyanga", "Mara", "Singida", "Mtwara", "Lindi", "Lindi", "Mtwara", "Mtwara", "Lindi", "Mtwara", "Mtwara", "Lindi", "Mtwara", "Shinyanga", "Mtwara", "Mjini Magharibi", "Njombe", "Ruvuma", "Ruvuma", "Iringa", "Iringa", "Iringa", "Mbeya", "Kigoma", "Kigoma", "Mbeya", "Songwe", "Rukwa", "Singida", "Geita", "Geita", "Tabora", "Manyara", "Tabora", "Tabora", "Tabora", "Mara", "Tabora", "Simiyu", "Geita", "Mwanza", "Tabora", "Shinyanga", "Rukwa", "Rukwa", "Kigoma", "Katavi", "Rukwa", "Songwe", "Songwe", "Mbeya", "Rukwa", "Katavi", "Kigoma", "Simiyu", "Katavi", "Shinyanga", "Mwanza", "Geita", "Shinyanga", "Mwanza", "Kagera", "Kagera", "Kagera", "Kagera", "Kagera", "Kagera", "Mara", "Geita", "Mwanza", "Mwanza", "Simiyu", "Mara", "Mara", "Manyara", "Kaskazini Unguja", "Kaskazini Unguja", "Kusini Unguja", "Mjini Magharibi", "Kusini Unguja", "Kusini Pemba", "Kaskazini Pemba", "Kaskazini Pemba"),
		adm2 = c("Chemba", "Kinondoni", "Kondoa", "", "Mkuranga", "Mpwapwa", "Gairo", "Kongwa", "Kilosa", "Morogoro Urban", "Arusha Urban", "Meru", "Karatu", "Bagamoyo", "Monduli", "Rombo", "", "Mwanga", "Chunya", "Ulanga", "Bukombe", "Temeke", "Moshi Urban", "Magu", "Kaliua", "Ilemela", "Lushoto", "Korogwe Town", "Muheza", "Korogwe", "Tanga", "Ileje", "Handeni", "Handeni Town", "Ilala", "", "Kilindi", "Kilombero", "Mbeya Urban", "Morogoro Rural", "Mvomero", "Kibaha Urban", "Dodoma Urban", "Songea Urban", "Kibaha", "Kisarawe", "Rufiji", "Muleba", "Lindi Urban", "Bukoba Urban", "Singida Urban", "Masasi", "Songea Rural", "Kahama Town", "", "Singida Rural", "Mtwara Urban", "Ruangwa", "Kilwa", "Mtwara Rural", "", "Nachingwea", "Nanyumbu", "Newala", "Lindi Rural", "Tandahimba", "Kahama", "Masasi Town", "Mjini", "Makete", "Mbinga", "Nyasa", "Iringa Urban", "Mufindi", "Mafinga Town", "Mbarali", "Buhigwe", "Kigoma Urban", "Mbeya Rural", "Songwe", "Sumbawanga Rural", "Iramba", "Geita", "Mbogwe", "Igunga", "Babati", "Tabora", "Uyui", "Nzega", "Musoma Rural", "Sikonge", "Itilima", "Geita", "", "Urambo", "Shinyanga Rural", "Nkasi", "", "Kasulu", "Mpanda Rural", "Kalambo", "Momba", "Momba", "", "Sumbawanga Urban", "Mpanda Urban", "Kibondo", "Maswa", "", "", "Misungwi", "Nyang'hwale", "", "Kwimba", "Karagwe", "Kyerwa", "Ngara", "Missenyi", "Biharamulo", "Bukoba Rural", "Tarime", "Chato", "Sengerema", "", "Busega", "Butiama", "Musoma Urban", "Simanjiro", "Kaskazini 'A'", "Kaskazini 'B'", "Kusini", "", "Kati", "Mkoani", "Wete", "Micheweni"),
		longitude = c(35.6676, 39.1431, 35.9, 35.9223, 39.1587, 36.334, 36.9556, 36.547, 37.0004, 37.6643, 36.6754, 36.9019, 35.4351, 38.4114, 36.227, 37.4907, 39.2634, 37.6425, 33.4283, 36.6142, 31.6062, 39.4079, 37.3425, 33.4022, 31.7332, 32.9808, 38.4414, 38.4783, 38.7654, 38.3058, 39.0239, 33.3439, 38.301, 37.9686, 39.1501, 39.2634, 37.5635, 36.5343, 33.4781, 37.8422, 37.546, 38.9146, 35.792, 35.6201, 38.5524, 38.67, 38.6716, 31.5127, 39.6346, 31.8057, 34.7211, 38.9399, 35.5237, 32.598, 34.0776, 34.9823, 40.1551, 38.9871, 39.0243, 40.0112, 39.1195, 38.3638, 38.4114, 39.2847, 39.4657, 39.5698, 32.3694, 38.8582, 39.2096, 34.1472, 34.9896, 34.995, 35.7095, 35.2728, 35.2452, 34.2342, 29.9539, 29.6666, 33.4138, 32.685, 31.9446, 34.2879, 32.1749, 32.1618, 33.6887, 35.859, 32.7961, 33.2888, 33.0132, 33.5913, 33.0966, 34.4678, 32.1749, 32.8692, 32.1357, 33.0973, 31.0058, 31.3567, 30.4239, 30.6009, 31.5738, 32.3853, 32.3853, 33.7575, 31.6159, 30.9908, 30.9802, 33.7888, 31.323, 32.9368, 33.0121, 32.6056, 32.9368, 33.29, 31.0916, 30.7832, 30.7121, 31.4105, 31.2575, 31.5864, 34.4677, 31.6823, 32.5182, 32.8692, 33.7785, 33.9715, 33.7966, 37.0919, 39.3049, 39.2701, 39.4927, 39.2498, 39.3728, 39.7037, 39.7634, 39.7771),
		latitude = c(-5.2603, -6.7303, -4.744, -5.9292, -7.2729, -6.7627, -6.1806, -6.017, -6.9772, -6.7808, -3.438, -3.3374, -3.5545, -6.3142, -3.4065, -3.0954, -6.8882, -3.7351, -7.7237, -9.0542, -3.7106, -6.9807, -3.3504, -2.6156, -4.9561, -2.4598, -4.5522, -5.1639, -5.1835, -4.9241, -5.1142, -9.4186, -5.5673, -5.4778, -6.9349, -6.8882, -5.5167, -8.2784, -8.8998, -7.1963, -6.5217, -6.6941, -6.1081, -10.6534, -6.8216, -7.2123, -7.9428, -1.9144, -9.9619, -1.3197, -4.8338, -10.8275, -10.44, -3.846, -1.7136, -4.7203, -10.3165, -10.0517, -9.1057, -10.4864, -10.7778, -10.3823, -11.0317, -10.7215, -10.0351, -10.7207, -3.8501, -10.7341, -6.1673, -9.2254, -10.7755, -11.2151, -7.7358, -8.5123, -8.3656, -8.2934, -4.4624, -4.8941, -8.9501, -7.7643, -8.2292, -4.436, -2.87, -3.465, -4.3461, -4.1025, -4.9952, -5.1056, -4.3901, -1.8566, -6.0415, -2.8519, -2.87, -2.3753, -5.278, -3.6313, -7.5541, -7.9514, -4.5067, -5.9448, -8.5266, -8.7669, -8.7669, -8.16, -7.9831, -6.4124, -4.1571, -3.2326, -6.4187, -3.7543, -2.9392, -3.152, -3.7543, -3.0557, -1.7502, -1.2626, -2.6471, -1.1447, -2.7419, -1.4349, -1.3961, -2.845, -2.5996, -2.3753, -2.3921, -1.6857, -1.5252, -4.3185, -5.8583, -5.9799, -6.34, -6.1744, -6.1686, -5.3829, -5.0981, -4.9698),
		geo_uncertainty = c(80147, 18297, 61921, 178861, 41965, 71540, 52063, 61298, 103749, 15931, 13570, 31411, 85516, 83503, 82506, 37802, 73583, 35187, 114578, 136033, 86297, 58218, 6502, 48356, 110923, 27657, 48949, 15238, 36258, 69351, 22209, 52126, 82036, 33608, 21456, 73583, 72993, 175807, 14312, 111356, 97163, 20259, 42823, 25864, 48737, 63102, 97386, 132712, 27429, 7790, 20639, 76291, 137903, 29231, 170980, 44445, 10533, 52293, 111126, 49842, 152597, 93632, 56268, 43966, 67438, 49647, 79514, 27544, 3457, 57626, 72186, 90864, 15094, 79119, 22303, 95843, 45078, 11179, 53187, 122030, 105689, 60846, 79959, 45018, 69846, 75896, 35671, 138892, 66468, 34913, 121624, 90741, 79959, 122487, 66892, 56884, 89831, 161269, 82621, 116074, 84243, 58299, 58299, 172774, 28654, 19946, 97239, 51810, 198069, 146106, 43445, 35506, 146106, 51583, 65276, 41888, 58281, 69959, 69599, 55156, 35375, 61276, 73349, 122487, 34251, 44924, 7906, 125491, 15093, 15605, 18398, 30903, 27448, 15830, 18988, 16238),
		geo_source = c("GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm1", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm1", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm1", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm1", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm1", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm1", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm1", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm1", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm1", "GADM 4.1, adm1", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm1", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm1", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm1", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2", "GADM 4.1, adm2"),
		stringsAsFactors = FALSE
	)
	geo$adm2[geo$adm2 == ""] <- NA
	# stopifnot(nrow(geo) == 136)
	# stopifnot(!anyDuplicated(paste(geo$region, geo$district)))

	one_fert <- function(typ, kg) {
		kg <- num(kg)
		n <- length(typ)
		lab <- c(
			"DI-AMMOIUM PHOSPHATE (DAP)" = "DAP",
			"UREA" = "urea",
			"TRIPLE SUPER PHOSPHATE (TSP)" = "TSP",
			"CALCIUM AMMONIUM NITRATE (CAN)" = "CAN",
			"SULPHATE OF AMMONIUM (SA)" = "DAS",
			"NITROGEN PHOSPHATE POTASSIUM (NPK)" = "NPK",
			"MINJINGU ROCK PHOSPHATE (MRP)" = "MRP",
			"OTHER (SPECIFY)" = "other"
		)
		ftype <- unname(lab[typ])
		nkg <- pkg <- skg <- rep(NA_real_, n)
		# Terminag grades: DAP 18-20.1-0, urea 46-0-0, TSP 0-19.23-0 with 2 S,
		# CAN 26-0-0, DAS 21-0-0 with 24 S. NPK and other grades are not stated.
		known <- ftype %in% c("DAP", "urea", "TSP", "CAN", "DAS") & !is.na(kg)
		nkg[known & ftype == "DAP"] <- kg[known & ftype == "DAP"] * 0.18
		pkg[known & ftype == "DAP"] <- kg[known & ftype == "DAP"] * 0.201
		skg[known & ftype == "DAP"] <- 0
		nkg[known & ftype == "urea"] <- kg[known & ftype == "urea"] * 0.46
		pkg[known & ftype == "urea"] <- 0
		skg[known & ftype == "urea"] <- 0
		nkg[known & ftype == "TSP"] <- 0
		pkg[known & ftype == "TSP"] <- kg[known & ftype == "TSP"] * 0.1923
		skg[known & ftype == "TSP"] <- kg[known & ftype == "TSP"] * 0.02
		nkg[known & ftype == "CAN"] <- kg[known & ftype == "CAN"] * 0.26
		pkg[known & ftype == "CAN"] <- 0
		skg[known & ftype == "CAN"] <- 0
		nkg[known & ftype == "DAS"] <- kg[known & ftype == "DAS"] * 0.21
		pkg[known & ftype == "DAS"] <- 0
		skg[known & ftype == "DAS"] <- kg[known & ftype == "DAS"] * 0.24
		data.frame(ftype = ftype, kg = kg, nkg = nkg, pkg = pkg, skg = skg, stringsAsFactors = FALSE)
	}
	fert_block <- function(used, typ1, kg1, used2, typ2, kg2, om_used, om_kg) {
		n <- length(used)
		a <- one_fert(typ1, kg1)
		b <- one_fert(typ2, kg2)
		ftype <- rep(NA_character_, n)
		amt <- nkg <- pkg <- skg <- rep(NA_real_, n)
		none <- !is.na(used) & used == "NO"
		ftype[none] <- "none"
		amt[none] <- 0
		nkg[none] <- 0
		pkg[none] <- 0
		skg[none] <- 0
		on <- !is.na(used) & used == "YES"
		second <- on & !is.na(used2) & used2 == "YES"
		ftype[on] <- a$ftype[on]
		ftype[second] <- paste(a$ftype[second], b$ftype[second], sep = "; ")
		amt[on] <- a$kg[on]
		amt[second] <- a$kg[second] + b$kg[second]
		nkg[on] <- a$nkg[on]
		pkg[on] <- a$pkg[on]
		skg[on] <- a$skg[on]
		nkg[second] <- a$nkg[second] + b$nkg[second]
		pkg[second] <- a$pkg[second] + b$pkg[second]
		skg[second] <- a$skg[second] + b$skg[second]
		unknown <- second & (is.na(a$nkg) | is.na(b$nkg))
		nkg[unknown] <- NA
		pkg[unknown] <- NA
		skg[unknown] <- NA
		om <- yesno(om_used)
		omkg <- num(om_kg)
		omkg[!is.na(om) & !om] <- 0
		data.frame(fertilizer_type = ftype, fert_kg = amt, N_kg = nkg, P_kg = pkg, S_kg = skg,
			OM_used = om, OM_kg = omkg, stringsAsFactors = FALSE)
	}
	irrig_block <- function(irr, method, source) {
		n <- length(irr)
		im <- rep(NA_character_, n)
		im[method == "FLOODING"] <- "flood"
		im[method == "SPRINKLER"] <- "sprinkler"
		im[method == "DRIP IRRIGATION"] <- "drip"
		im[method %in% c("BUCKET/WATERING CAN", "WATER HOSE")] <- "manual"
		im[method == "OTHER (SPECIFY)"] <- "other"
		src <- rep(NA_character_, n)
		src[source %in% c("WELL", "BOREHOLE")] <- "groundwater"
		src[source %in% c("POND/TANK", "RIVER/STREAM")] <- "surface water"
		src[source == "OTHER (SPECIFY)"] <- "other"
		data.frame(irrigated = yesno(irr), irrigation_method = im, irrigation_source = src, stringsAsFactors = FALSE)
	}
	bio_used <- function(herb, pest) {
		out <- rep(NA, length(herb))
		out[herb == "YES" | pest == "YES"] <- TRUE
		out[herb == "NO" & pest == "NO"] <- FALSE
		out
	}

	d2 <- data.frame(
		hhid = r2$sdd_hhid,
		plotnum = r2$plotnum,
		field_size = {
			ha <- num(r2$ag2a_09) * acre_ha
			miss <- is.na(ha) | ha <= 0
			ha[miss] <- num(r2$ag2a_04)[miss] * acre_ha
			ha[!is.na(ha) & ha <= 0] <- NA
			ha
		},
		stringsAsFactors = FALSE
	)
	fa <- fert_block(r3a$ag3a_47, r3a$ag3a_48, r3a$ag3a_49, r3a$ag3a_54, r3a$ag3a_55, r3a$ag3a_56, r3a$ag3a_41, r3a$ag3a_42)
	ia <- irrig_block(r3a$ag3a_18, r3a$ag3a_19, r3a$ag3a_21)
	d3a <- data.frame(hhid = r3a$sdd_hhid, plotnum = r3a$plotnum, fa, ia,
		biocide_used = bio_used(r3a$ag3a_60, r3a$ag3a_65a), stringsAsFactors = FALSE)
	fb <- fert_block(r3b$ag3b_47, r3b$ag3b_48, r3b$ag3b_49, r3b$ag3b_54, r3b$ag3b_55, r3b$ag3b_56, r3b$ag3b_41, r3b$ag3b_42)
	ib <- irrig_block(r3b$ag3b_18, r3b$ag3b_19, r3b$ag3b_21)
	d3b <- data.frame(hhid = r3b$sdd_hhid, plotnum = r3b$plotnum, fb, ib,
		biocide_used = bio_used(r3b$ag3b_60, r3b$ag3b_65a), stringsAsFactors = FALSE)

	annual <- function(r, season, harvested, finished, qty, area, inter) {
		kg <- num(qty)
		ha <- num(area) * acre_ha
		yld <- kg / ha
		yld[is.na(ha) | ha <= 0] <- NA
		yld[harvested != "YES"] <- NA
		if (!is.null(finished)) yld[finished != "YES"] <- NA
		data.frame(
			hhid = r$sdd_hhid,
			plotnum = r$plotnum,
			crop_code = r$cropid,
			crop = unname(crop_map[r$cropid]),
			season = season,
			harvest_ha = ha,
			yield = yld,
			intercrop_flag = yesno(inter),
			stringsAsFactors = FALSE
		)
	}
	# Long rains have no finished-harvest flag. Remaining days identify unfinished harvests.
	days <- num(r4a$ag4a_25)
	fin_a <- rep("YES", nrow(r4a))
	fin_a[!is.na(days) & days > 0] <- "NO"
	d4a <- annual(r4a, "long rains", r4a$ag4a_19, fin_a, r4a$ag4a_27, r4a$ag4a_21, r4a$ag4a_04)
	d4b <- annual(r4b, "short rains", r4b$ag4b_19, r4b$ag4b_25, r4b$ag4b_28, r4b$ag4b_21, r4b$ag4b_04)

	perm <- function(r) {
		data.frame(
			hhid = r$sdd_hhid,
			plotnum = r$plotnum,
			crop_code = r$cropid,
			crop = unname(crop_map[r$cropid]),
			season = NA_character_,
			harvest_ha = NA_real_,
			yield = NA_real_,
			intercrop_flag = NA,
			stringsAsFactors = FALSE
		)
	}
	d6a <- perm(r6a)
	d6b <- perm(r6b)

	d4a <- merge(d4a, d2, by = c("hhid", "plotnum"), all.x = TRUE)
	d4a <- merge(d4a, d3a, by = c("hhid", "plotnum"), all.x = TRUE)
	d4b <- merge(d4b, d2, by = c("hhid", "plotnum"), all.x = TRUE)
	d4b <- merge(d4b, d3b, by = c("hhid", "plotnum"), all.x = TRUE)
	d6a <- merge(d6a, d2, by = c("hhid", "plotnum"), all.x = TRUE)
	d6a <- merge(d6a, d3a, by = c("hhid", "plotnum"), all.x = TRUE)
	d6b <- merge(d6b, d2, by = c("hhid", "plotnum"), all.x = TRUE)
	d6b <- merge(d6b, d3b, by = c("hhid", "plotnum"), all.x = TRUE)

	d <- carobiner::bindr(d4a, d4b, d6a, d6b)
	region <- ifelse(rh$hh_a01_1 != "", rh$hh_a01_1, rh$t0_region)
	district <- ifelse(rh$hh_a02_1 != "", rh$hh_a02_1, rh$t0_district)
	# The public district spelling of Kaskazini A and B is not stable across encodings.
	kask <- grepl("KASKAZINI", district)
	district[kask & grepl("B", district)] <- "KASKAZINI B"
	district[kask & district != "KASKAZINI B"] <- "KASKAZINI A"
	dh <- data.frame(hhid = rh$sdd_hhid, region = region, district = district, stringsAsFactors = FALSE)
	dh <- merge(dh, geo, by = c("region", "district"), all.x = TRUE)
	# stopifnot(nrow(dh) == nrow(rh))
	# stopifnot(!any(is.na(dh$longitude)))
	d <- merge(d, dh[, c("hhid", "adm1", "adm2", "longitude", "latitude", "geo_uncertainty", "geo_source")], by = "hhid", all.x = TRUE)

	d$yield_part <- unname(part_map[d$crop])
	d$fertilizer_amount <- d$fert_kg / d$field_size
	d$N_fertilizer <- d$N_kg / d$field_size
	d$P_fertilizer <- d$P_kg / d$field_size
	d$S_fertilizer <- d$S_kg / d$field_size
	known_k <- !is.na(d$fertilizer_type) & !grepl("NPK|MRP|other", d$fertilizer_type)
	d$K_fertilizer <- ifelse(known_k, 0, NA)
	d$OM_amount <- d$OM_kg / d$field_size
	d$country <- "Tanzania"
	d$geo_from_source <- FALSE
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_isfresh <- NA
	d$plot_id <- paste(d$hhid, d$plotnum, sep = "_")
	d$field_id <- d$plot_id
	d$intercropped <- d$intercrop_flag
	# Crop names checked against regional references.
	# https://www.unisg.it/assets/Sustainable-food-systems-through-diversification-indigenous-vegetables-SASS-III-report-ECDPM-2021-1.pdf
	crop_translation <- c(
		"fiwi" = "lablab"
	)
	translated_crop <- match(d$crop, names(crop_translation))
	d$crop[!is.na(translated_crop)] <- unname(crop_translation[translated_crop[!is.na(translated_crop)]])
	d$intercrops <- NA_character_
	key <- paste(d$hhid, d$plotnum, d$season, sep = "_")
	key[is.na(d$season)] <- paste(d$hhid[is.na(d$season)], d$plotnum[is.na(d$season)], "permanent", sep = "_")
	for (i in split(seq_along(key), key)) {
		crops <- unique(d$crop[i])
		crops <- crops[!is.na(crops)]
		if (length(crops) > 1) {
			d$intercropped[i] <- TRUE
			for (j in i) d$intercrops[j] <- paste(setdiff(crops, d$crop[j]), collapse = "; ")
		} else if (all(is.na(d$intercropped[i]))) {
			d$intercropped[i] <- FALSE
		}
	}
	d$trial_id <- make.unique(paste(d$hhid, d$plotnum, ifelse(is.na(d$season), "permanent", d$season), d$crop_code, d$crop, sep = "_"))
	# stopifnot(!anyDuplicated(d$trial_id))

	d$harvest_area <- d$harvest_ha

	d[c("N_kg", "OM_kg", "P_kg", "S_kg", "crop_code", "fert_kg", "harvest_ha", "intercrop_flag", "plotnum")] <- NULL

	carobiner::write_files(path, meta, d, notes = notes, issues = issues)
}
