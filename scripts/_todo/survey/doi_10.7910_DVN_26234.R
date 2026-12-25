# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# farm_size_class: size class that was used to sample the households (marginal, small, large)
# seeding_method: "dry" or "wet" direct seeding
# planting_week, harvest_week: week of the month (1 to 4) of planting (or transplanting) and harvest
# residue_price: price of straw and other crop residues (currency/kg)

## NEW VALUES
# insecticide_product: phosphamidon, phenyl, kerosene

carob_script <- function(path) {

"
Risk management in rice production in inland areas of Orissa

The purpose of the project is to analyze the nature of risk in rice production in Orissa and draw out implications for technology design and policy improvement to help farmers better manage the climatic risk in rice production. Although the risk associated with uncertainty in prices may also be important to some farmers, the focus of the paper is on climatic risk and how farmers have adapted to such risk.
"

issues <- "
	Grommer is 10-26-26 and Shymala 28-28-0 in the code description, but Grommer is 28-28-0 in that of doi:10.7910/DVN/26233.
	Furadox (insecticide), Raja Ammonia (fertilizer, 20% N) and variety code 105 were not identified.
	There are 24 input records for crops that are not in the land use table. These were not used.
"

notes <- "
	IRRI and OUAT panel survey of climatic risk in rice production, 1996 to 2001, in the villages Taraboi and Thailo.
	The same households, stratified by farm size, were followed. Farm size class and farmer number identify a household (hhid).
	One record for each year, season, plot and crop (Land profile.xlsx). Fallow plots (262) were removed.
	Seven records of chilli and vegetables that continued from an earlier season were removed; they have no harvest.
	yield = production / area, as reported by the farmers. Production was in quintals of 100 kg.
	Crops that were lost have a yield of 0. Thailo was flooded in 1997, 1999 (also a cyclone) and 2001.
	For 471 plots in 2001 the harvest is blank with the remark 'Rice was damaged by flood'; yield is 0.
	A lentil yield of 4167 kg/ha and rice yields below 100 kg/ha (but not 0) were set to NA. The yield of cabbage grown with cauliflower is NA.
	Inputs and labour are available for selected plots with kharif rice, and for some parcels with other crops.
	Inputs of the other crops are for all plots with that crop in a parcel; the rate per ha was used for each plot.
	Dates are weeks (four in a month). planting_date is the year (or season) if there are no input data.
	For transplanted rice, planting_date is the transplanting date.
	N, P and K are computed from the products and the grades in the code description.
	One fertilizer record (1999, 2-1-16, parcel 1, plot 3) had shifted columns: it was read as 0.5 kg urea.
	Labour was in hours, and was divided by 6 (Taraboi) or 8 (Thailo) hours, the working days in the data.
	labour_cost is for hired labour, without the value of food. labour includes hired, family and exchange labour.
	land_prep_cost and equipment_cost only include hired animals or machines and fuel, not the farmer's own.
	Animals and tractors for manure transport and beushening are not included in land_prep_cost.
	irrigated is only known for the plots with input data. Household data are for the head, in the same year.
	Coordinates are centroids of village polygons.
	NOT PROCESSED: other household members, income, assets, reasons for choices, and the risk modules (Risk.xlsx).
"

	uri <- "doi:10.7910/DVN/26234"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "IRRI",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6; Claude Opus 5.6",
		carob_completion = 80
	)

	f1 <- ff[basename(ff) == "Land profile.xlsx"]
	f2 <- ff[basename(ff) == "Rice-Inputs and Labor.xlsx"]
	f3 <- ff[basename(ff) == "Nonrice-Inputs and Labor.xls"]
	f4 <- ff[basename(ff) == "Hhinfo-Income-Asset.xlsx"]

	r1 <- carobiner::read.excel(f1, sheet="Landuse", skip=6, col_types="text")
	r2 <- carobiner::read.excel(f1, sheet="Landtype", skip=6, col_types="text")
	# inputs and labour for kharif rice, one sheet for each operation
	sheets <- c("Seedbed", "Plow", "Puddling", "OtherLP", "Cropest", "Fert", "Herb", "Insect", "Irrig", "Harvest")
	r3 <- lapply(sheets, \(s) as.data.frame(carobiner::read.excel(f2, sheet=s, skip=ifelse(s == "Seedbed", 10, 8), guess_max=10000)))
	names(r3) <- sheets
	# material inputs and labour for the other crops
	r4 <- as.data.frame(carobiner::read.excel(f3, sheet="MatInp", skip=9, guess_max=10000))
	r5 <- as.data.frame(carobiner::read.excel(f3, sheet="Labor", skip=9, guess_max=10000))
	r6 <- carobiner::read.excel(f4, sheet="HHInfo", skip=6, col_types="text")

	## codes
	variety_names <- c("Lalat", "Mashuri", "Mayurkantha", "T-141", "Telisakar", "Swarna Mahsuri", "Ratna Chudi", "Gopalbhoga", "CR 1009", "Azana", "Bauluchi", "Khandagiri", "CR 1014", "Kalama", "Khandasagar", "Hybrid", "Puagi", "Machhua bankei", "Sukasari", "Tulasi", "Godikhajara", "Rusikulya", "Golabhundhi", "Hatipanjara", "Kakhara", "Saruosha", "Padmakeshari", "Rangiarai", "CR 1030", "Motora", "Jaganathkantia", "Laghu Bankai", "Laghu Saunlimadhei", "Kanak Champa", "Kalafarm", "Sana Gopalbhog", "Jimania", "Chandrakanti", "Suakantha", "Nadiafula", "Leondi Champa", "Mahipal", "Kataki Champa", "Baijhali", "CR 1009 (white stem)", "Laghu Ratanchudi", "Daunagoba", "Chota Champa", "Bada Saunlimadhei", "Matia", "OR-1590", "Machakanta", "Oriyan", "Khajura", "Parijat", "CR-1015", "CR-1018", "Baunsagaja", "Budhamanda", "T-1242", "B-9", "CR-1018", "Nadia Rangi", "Muthaguli", "Basana Bangi", "Kakudia", "Hirakani", "Harishankar", "Balabhadra Pakshia", "Moti", "Panisandha", "Chandrakanta", "Cuttack-B", "Bangi", "Basumati", "CR-1017", "Kakudimanji", "Pathuria", "Panianla", "Cuttack Chandi", "NaliMakara", "Pakhira", "Danda Balunga", "CR-1004", "Kaniya", "Kalamula", "Lunishree", "Gajaramala", "Chanduri", "Gudumatia", "OR-2036", "Luhathenga", "Mahalakshmi", "Kala Pakshia", "Patali", "Khajuri champa", "Ballava champa", "Baikani", "Bada gopalbhog", "CR 90", "Lunipatali", "CR-77", "Saruchuna", "CR-36", "Betanasia", "Sunder Madhei", "OR-371", "Khapuri sundari", "Saunti", "Nalikhuda", "Kalamahipal", "Nidhia", "Bhutia", "Magurmechi", "Rangapakhia", "Manika", "Behampani - 9", "Chinikamini", "Farm Bhudamanda", "Kanchan", "Jagabalia", "OR-2061", "Champa", "Mani", "Kedargouri", "Ratna", "Srilakhsmi", "Anada", "Gaurishanka", "OR-2071", "Barun", "Agni Kumari", "Athagadia rangi", "Puruhapata", "CR-1004", "Nariamagur", "OR-1212", "Pankaj", "Kamini", "5656", "Srilakshmi", "OR-1036", "Sunderpatua", "T-141", "Basanti", "2056 (Rajahindustani)", "Ramchandi", "BTP", "Panidhan", "DPD", "Jatakamal", "2086", "Daya")
	names(variety_names) <- c(1:49, 51:104, 106:155)
	improved <- c(1, 2, 4, 6, 9, 12, 13, 16, 20, 29, 45, 52, 56, 57, 58, 61, 63, 71, 77, 85, 88, 92, 94, 101, 103, 106, 109, 118, 122, 124, 128, 130, 132, 137, 139, 140, 142, 144, 146, 148, 150, 151, 154, 155)
	products <- data.frame(
		code = 1:8,
		type = c("urea", "SSP", "DAP", "KCl", "NPK", "NP", "CAN", "unknown"),
		N = c(46, 0, 18, 0, 10, 28, 26, 20),
		P2O5 = c(0, 16, 46, 0, 26, 28, 0, 0),
		K2O = c(0, 0, 0, 58, 26, 0, 0, 0)
	)
	insecticides <- c("unknown", "phosphamidon", "lindane", "phorate", "phorate", "carbendazim", "monocrotophos", "quinalphos", "aldrin", "carbaryl", "monocrotophos", "endosulfan", "phenyl", "kerosene")
	crops <- data.frame(
		CROP = c("Rice", "Mung", "Horsegram", "Vegetable", "Colocasia", "Sugarcane", "Blackgram", "Chilli", "Potato", "Lentil", "Watermelon", "Pumpkin", "Jute", "Tomato",
			"Cabbage", "Cauliflower", "Cucumber", "Mung + Lentil", "Ragi", "Bitter gourd", "Greens", "Groundnut", "Cabbage + Cauliflower"),
		cropcode = c("1", "2", "3", "4", "6", "7", "8", "9", "10", "11", "12", "13", "14", "15", "16", "17", "18", "20", "21", "22", "23", "24", "16&17"),
		crop = c("rice", "mung bean", "horse gram", "vegetable", "taro", "sugarcane", "black gram", "chili pepper", "potato", "lentil", "watermelon", "pumpkin", "jute", "tomato",
			"cabbage", "cauliflower", "cucumber", "mung bean", "finger millet", "bitter gourd", "vegetable", "groundnut", "cabbage"),
		intercrops = c(rep(NA, 17), "lentil", NA, NA, NA, NA, "cauliflower"),
		yield_part = c("grain", "seed", "seed", NA, "tubers", "stems", "seed", "fruit", "tubers", "seed", "fruit", "fruit", "stems", "fruit",
			"leaves", "flowers", "fruit", "seed", "grain", "fruit", "leaves", "pod", "leaves")
	)
	key <- c("year", "village", "type", "farmer", "parcel")

	## land use
	d1 <- data.frame(
		year = as.integer(r1$YEAR),
		village = c(Taraboi=1L, Thailo=2L)[r1$VILLAGE],
		type = as.integer(substr(r1$TYPE, 1, 1)),
		farmer = as.integer(r1$FARMER),
		parcel = as.integer(r1$PARCEL),
		plot = as.integer(r1$PLOT),
		subplot = as.integer(r1$SUBPLOT),
		season = tolower(r1$SEASON),
		CROP = r1$CROP,
		vcode = gsub(" ", "", r1$VARIETY),
		land_type = c("upland", "medium", "lowland")[as.integer(substr(r1$LAND, 1, 1))],
		soil_texture = c("clay", "clay loam", "sandy clay loam", "sandy loam", "loamy sand", "loam", "sand", "sand")[as.integer(r1$SOIL)],
		soil_type = ifelse(r1$SOIL == "8", "sandy with gravel", NA),
		planting_method = c(DSR="direct seeding", WSR="direct seeding", TPR="transplanting", Broadcast="broadcasting")[r1$CEMETHOD],
		seeding_method = c(DSR="dry", WSR="wet")[r1$CEMETHOD],
		field_size = as.numeric(r1$AREA),
		yield = 100 * as.numeric(r1$PROD) / as.numeric(r1$AREA),
		fwy_residue = 100 * as.numeric(r1$BYPROD) / as.numeric(r1$AREA),
		crop_price = as.numeric(r1$PRICE) / 100,
		residue_price = as.numeric(r1$BYPRICE) / 100,
		remarks = tolower(r1$Remarks)
	)
	d1 <- merge(d1, crops, by="CROP")
	d1$intercropped <- !is.na(d1$intercrops)
	d1$yield[d1$remarks %in% "rice was damaged by flood"] <- 0
	d1$yield[d1$intercropped & d1$yield > 0] <- NA
	d1$yield[d1$crop == "lentil" & d1$yield > 4000] <- NA
	# far too low for rice
	d1$yield[which(d1$crop == "rice" & d1$yield > 0 & d1$yield < 100)] <- NA

	stress <- cbind(
		ifelse(grepl("flood|submergence", d1$remarks), "flood", NA),
		ifelse(grepl("drought|water stress", d1$remarks), "drought", NA),
		ifelse(grepl("rain damage|due to rain|late rain|weed & rain", d1$remarks), "excess water", NA),
		ifelse(grepl("wind|cyclone", d1$remarks), "wind", NA),
		ifelse(grepl("insect|gundhi bug", d1$remarks), "pests", NA),
		ifelse(grepl("disease inf", d1$remarks), "disease", NA),
		ifelse(grepl("weed problem|severe weed|weed infest|weed & |due to weed|weed grasses", d1$remarks), "weeds", NA)
	)
	d1$stress <- apply(stress, 1, \(x) paste(x[!is.na(x)], collapse=";"))
	d1$stress[d1$stress == ""] <- NA

	# some plots have several rice varieties. For the other crops only the type of variety is known (1 modern, 2 local)
	rice <- d1$crop == "rice"
	codes <- strsplit(d1$vcode, "[,&]")
	d1$variety <- sapply(codes, \(i) paste(variety_names[i[i %in% names(variety_names)]], collapse=";"))
	d1$variety[!rice | d1$variety == ""] <- NA
	d1$variety_type <- sapply(codes, \(i) paste(sort(unique(ifelse(i[i %in% names(variety_names)] %in% improved, "improved", "traditional"))), collapse=";"))
	d1$variety_type[!rice] <- c("1"="improved", "2"="traditional")[d1$vcode[!rice]]
	d1$variety_type[rice & is.na(d1$variety)] <- NA

	## parcels, by year. Some are there twice
	d2 <- unique(data.frame(
		year = as.integer(r2$YEAR),
		village = c(Taraboi=1L, Thailo=2L)[r2$VILLAGE],
		type = as.integer(substr(r2$TYPE, 1, 1)),
		farmer = as.integer(r2$FARMER),
		parcel = as.integer(r2$PARCEL),
		area = as.numeric(r2$PARAREA),
		land_tenure = c("Owned"="owned", "Leased-in"="rented-in", "Leased-out"="rented-out", "Mortgaged"="mortgaged", "Gov't land"="government land")[r2$TENURE],
		parcel_source = as.integer(r2$IRSRCE)
	))
	farm <- data.frame(d2[key[1:4]],
		farmland_owned = ifelse(d2$land_tenure %in% c("owned", "rented-out"), d2$area, 0),
		farmland_rentedin = ifelse(d2$land_tenure %in% "rented-in", d2$area, 0),
		farmland_rentedout = ifelse(d2$land_tenure %in% "rented-out", d2$area, 0)
	)
	farm <- aggregate(. ~ year + village + type + farmer, farm, sum)
	# tenure or water source is not known if there are two
	d2 <- aggregate(d2[c("land_tenure", "parcel_source")], d2[key], \(v) if (length(unique(v)) == 1) v[1] else NA)

	## inputs for kharif rice, one row for each plot
	x <- NULL
	for (s in sheets) {
		z <- r3[[s]]
		names(z)[names(z) == "SubPlot"] <- "Subplot"
		z <- z[!is.na(z$Year), ]
		k <- z[c("Year", "Village", "Type", "Farmer", "Parcel", "Plot", "Subplot")]
		v <- z[, sapply(z, is.numeric) & !(names(z) %in% c(names(k), "Land", "Area", "CEmethod"))]
		# empty cells are for inputs that were not used
		v[is.na(v)] <- 0
		names(v) <- paste(s, names(v), sep=".")
		if (s == "Seedbed") v$area <- z$Area
		x <- if (is.null(x)) cbind(k, v) else merge(x, cbind(k, v), by=names(k), all=TRUE)
	}
	names(x)[1:7] <- c(key, "plot", "subplot")
	x$season <- "kharif"
	names(x) <- gsub("...", "", names(x), fixed=TRUE)

	## inputs for the other crops, one row for each parcel and crop
	names(r4)[-(1:10)] <- paste0("mat.", gsub("...", "", names(r4)[-(1:10)], fixed=TRUE))
	names(r5)[-(1:10)] <- paste0("lab.", gsub("...", "", names(r5)[-(1:10)], fixed=TRUE))
	key4 <- c("Year", "Village", "Type", "Season", "Farmer", "Parcel", "Crop")
	r4 <- r4[!is.na(r4$Crop), names(r4) != "mat.71"]
	r5 <- r5[!is.na(r5$Crop), names(r5) != "lab.70"]
	y <- merge(r4[c(key4, "Area", grep("^mat", names(r4), value=TRUE))], r5[c(key4, grep("^lab", names(r5), value=TRUE))], by=key4)
	v <- names(y)[sapply(y, is.numeric) & !(names(y) %in% key4)]
	y[v][is.na(y[v])] <- 0
	names(y)[match(c("Year", "Village", "Type", "Farmer", "Parcel", "Crop", "Area"), names(y))] <- c(key, "cropcode", "area")
	y$season <- c(NA, "rabi", "summer", "kharif")[y$Season]
	y$crop <- crops$crop[match(y$cropcode, crops$cropcode)]

	x$id <- paste0("x", 1:nrow(x))
	y$id <- paste0("y", 1:nrow(y))

	## fertilizer
	i <- x$Fert.FTypeT21 == 0.5
	x$Fert.FCostT21[i] <- x$Fert.FQtyT21[i]
	x$Fert.FQtyT21[i] <- 0.5
	x$Fert.FTypeT21[i] <- 1
	names(x) <- gsub("FQty4", "FQtyT4", names(x))
	slot <- gsub("Fert.FType", "", grep("^Fert.FType", names(x), value=TRUE))
	fert <- lapply(slot, \(s) data.frame(id=x$id, area=x$area, code=x[[paste0("Fert.FType", s)]], amount=x[[paste0("Fert.FQty", s)]], cost=x[[paste0("Fert.FCost", s)]]))
	fert <- c(fert, lapply(1:6, \(s) data.frame(id=y$id, area=y$area, code=y[[paste0("mat.FKIND", s)]], amount=y[[paste0("mat.FQTY", s)]], cost=y[[paste0("mat.FCOST", s)]])))
	fert <- merge(do.call(rbind, fert), products, by="code")
	fert <- fert[fert$amount > 0, ]
	d3 <- data.frame(
		id = fert$id,
		fertilizer_amount = fert$amount / fert$area,
		fertilizer_cost = fert$cost / fert$area,
		N_fertilizer = fert$amount * fert$N / 100 / fert$area,
		P_fertilizer = fert$amount * fert$P2O5 / 100 / 2.29 / fert$area,
		K_fertilizer = fert$amount * fert$K2O / 100 / 1.2051 / fert$area
	)
	d3 <- aggregate(. ~ id, d3, sum)
	d3 <- merge(d3, aggregate(cbind(fertilizer_type=type) ~ id, fert, \(x) paste(sort(unique(x)), collapse=";")), by="id")

	## insecticides. Bavistin (carbendazim) is a fungicide, but it was listed as an insecticide
	pest <- lapply(1:2, \(s) data.frame(id=x$id, area=x$area, code=x[[paste0("Insect.Instype", s)]], cost=x[[paste0("Insect.Inscost", s)]]))
	pest <- c(pest, lapply(1:5, \(s) data.frame(id=y$id, area=y$area, code=y[[paste0("mat.INSTYPE", s)]], cost=y[[paste0("mat.INSCOST", s)]])))
	pest <- do.call(rbind, pest)
	pest <- pest[pest$code > 0, ]
	pest$product <- insecticides[pest$code]
	pest$cost <- pest$cost / pest$area
	i <- pest$code == 6
	fungicide <- data.frame(id=pest$id[i], fungicide_product=pest$product[i], fungicide_cost=pest$cost[i])
	pest <- pest[!i, ]
	pest <- merge(aggregate(cbind(insecticide_cost=cost) ~ id, pest, sum), aggregate(cbind(insecticide_product=product) ~ id, pest, \(x) paste(sort(unique(x)), collapse=";")), by="id")

	## other inputs and labour. The names of the labour variables end with Fhrs (family), Ehrs (exchange) and Hhrs (hired)
	hhlabour <- c(grep("(Fhrs|Ehrs)[1-3]?$|InsLaF$", names(x), value=TRUE), "Cropest.85")
	hired <- grep("Hhrs[1-3]?$|InsLaH$", names(x), value=TRUE)
	wages <- grep("Hcost?[1-3]?$|InsLaCos$", names(x), value=TRUE)
	day <- c(6, 8)[x$village]
	d4 <- data.frame(x[c(key, "plot", "subplot", "season", "id")],
		cropped = x$Cropest.CEdate,
		harvested = x$Harvest.Hardate,
		transplanting_days = x$Cropest.Seedlage,
		seed_rate = x$Seedbed.Seed / x$area,
		seed_cost = x$Seedbed.Sprice / x$area,
		OM_amount = x$Fert.Manure / x$area,
		OM_cost = x$Fert.Mancost / x$area,
		land_prep_times = as.integer(x$Plow.Plowno + x$Puddling.Pudno),
		tractor = x$Plow.PTract > 0,
		animal = x$Plow.PBull > 0 | x$Puddling.PudBull > 0,
		land_prep_cost = rowSums(x[c("Seedbed.SbBcost", "Seedbed.SbTcost", "Plow.PBcost", "Plow.PTcost", "Plow.PTfuel", "Puddling.PudBcost")]) / x$area,
		equipment_cost = rowSums(x[c("Seedbed.SbTcost", "Plow.PTcost", "Plow.PTfuel", "Cropest.PTcost", "Cropest.PTfuel", "Harvest.PTcost", "Harvest.PTfuel", "Harvest.36")]) / x$area,
		irrigation_number = as.integer(x$Irrig.Irrino),
		source = x$Irrig.Irrisrce,
		irrigation_cost = (x$Irrig.Irricost + x$Irrig.Irrifuel) / x$area,
		weeding_times = as.integer(x$Herb.Handweed),
		herbicide_used = FALSE,
		labour_hh = rowSums(x[hhlabour]) / day / x$area,
		labour_hired = rowSums(x[hired]) / day / x$area,
		labour_cost = rowSums(x[wages]) / x$area,
		weeding_labour = rowSums(x[c("Herb.HwHhrs", "Herb.HwFhrs", "Herb.HwEhrs")]) / day / x$area,
		weeding_labour_cost = x$Herb.HwHcost / x$area,
		fertilizer_labour = rowSums(x[c("Fert.FHhrs", "Fert.FFhrs")]) / day / x$area
	)

	hhlabour <- paste0("lab.", c(17, 26, 29, 32, 35, 38, 41, 44, 47, 50, 53, 57))
	hired <- paste0("lab.", c(18, 27, 30, 33, 36, 39, 42, 45, 48, 51, 54, 58))
	wages <- paste0("lab.", c("SHLCOST", "HLCOST", "SLCOST", "FERTCOST", "ManCOST", "PROCOST", "43", "WeedCOST", "IRHRCOST", "HarAdCos", "HarChCos", "THRLCOST"))
	day <- c(6, 8)[y$village]
	d5 <- data.frame(y[c(key, "season", "crop", "id")],
		cropped = y$mat.SOWTM,
		harvested = y$mat.HARTM,
		seed_rate = y$mat.SQTY / y$area,
		seed_cost = y$mat.SCOST / y$area,
		OM_amount = y$mat.MQTY / y$area,
		OM_cost = y$mat.MCOST / y$area,
		tractor = y$lab.TrChr > 0,
		animal = y$lab.BULLHR > 0,
		land_prep_cost = rowSums(y[c("lab.STrCost", "lab.SBUCOST", "lab.TrCost", "lab.BUCOST")]) / y$area,
		equipment_cost = rowSums(y[c("lab.STrCost", "lab.TrCost", "lab.ThrTCost")]) / y$area,
		irrigated = y$mat.IRRCOST + y$lab.47 + y$lab.48 > 0,
		irrigation_cost = y$mat.IRRCOST / y$area,
		herbicide_used = y$mat.HCOST > 0,
		herbicide_cost = y$mat.HCOST / y$area,
		labour_hh = rowSums(y[hhlabour]) / day / y$area,
		labour_hired = rowSums(y[hired]) / day / y$area,
		labour_cost = rowSums(y[wages]) / y$area,
		weeding_labour = (y$lab.44 + y$lab.45) / day / y$area,
		weeding_labour_cost = y$lab.WeedCOST / y$area,
		fertilizer_labour = (y$lab.32 + y$lab.33) / day / y$area
	)
	d4$irrigated <- d4$irrigation_number > 0
	d4$crop <- "rice"

	kharif_rice <- d1$season == "kharif" & d1$crop == "rice"
	d <- carobiner::bindr(
		merge(d1[kharif_rice, ], d4, by=c(key, "plot", "subplot", "season", "crop"), all.x=TRUE),
		merge(d1[!kharif_rice, ], d5, by=c(key, "season", "crop"), all.x=TRUE)
	)
	d <- merge(d, d3, by="id", all.x=TRUE)
	d <- merge(d, pest, by="id", all.x=TRUE)
	d <- merge(d, fungicide, by="id", all.x=TRUE)
	d <- merge(d, d2, by=key, all.x=TRUE)

	# plots with input data, but without fertilizer, insecticide or fungicide
	inputs <- !is.na(d$id)
	d$fertilizer_used <- ifelse(inputs, !is.na(d$fertilizer_type), NA)
	d$insecticide_used <- ifelse(inputs, !is.na(d$insecticide_product), NA)
	d$fungicide_used <- ifelse(inputs, !is.na(d$fungicide_product), NA)
	d$fertilizer_type[d$fertilizer_used %in% FALSE] <- "none"
	d$insecticide_product[d$insecticide_used %in% FALSE] <- "none"
	d$fungicide_product[d$fungicide_used %in% FALSE] <- "none"
	d$herbicide_product <- c("none", "unknown")[d$herbicide_used + 1]
	d$herbicide_cost[d$herbicide_used %in% FALSE] <- 0
	d[d$fertilizer_used %in% FALSE, c("fertilizer_amount", "fertilizer_cost", "N_fertilizer", "P_fertilizer", "K_fertilizer")] <- 0
	d$insecticide_cost[d$insecticide_used %in% FALSE] <- 0
	d$fungicide_cost[d$fungicide_used %in% FALSE] <- 0
	d$OM_used <- d$OM_amount > 0
	d$OM_type <- c("none", "farmyard manure")[d$OM_used + 1]
	# costs were only reported if the seed or manure was bought
	d$OM_cost[d$OM_used & d$OM_cost == 0] <- NA
	d$seed_cost[d$seed_cost %in% 0] <- NA
	d$seed_rate[d$seed_rate %in% 0] <- NA
	d$transplanting_days[!(d$planting_method %in% "transplanting") | d$transplanting_days %in% 0] <- NA
	d$land_prep_traction <- c(NA, "tractor", "animal", "tractor;animal")[1 + d$tractor + 2 * d$animal]
	d$labour <- d$labour_hh + d$labour_hired
	d$plot_labour_hh <- d$labour_hh * d$field_size
	d$plot_labour_hired <- d$labour_hired * d$field_size

	# rahat is a well with a water wheel. "Owned lift irrigation point" is not specific
	water <- c("groundwater", "groundwater", "groundwater", "pond", "groundwater", "surface water", "groundwater", "stream", "river", "unknown", "canal")
	d$source <- ifelse(d$source %in% 1:11, d$source, d$parcel_source)
	d$irrigation_source <- ifelse(d$irrigated, water[d$source], "none")

	## dates. Weeks are 1 to 48, with four weeks in a month
	d$cropped[d$cropped %in% 0] <- NA
	d$harvested[d$harvested %in% 0] <- NA
	pyear <- ifelse(d$season == "summer" | (d$season == "rabi" & d$cropped %in% 1:12), d$year + 1, d$year)
	hyear <- ifelse(d$harvested < d$cropped, pyear + 1, pyear)
	d$planting_date <- ifelse(is.na(d$cropped), pyear, sprintf("%d-%02d", as.integer(pyear), as.integer((d$cropped - 1) %/% 4 + 1)))
	d$harvest_date <- ifelse(is.na(hyear), NA, sprintf("%d-%02d", as.integer(hyear), as.integer((d$harvested - 1) %/% 4 + 1)))
	d$planting_week <- as.integer((d$cropped - 1) %% 4 + 1)
	d$harvest_week <- as.integer((d$harvested - 1) %% 4 + 1)
	d$transplanting_date <- ifelse(d$planting_method %in% "transplanting" & !is.na(d$cropped), d$planting_date, NA)

	## households
	jobs <- c("student", "farming", "services", "labourer", "household work", "household work and farm labour", "farming and services", "farming and labour", "farming and business", "household work and farming",
		"business", "farm labour", "unemployed", "household work", "legal practice", "skilled labour", "services and business", "pensioner and farming", "driving", "weaving", "farming and animal husbandry",
		"tailoring", "farming and driving", "mason", "farming and mason", "temporary services", "retired", "farming and teaching", "household work and tailoring", "mechanic", "farming and weaving",
		"household work and weaving", "farming and religious work", "mechanic", "religious work", "farming and singing", "farming and household work", "household work and services", "farming and tailoring",
		"contractor and mason", "farming and fishing", "farming and student", "farming and barber", "pensioner", "farming and dairy", "farming and contractor", "barber")
	d6 <- data.frame(
		year = as.integer(r6$YEAR),
		village = as.integer(r6[["VILLAGE...2"]]),
		type = as.integer(r6[["TYPE...4"]]),
		farmer = as.integer(r6$FARMER),
		relation = r6$RELATION,
		age = as.numeric(r6$AGE),
		sex = tolower(r6$SEX),
		education_years = as.numeric(r6$EDUC),
		occupation = jobs[as.integer(r6$EMPLOY)]
	)
	members <- aggregate(cbind(hh_size=relation) ~ year + village + type + farmer, d6, length)
	d6 <- merge(d6[d6$relation == "0", names(d6) != "relation"], members, by=key[1:4])
	d6 <- merge(d6, farm, by=key[1:4], all.x=TRUE)
	d <- merge(d, d6, by=key[1:4], all.x=TRUE)

	# village polygons in https://github.com/datta07/INDIAN-SHAPEFILES
	geo <- data.frame(
		village = 1:2,
		adm2 = c("Khordha", "Jagatsinghapur"),
		location = c("Taraboi", "Thailo"),
		longitude = c(85.6386, 86.3103),
		latitude = c(20.1314, 20.1474),
		geo_uncertainty = 1500
	)
	d <- merge(d, geo, by="village")

	d$hhid <- paste(d$village, d$type, d$farmer, sep="-")
	d$field_id <- paste(d$parcel, ifelse(is.na(d$plot), "", d$plot), d$subplot, sep="-")
	d$farm_size_class <- c("marginal", "small", "large")[d$type]
	d$survey_year <- d$year
	d$country <- "India"
	d$adm1 <- "Odisha"
	d$geo_from_source <- FALSE
	d$geo_source <- "https://github.com/datta07/INDIAN-SHAPEFILES"
	d$currency <- "INR"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_isfresh <- TRUE

	d$year <- d$village <- d$type <- d$farmer <- d$parcel <- d$plot <- d$subplot <- d$id <- d$CROP <- d$cropcode <- d$vcode <- d$remarks <- NULL
	d$cropped <- d$harvested <- d$source <- d$parcel_source <- d$tractor <- d$animal <- d$labour_hh <- d$labour_hired <- NULL

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
