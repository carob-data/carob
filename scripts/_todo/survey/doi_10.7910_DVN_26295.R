# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# land_rent: rent paid for the land, in kind and in cash (currency/ha)

## NEW VALUES
# fertilizer_type: NK (17-0-17)

carob_script <- function(path) {

"
Technology, Income Distribution and Poverty in the Philippines (1996)

The study is based on village full enumeration field surveys.  The main purpose of the study is to examine the changes in the structure of rural household income and its distribution over the past decade with primary data generated through in-depth household surveys in four villages with contrasting production environments.  This study also shed light on the changes in the poverty situation of rural households over the 1985-97 period.
"

	issues <- "
	The year of a season is not certain; the data have 1996 for all seasons, the manual says 1996 wet and 1997 dry season.
	Labour is not complete for most parcels in the third season in Pandan; it is NA if there is none for the harvest.
	Organic fertilizer is in an unknown unit (probably bags); the amount is not used.
	Areas of parcels in Tubuan (wet season) are not correct in the labour sheet; the areas of the harvest sheet were used.
"

	notes <- "
	Survey of all households in four villages: Tubuan, Gabaldon, Signe and Pandan.
	The same villages were surveyed in 1992 (doi:10.7910/DVN/26294) and 2001 (doi:10.7910/DVN/26227), with the same household codes.
	One record per household, season, parcel and crop.
	Planting date is 1996 for the wet season, and 1997 for the dry and third seasons (1996 in the data).
	Harvests in pesos have a crop value but no yield. Harvests in pieces or in local units have no yield.
	A harvest of 0 is NA, unless a loss with a cause was reported; then the yield is 0.
	Yields that are not possible (very high on small areas for 6 records, 40 kg/ha for 2) are NA.
	Inputs are for one or more parcels. If the total area is the same, the mean per ha was used for all parcels.
	Rates and costs use the area in the sheet with the inputs. Parcels that could not be matched are NA.
	Parcels 11, 12, etc. in the inputs of rice are varieties on the same parcel, with the area of the parcel in each row.
	Inputs, labour and costs per ha are NA for areas of less than 0.02 ha.
	Fertilizer rates above 1500 kg/ha, mostly on small areas, are NA (8 records).
	Seed rates of rice above 500 or below 10 kg/ha are NA (2 records).
	Labour is NA if it is above 300 days per ha.
	Seeds of household 521 (Gabaldon) were changed from 1000 to 100 kg, for a rate as on other parcels.
	17-0-17 (NK) was used by two households: 2 bags of 50 kg, as the price shows, and 100 kg.
	P and K are from the grades (P2O5 and K2O). Ammonium sulfate has 21% N and 24% S.
	Foliar fertilizer, zinc and manure are not included in N, P and K.
	Insecticide cost includes chemicals against snails.
	Labour is in person-days, without marketing. Several records of a parcel are parts of the labour, and were added.
	Costs of labour include food, and are for hired labour.
	Equipment cost is for hired animals, tractors, threshers and other machines.
	Land rent is the amount of produce times its price, plus the rent in cash; it is NA if it is more than the value of the harvest.
	Stress is the cause of the reported losses.
	Topography, soil and tenure of a parcel are used for all seasons.
	Coordinates are the centroids of the villages (barangays).
	NOT PROCESSED
	Amount of the losses, value of by-products, and costs paid by the landlord.
	Sales (sheet MARKET): only for part of the villages and seasons, and partly as milled rice.
	Labour by operation; labour for other crops than rice.
	Assets, income, credit, opinions and other household members.
"

	uri <- "doi:10.7910/DVN/26295"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=0,
		data_organization = "IRRI",
		publication = NA,
		project = "TIDP",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6;Claude Opus 5.6",
		carob_completion = 75
	)

	missing <- c("", ".", "-99", "-999", "free", "st", "50:50", "check inputs in WS'96 Questionnaire")
	read_sheet <- function(filename, sheet, skip) {
		f <- ff[basename(ff) == filename]
		r <- carobiner::read.excel(f, sheet=sheet, skip=skip, col_types="text", na=missing)
		# remove the year from the names
		names(r) <- sub("96$", "", names(r))
		r <- r[!is.na(r$HHNO), ]
		r$hhid <- paste(r$VIL, r$HHNO, sep="_")
		r
	}
	r1 <- read_sheet("LANDU_96.xls", 1, 6)
	r2 <- read_sheet("CIR_96.xls", 1, 6)
	r3 <- read_sheet("CINR_96.xls", 1, 6)
	r4 <- read_sheet("LABOR_96.xls", "LABOR1", 6)
	r5 <- read_sheet("CAPR_96.xls", "CAPR96", 5)
	r6 <- read_sheet("OPAR_96.xls", "Opar96", 6)
	r7 <- read_sheet("HHINFO_96.xls", "HHINFO96", 6)
	r8 <- read_sheet("BASIC_96.xls", "basic96", 5)

	sum_na <- function(x) if (all(is.na(x))) NA else sum(x, na.rm=TRUE)
	# sum of the rows; NA if all values are missing
	row_sum <- function(...) apply(cbind(...), 1, sum_na)

	## parcels and harvests
	crops <- c("1"="rice", "2"="watermelon", "3"="asparagus bean", "4"="mung bean", "5"="garlic", "6"="onion",
		"7"="eggplant", "8"="vegetable", "9"="groundnut", "10"="sweetpotato", "11"="tomato", "12"="okra",
		"14"="maize", "15"="chili pepper", "16"="cowpea", "17"="bitter gourd", "18"="squash",
		"19"="jute mallow", "21"="asparagus bean;tomato", "22"="luffa", "25"="bottle gourd", "26"="tobacco")
	unit <- tolower(r1$UNIT)
	d <- data.frame(
		hhid = r1$hhid,
		village = r1$VIL,
		season_code = r1$SEASON,
		parcel = r1$PNO,
		crop = unname(crops[r1$CROP]),
		variety_code = r1$VAR,
		field_size = round(as.numeric(r1$AREAP), 4),
		harvest = as.numeric(r1$PRODN),
		is_kg = unit %in% c("kg", "kgs"),
		crop_price = as.numeric(r1$PRICE),
		loss = row_sum(as.numeric(r1$LOSS1), as.numeric(r1$LOSS2), as.numeric(r1$LOSS3)),
		rent_kind = as.numeric(r1$RENTPK),
		rent_cash = as.numeric(r1$RENTPC),
		planting_date = ifelse(r1$SEASON == "1", "1996", "1997")
	)
	d$season <- c("wet", "dry", "third")[as.integer(d$season_code)]
	d$crop_price[!d$is_kg | (d$crop_price == 0)] <- NA

	d$yield <- ifelse(d$is_kg, d$harvest / d$field_size, NA)
	d$crop_value <- ifelse(unit == "pesos" & (d$harvest > 0), d$harvest / d$field_size, NA)
	d$yield[which(d$yield == 0 & !(d$loss > 0))] <- NA
	d$yield[which(d$yield > 0 & d$yield < 50 & !(d$loss > 0))] <- NA
	# very small areas
	limit <- ifelse(d$crop == "rice", 14000, ifelse(d$crop %in% c("mung bean", "groundnut", "garlic"), 7000, 30000))
	d$yield[which(d$yield > limit)] <- NA

	## standardized variety names
	varieties <- c("1"="IR64", "2"="IR66", "3"="IR70", "4"="IR72", "5"="IR74", "6"="PSB Rc10", "7"="PSB Rc2", "8"="PSB Rc4", 
		"9"="PSB Rc4", "10"="C3", "11"="IR64", "12"="IR32;IR64", "13"="IR36;IR64", "14"="IR64", "15"="IR64;PSB Rc10",
		"16"="IR42;IR64", "17"="IR60;IR64", "18"="IR36", "19"="IR42", "20"="CE3", "21"="IR32", "22"="IR64;Malagkit",
		"23"="IR64;PSB Rc2", "24"="California rice", "25"="IR60", "26"="C3;IR64", "27"="C438", "28"="IR76",
		"30"="Milagrosa", "31"="San Isidro", "32"="Sinandomeng", "33"="841", "34"="1-3-8", "35"="IR68", "36"="IR38",
		"37"="Dinorado", "38"="Minindanao", "39"="IR58", "40"="206", "41"="Kinarbao Putot", "42"="IR29;IR36", "43"="IR62",
		"44"="IR79", "45"="Nova", "46"="IR5;IR58", "47"="IR5", "48"="Bordagol;IR36;IR64", "49"="IR64;K-5;Kinarbao",
		"50"="Bordagol", "51"="IR64;Kinarbao", "52"="IR72;IR74", "53"="IR36;IR79", "54"="IR36;IR74", "55"="C3;PSB Rc2",
		"59"="IR36", "60"="IR60;PSB Rc10", "61"="C22", "62"="PSB Rc10", "66"="IR64;Malagkit", "70"="PSB Rc12", 
		"72"="IR94", "73"="Line 96", "74"="PSB Rc4", "75"="Fancy rice", "76"="IR64;IR78", "77"="IR78", "78"="PSB Rc10",
		"85"="IR60", "89"="PSB Rc14", "95"="PSB Rc20", "96"="PSB Rc8", "98"="IR20", "99"="PSB Rc14", "100"="PSB Rc14",
		"101"="IR29", "102"="Malagkit", "108"="IR60;PSB Rc14", "114"="PSB Rc18", "116"="PSB Rc16", "117"="PSB Rc30", 
		"118"="PSB Rc6", "119"="IR14", "120"="PSB Rc28", "121"="IR28", "122"="Super Intan", "126"="IR6", "127"="IR50", 
		"128"="IR30", "129"="IR80", "Fancy"="Fancy rice")
	d$variety <- ifelse(d$crop == "rice", varieties[d$variety_code], NA)

	## causes of the losses
	causes <- rbind(
		data.frame(code=c(1, 11, 15, 48), stress="weather-related"),
		data.frame(code=2, stress="wind"),
		data.frame(code=c(24, 29, 21, 22, 59, 4, 9, 10, 12, 51, 56), stress="drought"),
		data.frame(code=3, stress="flood"),
		data.frame(code=c(17, 27, 58), stress="excess water"),
		data.frame(code=7, stress="rodents"),
		data.frame(code=c(20, 31), stress="weeds"),
		data.frame(code=c(6, 8, 28, 39, 40, 42, 46), stress="pests"),
		data.frame(code=38, stress="disease"),
		data.frame(code=47, stress="disease;pests"),
		data.frame(code=50, stress="farm animals"),
		data.frame(code=53, stress="theft"),
		data.frame(code=c(5, 13, 14, 16, 18, 19, 23, 25, 26, 30, 33:37, 41, 43, 44, 49, 52, 54, 55, 57), stress="other")
	)
	paste_na <- function(x) {
		x <- unlist(strsplit(x[!is.na(x)], ";"))
		if (length(x) == 0) NA else paste(sort(unique(x)), collapse=";")
	}
	reason <- cbind(r1$REASON1, r1$REASON2, r1$REASON3)
	reason[] <- causes$stress[match(reason, causes$code)]
	reason[!(d$loss %in% NA) & d$loss == 0, ] <- NA
	d$stress <- apply(reason, 1, paste_na)
	d$stress[which(d$loss == 0)] <- "none"

	# unidentified crop
	d <- d[!is.na(d$crop), ]

	## match the inputs with the parcels of a household in a season (group)
	# The unit is a parcel, or all parcels if the numbers or areas of the parcels differ but the total area does not
	match_units <- function(d, x) {
		d$unit <- NA
		x$unit <- NA
		for (g in unique(d$group[d$group %in% x$group])) {
			i <- which(d$group == g)
			j <- which(x$group == g)
			i <- i[order(d$field_size[i], as.numeric(d$parcel[i]))]
			j <- j[order(x$area[j], as.numeric(x$parcel[j]))]
			if (anyNA(x$area[j])) {
				# area not known
				if (length(i) == length(j)) j <- j[order(as.numeric(x$parcel[j]))]
				i <- i[order(as.numeric(d$parcel[i]))]
				k <- if (length(i) == length(j)) 1:length(i) else match(d$parcel[i], x$parcel[j])
				if (anyNA(k) || anyDuplicated(x$parcel[j])) next
			} else if (length(i) == length(j) && all(abs(d$field_size[i] - x$area[j]) < 0.02)) {
				k <- 1:length(i)
			} else if (abs(sum(d$field_size[i]) - sum(x$area[j])) <= 0.1 * sum(d$field_size[i])) {
				k <- rep(1, length(i))
				x$unit[j] <- paste(g, 1)
			} else {
				k <- match(paste(d$parcel[i], d$field_size[i]), paste(x$parcel[j], x$area[j]))
			}
			d$unit[i] <- ifelse(is.na(k), NA, paste(g, k))
			if (all(is.na(x$unit[j]))) x$unit[j] <- paste(g, 1:length(j))
		}
		list(d=d$unit, x=x$unit)
	}
	# amounts per ha
	per_ha <- function(x, v) {
		x <- x[!is.na(x$unit), ]
		a <- stats::aggregate(x[c("area", v)], x["unit"], sum)
		a[v] <- a[v] / a$area
		a$area <- NULL
		a
	}
	d$record <- 1:nrow(d)
	rice <- d[d$crop == "rice", c("record", "hhid", "season_code", "parcel", "field_size")]
	rice$group <- paste(rice$hhid, rice$season_code)

	## current inputs for rice and for other crops
	r2$group <- paste(r2$hhid, r2$SEASON)
	r3$group <- paste(r3$hhid, r3$SEASON, crops[r3$CROP])
	# note about ammonium sulfate in the column for ammonium phosphate
	i <- which(r2$AMOPHOS == "(21-0-0-24)")
	r2[i, c("AMOPHOS", "VAMPOS")] <- "0"
	r2$VLQFRT[r2$VLQFRT %in% "180 / 220"] <- "400"
	# all varieties have the same amounts
	r2 <- r2[!(r2$hhid == "4_645" & r2$SEASON == "1" & r2$PNO == "12"), ]
	r2 <- unique(r2)
	# 11, 12, ... are varieties on parcel 1
	i <- nchar(r2$PNO) > 1
	r2$PNO <- substr(r2$PNO, 1, 1)
	r2$AREAP[i & duplicated(r2[c("group", "PNO")])] <- "0"
	inputs <- function(r) {
		x <- data.frame(
			group = r$group,
			parcel = r$PNO,
			area = round(as.numeric(r$AREAP), 4),
			urea = as.numeric(r$UREA),
			DAS = as.numeric(r$AMOSUL),
			NP = as.numeric(r$AMOPHOS),
			NPK = as.numeric(r$COMP),
			DAP = 0,
			NK = 0,
			"Zinc oxide" = 0,
			ZnSO4 = 0,
			foliar = ifelse(is.na(r$VLQFRT), 0, as.numeric(r$VLQFRT)),
			fertilizer_cost = as.numeric(r$VALUREA) + as.numeric(r$VAMSOL) + as.numeric(r$VAMPOS) + as.numeric(r$VCOMP),
			OM_amount = as.numeric(r$ORGANIC),
			OM_cost = as.numeric(r$VORGAN),
			insecticide_cost = as.numeric(r$INSEC),
			herbicide_cost = as.numeric(r$HERB),
			seed_cost = as.numeric(r$VALSEED),
			irrigation_cost = as.numeric(r$IRRIG) + as.numeric(r$IRFUEL),
			check.names = FALSE
		)
		x$fertilizer_cost <- x$fertilizer_cost + x$foliar
		x
	}
	x2 <- inputs(r2)
	x2$DAP <- as.numeric(r2$"18460")
	# the quantity is in bags of 50 kg if the price is for a bag
	x2$NK <- as.numeric(r2$"17-0-17") * ifelse(r2$PR17017 %in% "465", 50, 1)
	x2$"Zinc oxide" <- as.numeric(r2$ZOXIDE)
	x2$ZnSO4 <- as.numeric(r2$ZSULFATE)
	x2$fertilizer_cost <- x2$fertilizer_cost + as.numeric(r2$V18460) + as.numeric(r2$VZOXIDE) + as.numeric(r2$VZSULF) + 
		ifelse(x2$NK == 0, 0, as.numeric(r2$V17017))
	x2$seed_rate <- as.numeric(r2$SEEDS)
	i <- which(r2$hhid == "2_521" & x2$seed_rate == 1000)
	x2$seed_rate[i] <- 100
	x2$seed_cost[i] <- x2$seed_cost[i] / 10
	x3 <- inputs(r3)
	x3$seed_rate <- NA

	other <- d[d$crop != "rice", names(rice)[1:5]]
	other$group <- paste(other$hhid, other$season_code, d$crop[other$record])
	v <- names(x2)[-(1:3)]
	u <- match_units(rice, x2)
	rice$unit <- u$d
	x2$unit <- u$x
	u <- match_units(other, x3)
	other$unit <- u$d
	x3$unit <- u$x
	x <- rbind(merge(rice, per_ha(x2, v), by="unit"), merge(other, per_ha(x3, v), by="unit"))
	d <- merge(d, x[c("record", v)], by="record", all.x=TRUE)

	d$seed_rate[which(d$seed_rate > 500 | d$seed_rate < 10)] <- NA
	d$N_fertilizer <- d$urea * 0.46 + d$DAS * 0.21 + d$NP * 0.16 + d$NPK * 0.14 + d$DAP * 0.18 + d$NK * 0.17
	d$P_fertilizer <- (d$NP * 0.20 + d$NPK * 0.14 + d$DAP * 0.46) / 2.29
	d$K_fertilizer <- (d$NPK * 0.14 + d$NK * 0.17) / 1.2051
	d$S_fertilizer <- d$DAS * 0.24
	d$fertilizer_amount <- d$urea + d$DAS + d$NP + d$NPK + d$DAP + d$NK
	# very high rates, on small areas
	i <- which(d$fertilizer_amount > 1500)
	d[i, c("N_fertilizer", "P_fertilizer", "K_fertilizer", "S_fertilizer", "fertilizer_amount", "fertilizer_cost")] <- NA
	products <- c("urea", "DAS", "NP", "NPK", "DAP", "NK", "Zinc oxide", "ZnSO4", "foliar")
	d$fertilizer_type <- apply(d[products], 1, function(x) {
		if (anyNA(x)) NA else if (sum(x) == 0) "none" else paste(sort(products[x > 0]), collapse=";")
	})
	d$fertilizer_used <- d$fertilizer_type != "none"
	d$OM_used <- d$OM_amount > 0
	d$insecticide_used <- d$insecticide_cost > 0
	d$herbicide_used <- d$herbicide_cost > 0

	d$OM_type <- ifelse(d$OM_used, "unknown", "none")
	d$OM_amount <- NULL

	## labour
	person_days <- function(r, who) {
		v <- paste0(rep(who, each=2), c("M", "F"), rep(c("PLP", "LP", "CE", "CC", "HPH"), each=2*length(who)), "MD")
		x <- sapply(r[v], as.numeric)
		apply(x, 1, sum_na)
	}
	x4 <- data.frame(
		area = round(as.numeric(r4$AREAP), 4),
		labour_family = person_days(r4, "F"),
		labour_hired = person_days(r4, "H"),
		harvest_days = apply(sapply(r4[c("FMHPHMD", "FFHPHMD", "HMHPHMD", "HFHPHMD")], as.numeric), 1, sum_na),
		land_prep_cost = as.numeric(r4$PLPCOST) + as.numeric(r4$LPCOST),
		planting_cost = as.numeric(r4$CECOST),
		harvest_cost = as.numeric(r4$HPHCOST),
		crop_care_cost = as.numeric(r4$CCCOST)
	)
	x4[x4 < 0] <- NA
	# the records with the same parcel number are for different operations
	first <- !duplicated(r4[c("hhid", "SEASON", "PNO")])
	area <- x4$area[first]
	x4 <- stats::aggregate(x4[-1], list(parcel=r4$PNO, group=paste(r4$hhid, r4$SEASON)), sum)
	i <- match(paste(x4$group, x4$parcel), paste(r4$hhid, r4$SEASON, r4$PNO)[first])
	x4$area <- area[i]
	# areas of other parcels
	x4$area[grepl("^1_.* 1$", x4$group)] <- NA
	x4$labour <- x4$labour_family + x4$labour_hired
	x4 <- x4[!(x4$labour %in% 0), ]
	x4$labour_cost <- x4$land_prep_cost + x4$planting_cost + x4$harvest_cost + x4$crop_care_cost
	# too high
	i <- which(x4$labour > 300 * x4$area)
	x4[i, c("labour_family", "labour_hired", "labour", "planting_cost", "labour_cost")] <- NA
	# not complete
	i <- which(x4$harvest_days == 0)
	x4[i, c("labour_family", "labour_hired", "labour", "land_prep_cost", "planting_cost", "harvest_cost", "labour_cost")] <- NA
	v <- c("labour_family", "labour_hired", "labour", "land_prep_cost", "planting_cost", "harvest_cost", "labour_cost")
	u <- match_units(rice, x4)
	rice$unit <- u$d
	x4$unit <- u$x
	i <- is.na(x4$area)
	x4$area[i] <- rice$field_size[match(x4$unit[i], rice$unit)]
	x <- merge(rice, per_ha(x4, v), by="unit")
	d <- merge(d, x[c("record", v)], by="record", all.x=TRUE)
	d$plot_labour <- d$labour * d$field_size
	d$plot_labour_hired <- d$labour_hired * d$field_size

	## animals and machines
	x5 <- data.frame(
		group = paste(r5$hhid, r5$SEASON),
		parcel = r5$PNO,
		area = NA,
		equipment = as.numeric(r5$ANICOST) + as.numeric(r5$HRCOST) + as.numeric(r5$THCOST) + as.numeric(r5$OMCOST)
	)
	u <- match_units(rice, x5)
	rice$unit <- u$d
	x5$unit <- u$x
	x <- merge(rice[!is.na(rice$unit), ], x5[c("unit", "equipment")], by="unit")
	d <- merge(d, x[c("record", "equipment")], by="record", all.x=TRUE)
	d$equipment_cost <- d$equipment / d$field_size

	## characteristics of the parcels
	tenure <- c("1"="share tenant", "2"="leasehold", "3"="leasehold", "4"="certificate of land transfer", "5"="mortgaged in",
		"6"="owned", "7"="borrowed", "8"="communal", "9"="homestead", "10"="leasehold;share tenant", "11"="leasehold;owned", 
		"12"="leasehold;mortgaged in", "13"="mortgaged in;owned", "14"="owned;share tenant", "15"="owned", "16"="owned")
	topography <- c("upland", "lowland, not flooded", "lowland, flooded up to 30 cm", "lowland, flooded 30 to 100 cm",
		"lowland, flooded above 100 cm", "upland and lowland", "lowland, flooded up to 30 cm")
	source <- c("none", "canal", "canal", "unknown", "none", "unknown", "river", "spring", "none")
	lifting <- c(NA, "gravity", "gravity", NA, NA, "motorized pump", NA, "gravity", NA)
	d6 <- data.frame(
		hhid = r6$hhid,
		parcel = r6$PNO,
		landscape_position = topography[as.integer(r6$TOPOG)],
		soil_quality = c("very good", "good", "average", "poor", "acidic")[as.integer(r6$SOILQ)],
		irrigation_source = source[as.integer(r6$IRRIGS)],
		irrigation_lifting = lifting[as.integer(r6$IRRIGS)],
		land_tenure = unname(tenure[r6$TENURE])
	)
	d6$irrigated <- d6$irrigation_source != "none"
	d6 <- d6[!duplicated(d6[c("hhid", "parcel")]), ]
	d <- merge(d, d6, by=c("hhid", "parcel"), all.x=TRUE)

	d$land_rent <- (ifelse(d$rent_kind == 0, 0, d$rent_kind * d$crop_price) + d$rent_cash) / d$field_size
	# no information
	d$land_rent[(d$land_rent %in% 0) & !(d$land_tenure %in% "owned")] <- NA
	# more than the value of the harvest
	d$land_rent[which(d$land_rent > (d$yield * d$crop_price))] <- NA

	# amounts per ha are not useful for very small areas
	i <- which(d$field_size < 0.02)
	d[i, c("N_fertilizer", "P_fertilizer", "K_fertilizer", "S_fertilizer", "fertilizer_amount", "seed_rate", "labour", "land_rent",
		grep("_cost$", names(d), value=TRUE))] <- NA

	## household
	dh <- data.frame(
		hhid = r7$hhid,
		is_head = TRUE,
		sex = c("male", "female")[as.integer(r7$SEXHH)],
		age = as.numeric(r7$AGEHH),
		civil_status = c("single", "married", "separated", "widowed")[as.integer(r7$CIVILHH)],
		hh_size = as.integer(r7$HHMEM)
	)
	d <- merge(d, dh, by="hhid", all.x=TRUE)
	# operated land by season. Some households have a record for each parcel
	land <- data.frame(hhid=r8$hhid, season=rep(c("wet", "dry", "third"), each=nrow(r8)),
		cropland=as.numeric(c(r8$LANDOPRW, r8$LANDOPRD, r8$LANDOPR3)))
	land <- stats::aggregate(land["cropland"], land[c("hhid", "season")], sum)
	d <- merge(d, land, by=c("hhid", "season"), all.x=TRUE)
	d$cropland[which(d$cropland < d$field_size)] <- NA
	# 90 and 91 are not a grade
	education <- unique(data.frame(hhid=r8$hhid, education_years=as.numeric(ifelse(r8$HHEDUC %in% c("90", "91"), "0", r8$HHEDUC))))
	education <- education[!(education$hhid %in% education$hhid[duplicated(education$hhid)]), ]
	d <- merge(d, education, by="hhid", all.x=TRUE)

	geo <- data.frame(
		village = c("1", "2", "3", "4"),
		location = c("Tubuan", "Gabaldon", "Signe", "Pandan"),
		adm2 = c("Pila", "Mu\u00f1oz", "Igbaras", "Dingle"),
		adm1 = c("Laguna", "Nueva Ecija", "Iloilo", "Iloilo"),
		latitude = c(14.2332, 15.7177, 10.7364, 10.9745),
		longitude = c(121.3483, 120.8692, 122.2629, 122.6609),
		geo_uncertainty = c(1500, 1766, 1385, 1258)
	)
	d <- merge(d, geo, by="village")
	d$geo_source <- "https://github.com/faeldon/philippines-json-maps"
	d$geo_from_source <- FALSE
	d$country <- "Philippines"
	d$survey_year <- 1996L

	d$yield_part <- ifelse(d$crop %in% c("rice", "maize"), "grain", 
		ifelse(d$crop %in% c("mung bean", "cowpea"), "seed",
		ifelse(d$crop %in% c("groundnut", "asparagus bean"), "pod",
		ifelse(d$crop == "sweetpotato", "roots",
		ifelse(d$crop %in% c("garlic", "onion"), "bulbs",
		ifelse(d$crop %in% c("jute mallow", "tobacco"), "leaves", 
		ifelse(d$crop %in% c("vegetable", "asparagus bean;tomato"), NA, "fruit")))))))
	d$yield_isfresh <- TRUE
	d$currency <- "PHP"
	d$trial_id <- paste(d$hhid, d$season, sep="_")
	d$field_id <- paste(d$hhid, d$parcel, sep="_")
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d <- d[order(d$record), ]
	d$record_id <- as.integer(1:nrow(d))
	d[c("record", "village", "season_code", "parcel", "variety_code", "harvest", "is_kg", "loss", "rent_kind", "rent_cash",
		products, "labour_family", "labour_hired", "equipment")] <- NULL

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
