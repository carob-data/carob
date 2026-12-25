# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# land_rent: rent paid for the land, in kind and in cash (currency/ha)

carob_script <- function(path) {

"
Technology, Income Distribution and Poverty in the Philippines (1992)

The study is based on village full enumeration field surveys.  The main purpose of the study is to examine the changes in the structure of rural household income and its distribution over the past decade with primary data generated through in-depth household surveys in four villages with contrasting production environments.  This study also shed light on the changes in the poverty situation of rural households over the 1985-97 period.
"

	issues <- "
	The year of a season is not certain: the manual says 1992 wet and 1993 dry season, but the data have other years for Pandan.
	One parcel (household 458, Pandan, dry) has two harvests of the same size; the second was taken to be parcel 2.
	Fertilizer, seed and other inputs of rice in Gabaldon in the dry season (92 parcels) are not in the data.
	Rice variety code 56 (14 records) is not in the codebook.
	Fertilizer quantity and value differ by a factor of two for seven records; they were not changed.
"

	notes <- "
	Survey of all households in four villages: Tubuan, Gabaldon, Signe and Pandan.
	The same villages were surveyed in 1996 (doi:10.7910/DVN/26295) and 2001 (doi:10.7910/DVN/26227), with the same household codes.
	One record per household, season, parcel and crop.
	Planting date is the year in the data, but 1993 for the dry season in Tubuan (1992 in the data).
	Harvests in pesos have a crop value but no yield. Harvests in pieces or in local units have no yield.
	A harvest of 0 is NA, unless a loss with a cause was reported; then the yield is 0.
	Yields that are not possible (very high on small areas for 4 records, 20 kg/ha for one) are NA.
	Inputs are for one or more parcels. If the total area is the same, the mean per ha was used for all parcels.
	Rates and costs use the area in the sheet with the inputs. Parcels that could not be matched are NA.
	Inputs, labour and costs per ha are NA for areas of less than 0.02 ha.
	Fertilizer rates above 1500 kg/ha, on small areas, are NA (3 records).
	Seed rates of rice above 500 kg/ha are NA (5 records).
	Urea of household 401 (Gabaldon) was changed from 400 to 100 kg, as its value shows.
	Values of fertilizer of households 71 and 440 were computed from the quantity and price.
	N, P and K are NA if the second type of complete fertilizer (unknown grade) was used.
	P and K are from the grades (P2O5 and K2O). Ammonium sulfate has 21% N and 24% S.
	Foliar fertilizer and manure are not included in N, P and K.
	Insecticide cost includes chemicals against snails.
	Labour is in person-days, without marketing; it is NA above 300 days per ha (2 records). Costs of labour include food, and are for hired labour.
	Equipment cost is for hired animals, tractors, threshers and other machines.
	Land rent is the amount of produce times its price, plus the rent in cash; it is NA if it is more than the value of the harvest.
	Stress is the cause of the reported losses.
	Topography, soil and tenure of a parcel are used for all seasons.
	Coordinates are the centroids of the villages (barangays).
	NOT PROCESSED
	Amount of the losses, value of by-products, and costs paid by the landlord.
	Sales (sheet MARKET): not by parcel, and partly in local units or as milled rice.
	Labour by operation, except for the planting method and the number of fertilizer applications.
	Labour for other crops than rice; assets, income, credit, opinions and other household members.
"

	uri <- "doi:10.7910/DVN/26294"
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

	missing <- c("", ".", "-99", "-999", "data", "not", "applicable", "na", "avg", "Free", "FALSE")
	read_sheet <- function(filename, sheet, skip) {
		f <- ff[basename(ff) == filename]
		r <- carobiner::read.excel(f, sheet=sheet, skip=skip, col_types="text", na=missing)
		# remove the year from the names
		names(r) <- sub("9[23]$", "", names(r))
		r <- r[!is.na(r$HHNO), ]
		r$hhid <- paste(r$VIL, r$HHNO, sep="_")
		r
	}
	r1 <- read_sheet("LANDU92.xls", 1, 5)
	r2 <- read_sheet("CIR_92.xls", "CIR", 5)
	r3 <- read_sheet("CINR_92.xls", 1, 5)
	r4 <- read_sheet("LABOR_92.xls", 1, 4)
	r5 <- read_sheet("CAPR_92.xls", 1, 4)
	r6 <- read_sheet("Opar_92.xls", 1, 5)
	r7 <- read_sheet("HHINFO_92.xls", "HHINFO", 5)
	r8 <- read_sheet("BASIC_92.xls", 1, 5)
	r9 <- read_sheet("LABOR4_92.xls", 1, 5)
	r10 <- read_sheet("LABOR6_92.xls", 1, 5)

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
		planting_date = r1$YEAR
	)
	# the dry season in Tubuan
	d$planting_date[d$village == "1" & d$season_code == "2"] <- "1993"
	d$season <- c("wet", "dry", "third")[as.integer(d$season_code)]
	i <- which(d$hhid == "4_458" & d$season == "dry" & d$parcel == "1")
	d$parcel[i[2]] <- "2"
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
	# the season codes are not the same as for the harvests
	r3$group <- paste(r3$hhid, crops[r3$CROP])
	inputs <- function(r) {
		x <- data.frame(
			group = r$group,
			parcel = r$PNO,
			area = round(as.numeric(r$AREAP), 4),
			urea = as.numeric(r$UREA),
			DAS = as.numeric(r$AMOSUL),
			NP = as.numeric(r$AMOPHOS),
			NPK = as.numeric(r$COMP),
			unknown = 0,
			foliar = 0,
			fertilizer_cost = as.numeric(r$VALUREA) + as.numeric(r$VAMSOL) + as.numeric(r$VAMPOS) + as.numeric(r$VCOMP),
			OM_amount = as.numeric(r$ORGANIC),
			OM_cost = as.numeric(r$VORGAN),
			insecticide_cost = as.numeric(r$INSEC),
			herbicide_cost = as.numeric(r$HERB),
			seed_cost = as.numeric(r$VALSEED),
			irrigation_cost = as.numeric(r$IRRIG) + as.numeric(r$IRFUEL)
		)
		if (!is.null(r$COMP2)) {
			x$unknown <- as.numeric(r$COMP2)
			x$foliar <- as.numeric(r$VLQFRT)
			x$fertilizer_cost <- x$fertilizer_cost + as.numeric(r$VCOMP2) + x$foliar
		} else {
			x$foliar <- ifelse(is.na(r$AGWEL), 0, as.numeric(r$VAGWEL))
			x$fertilizer_cost <- x$fertilizer_cost + x$foliar
		}
		x
	}
	names(r3)[names(r3) == "VAMSUL"] <- "VAMSOL"
	x2 <- inputs(r2)
	x2$seed_rate <- as.numeric(r2$SEEDS)
	# errors in quantity or value
	i <- which(r2$hhid == "2_401" & x2$urea == 400)
	x2$urea[i] <- 100
	i <- which(r2$hhid == "2_71" & x2$fertilizer_cost > 1700 & x2$NP == 50)
	x2$fertilizer_cost[i] <- x2$fertilizer_cost[i] - 1715 + 235
	i <- which(r2$hhid == "3_440" & r2$VALUREA == "4.5")
	x2$fertilizer_cost[i] <- x2$fertilizer_cost[i] + 445.5
	x3 <- inputs(r3)
	x3$seed_rate <- NA

	other <- d[d$crop != "rice", names(rice)[1:5]]
	other$group <- paste(other$hhid, d$crop[other$record])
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
	d$N_fertilizer <- d$urea * 0.46 + d$DAS * 0.21 + d$NP * 0.16 + d$NPK * 0.14
	d$P_fertilizer <- (d$NP * 0.20 + d$NPK * 0.14) / 2.29
	d$K_fertilizer <- d$NPK * 0.14 / 1.2051
	d$S_fertilizer <- d$DAS * 0.24
	d$fertilizer_amount <- d$urea + d$DAS + d$NP + d$NPK + d$unknown
	d[which(d$unknown > 0), c("N_fertilizer", "P_fertilizer", "K_fertilizer", "S_fertilizer")] <- NA
	# very high rates, on small areas
	i <- which(d$fertilizer_amount > 1500)
	d[i, c("N_fertilizer", "P_fertilizer", "K_fertilizer", "S_fertilizer", "fertilizer_amount", "fertilizer_cost")] <- NA
	products <- c("urea", "DAS", "NP", "NPK", "unknown", "foliar")
	d$fertilizer_type <- apply(d[products], 1, function(x) {
		if (anyNA(x)) NA else if (sum(x) == 0) "none" else paste(sort(products[x > 0]), collapse=";")
	})
	d$fertilizer_used <- d$fertilizer_type != "none"
	d$OM_used <- d$OM_amount > 0
	d$insecticide_used <- d$insecticide_cost > 0
	d$herbicide_used <- d$herbicide_cost > 0

	# type of manure; the amounts are not all in kg
	manure <- c("0"="none", "1"="cattle dung", "2"="poultry manure", "4"="guano")
	x <- merge(rice[!is.na(rice$unit), ], data.frame(unit=x2$unit, OM_type=unname(manure[r2$TYPORG])), by="unit")
	x <- stats::aggregate(x["OM_type"], x["record"], paste_na)
	d <- merge(d, x, by="record", all.x=TRUE)
	d$OM_type <- ifelse(d$OM_used, sub("none;|;none", "", d$OM_type), "none")
	d$OM_type[d$OM_used & d$OM_type %in% "none"] <- "unknown"
	d$OM_amount[which(d$OM_amount > 0 & d$OM_amount < 50)] <- NA

	## labour
	person_days <- function(r, who) {
		v <- paste0(rep(who, each=2), c("M", "F"), rep(c("PLP", "LP", "CE", "CC", "HPH"), each=2*length(who)), "MD")
		x <- sapply(r[v], as.numeric)
		apply(x, 1, sum_na)
	}
	x4 <- data.frame(
		group = paste(r4$hhid, r4$SEASON),
		parcel = r4$PNO,
		area = round(as.numeric(r4$AREAP), 4),
		labour_family = person_days(r4, "F"),
		labour_hired = person_days(r4, "H"),
		land_prep_cost = as.numeric(r4$PLPCOST) + as.numeric(r4$LPCOST),
		planting_cost = as.numeric(r4$CECOST),
		harvest_cost = as.numeric(r4$HPHCOST),
		crop_care_cost = as.numeric(r4$CCCOST)
	)
	x4$labour <- x4$labour_family + x4$labour_hired
	x4[which(x4$labour == 0), -(1:3)] <- NA
	# 630 days of hired labour for crop care
	x4[which(x4$labour > 300 * x4$area), c("labour_family", "labour_hired", "labour")] <- NA
	x4$labour_cost <- x4$land_prep_cost + x4$planting_cost + x4$harvest_cost + x4$crop_care_cost
	v <- c("labour_family", "labour_hired", "labour", "land_prep_cost", "planting_cost", "harvest_cost", "labour_cost")
	u <- match_units(rice, x4)
	rice$unit <- u$d
	x4$unit <- u$x
	x <- merge(rice, per_ha(x4, v), by="unit")
	d <- merge(d, x[c("record", v)], by="record", all.x=TRUE)
	d$plot_labour <- d$labour * d$field_size
	d$plot_labour_hired <- d$labour_hired * d$field_size

	## planting method and number of fertilizer applications
	x9 <- data.frame(group=paste(r9$hhid, r9$SEASON), parcel=r9$PNO, area=round(as.numeric(r9$AREAP), 4),
		planting_method=c("transplanting", "direct seeding")[match(r9$TYPECE, 1:2)])
	u <- match_units(rice, x9)
	x9$unit <- u$x
	rice$unit <- u$d
	x <- merge(rice, stats::aggregate(x9["planting_method"], x9["unit"], paste_na), by="unit")
	d <- merge(d, x[c("record", "planting_method")], by="record", all.x=TRUE)
	x10 <- data.frame(group=paste(r10$hhid, r10$SEASON), parcel=r10$PNO, area=round(as.numeric(r10$AREAP), 4),
		fertilizer_times=as.integer(r10$NOAPFA))
	u <- match_units(rice, x10)
	x10$unit <- u$x
	rice$unit <- u$d
	x <- merge(rice, stats::aggregate(x10["fertilizer_times"], x10["unit"], max), by="unit")
	d <- merge(d, x[c("record", "fertilizer_times")], by="record", all.x=TRUE)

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
	d[i, c("N_fertilizer", "P_fertilizer", "K_fertilizer", "S_fertilizer", "fertilizer_amount", "OM_amount", "seed_rate", "labour", "land_rent",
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
	d$survey_year <- 1992L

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
