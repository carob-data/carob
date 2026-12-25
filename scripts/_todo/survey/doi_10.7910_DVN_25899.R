# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# parcel_area: total area of the parcel (ha); field_size is the area planted with the crop, which can be a part of the parcel
# production_status: production compared with a normal year, according to the farmer
# yield_loss: loss of production reported by the farmer (kg/ha)
# land_prep_labour, planting_labour, irrigation_labour, biocide_labour, harvest_labour: labour by operation, family and hired (person-days/ha)

## NEW VALUES
# season: early, middle, late (cropping seasons in the source)
# fertilizer_type: nitrogen, phosphate, potash (type known, product not known)

carob_script <- function(path) {

"
Survey for Assessment of Rural Socio-Economic Conditions in China (2004 - 2005)

To examine and analyze the growth of rice production, economic inefficiency, as well as yield gaps caused by inefficiently using existing resources and technology in China.
"

issues <- "
	Changjiang and Fuyang (Fangquan) coordinates are from the county, not the village; the source of the coordinates of Fuxia is not known.
	Fertilizer is only given as nitrogen, phosphate and potash (kg); it is taken as weight of product, so N, P and K are NA.
	The unit of area is not in the coding manual. It is mu (1/15 ha): rice yields are then 5 to 7 t/ha, as expected.
	Seed has no unit in the coding manual; kg was used (7 to 15 kg/mu for direct seeded and 1 kg/mu for hybrid rice).
	The time of planting seems to be sowing for some households, and transplanting for others.
	Many gardens in Xieleqiao and Fuxia have the same vegetable harvest in all seasons; it may be the harvest of the year.
	Yields of vegetables on gardens of less than 0.1 mu are up to 100 t/ha; areas and harvests are rounded.
	Variety 'Huayu 1' (30 parcels) is taken as japonica rice; its season, yield, seed and price are those of Xiushui rice.
	Vegetables have yields of only 600 to 900 kg/ha on some dry parcels in Xieleqiao and Fuxia; perhaps another crop.
	Soil type 3 (all parcels in Changjiang) is not in the coding manual.
"

notes <- "
	Survey of 708 households in four villages; three seasons (late 2004, early 2005 and middle 2005).
	The 1994-95 round is doi:10.7910/DVN/26631; household numbers are the same, but the households cannot be linked (ages do not match).
	One record per parcel, season and crop (sheet LANDU). Yield is production / area.
	Inputs, labour, dates and prices were asked for one crop per household and season, mostly for the total area.
	They are linked by household, season and crop, and by area or production, and are averages if several parcels match.
	Records without field_id are crops in the household sheets that are not in the list of parcels.
	Where only a part of the parcel was planted, field_size is the planted area and parcel_area that of the parcel.
	Only the month of planting and harvest is used; the years in the source are those of data entry.
	fertilizer_amount is the weight of all products; the amounts by type are in the long table.
	land_prep_cost is for hired machines and animals. Labour is in person-days, family and hired.
	Codes 10 (cash crop) and 11 (other) without a crop name were removed.
	Impossible yields are NA (cereals > 15 t/ha, vegetables > 100 t/ha), as are zero harvests and typing errors in inputs.
	Prices above 100 are per 100 kg. Household 3_195 has two crops in one record; these were split.
	Parcels with two crops and one area (4) have no yield. Fertilizer, pesticide and irrigation costs can include labour.
	Production in the household sheets is only used for crops without a parcel, and to correct impossible yields.
	NOT PROCESSED: hired labour and wages, by-products, normal production, first pesticide application, threshing and transport costs.
	NOT PROCESSED: remittances, assets, livestock, marketing, loans, expenditure, attitudes and off-farm work.
"

	uri <- "doi:10.7910/DVN/25899"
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
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_completion = 75
	)

	f <- ff[basename(ff) == "CHINA05.xls"]

	# all sheets are read as text, because there is text in columns with numbers
	# not a number: "own labour", "any time", "as needed" and ranges (5 or 6 times, 4 to 6 days)
	na <- c("", ".", "\u81ea\u5df1\u64ad\u571f", "\u968f\u65f6", "\u968f\u673a", "5\u30016", "4\u81f36\u5929")
	r1 <- carobiner::read.excel(f, sheet="BASIC", skip=5, col_types="text")
	r2 <- carobiner::read.excel(f, sheet="LANDU", skip=5, col_types="text")
	r7 <- carobiner::read.excel(f, sheet="INCOME", skip=5, col_types="text")
	# the same sheets for the late, early and middle season
	r3 <- lapply(c("AGPRAC1", "AGPRAC2", "AGPRAC3"), \(s) carobiner::read.excel(f, sheet=s, skip=5, col_types="text"))
	r4 <- lapply(c("LABOR1", "LABOR3", "LABOR5"), \(s) carobiner::read.excel(f, sheet=s, skip=5, col_types="text", na=na))
	r5 <- lapply(c("LABOR2", "LABOR4", "LABOR6"), \(s) carobiner::read.excel(f, sheet=s, skip=5, col_types="text", na=na))
	r6 <- lapply(c("PRODL04", "PRODE05", "PRODM05"), \(s) carobiner::read.excel(f, sheet=s, skip=5, col_types="text", na=na))

	# suffix of the variable names by season
	sfx <- c("L04", "E05", "M05")
	season <- c("late", "early", "middle")
	mu <- 1 / 15

	## crop codes and names in the source (Chinese names in unicode). Other entries are not an identified crop
	crops <- data.frame(
		label = c("1", "2", "3", "4", "5", "6", "7", "8", "9", "03", "\u79c0\u6c3403", "09", "\u79c0\u6c3409", "110", "\u79c0\u6c34110",
			"\u82b1\u80b21\u53f7", "2070", "\u6742\u4ea42070", "3-2070", "3-2070-1", "3-2070-2", "3-2070-9", "3-3070", "3-2027", "2-2070", "9\u30015", "9\u30015",
			"\u83dc\u7c7b", "\u68a810", "\u5e38\u5e74\u751f\u68a8\u6811", "\u6843\u6728", "11\uff08\u6c34\u679c\uff09", "\u6c34\u679c",
			"\u6c34\u679c\uff08\u68a8\u3001\u6843\uff09", "11\uff08\u82a6\u7b0b\uff09", "\u82a6\u7b0b", "\u897f\u74dc"),
		crop = c("rice", "rice", "rice", "wheat", "barley", "soybean", "sweetpotato", "oilseed", "vegetable", "rice", "rice", "rice", "rice", "rice", "rice",
			"rice", "rice", "rice", "rice", "rice", "rice", "rice", "rice", "rice", "rice", "vegetable", "barley", "vegetable", "pear", "pear", "peach", "fruit",
			"fruit", "fruit", "asparagus", "asparagus", "watermelon"),
		variety = c(NA, NA, NA, NA, NA, NA, NA, NA, NA, "Xiushui 03", "Xiushui 03", "Xiushui 09", "Xiushui 09", "Xiushui 110", "Xiushui 110", "Huayu 1",
			"2070", "2070", "2070", "2070", "2070", "2070", "3070", "2027", "2070", NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA),
		variety_type = c("japonica", "indica", "hybrid", NA, NA, NA, NA, NA, NA, "japonica", "japonica", "japonica", "japonica", "japonica", "japonica",
			"japonica", "hybrid", "hybrid", "hybrid", "hybrid", "hybrid", "hybrid", "hybrid", "hybrid", NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA)
	)
	crops$yield_part <- c(rice="grain", wheat="grain", barley="grain", soybean="seed", oilseed="seed", sweetpotato="roots", pear="fruit", peach="fruit", fruit="fruit", watermelon="fruit", asparagus="stems")[crops$crop]

	## households
	bas <- data.frame(
		hhid = paste(r1$VLAGE, as.integer(r1$HHNO), sep="_"),
		relation = r1$HHREL,
		age = as.numeric(r1$HMAGE),
		sex = c("1"="male", "2"="female")[r1$HMSEX],
		education_years = as.numeric(r1$HMEDUC)
	)
	hh <- aggregate(data.frame(hh_size=bas$hhid), bas["hhid"], length)
	head <- bas[bas$relation %in% "1", c("hhid", "age", "sex", "education_years")]
	head$is_head <- TRUE
	hh <- merge(hh, head, by="hhid", all.x=TRUE)
	land <- data.frame(
		hhid = paste(r2$VLAGE, as.integer(r2$HHNO), sep="_"),
		farmland = ifelse(r2$TYPEO %in% "3", 0, as.numeric(r2$PAREA) * mu),
		farmland_rentedin = ifelse(r2$TYPEO %in% "4", as.numeric(r2$PAREA) * mu, 0),
		farmland_rentedout = ifelse(r2$TYPEO %in% "3", as.numeric(r2$PAREA) * mu, 0)
	)
	hh <- merge(hh, aggregate(. ~ hhid, land, sum), by="hhid", all.x=TRUE)
	income <- data.frame(hhid = paste(r7$VLAGE, as.integer(r7$HHNO) + ifelse(r7$VLAGE == "4" & as.integer(r7$HHNO) < 3000, 3000, 0), sep="_"), hh_income = as.numeric(r7$TNETINC))
	hh <- merge(hh, income, by="hhid", all.x=TRUE)

	## parcels by season
	area <- as.numeric(r2$PAREA) * mu
	hhid <- paste(r2$VLAGE, as.integer(r2$HHNO), sep="_")
	p <- lapply(1:3, \(i) data.frame(
		hhid = hhid,
		field_id = make.unique(paste(hhid, r2$PNO, sep="_")),
		village = r2$VLAGE,
		season = season[i],
		label = r2[[paste0("CR", sfx[i])]],
		production = r2[[paste0("PR", sfx[i])]],
		area = area,
		land_use = c("1"="paddy field", "2"="dry land", "3"="sloping field", "4"="water area")[r2$TYPEP],
		landscape_position = c("1"="lowland flat", "2"="upland flat", "3"="upland sloping", "4"="pond")[r2$TOPOG],
		land_tenure = c("1"="family plot", "2"="contracted", "3"="rented out", "4"="rented in")[r2$TYPEO],
		soil_type = c("1"="red soil", "2"="other", "2\u6c99"="sandy soil", "2\u7070"="grey soil", "\u7c98\u571f"="clay soil")[r2$TSOIL],
		soil_quality = c("1"="good", "2"="average", "3"="poor")[r2$QSOIL],
		irrigated = c("1"=TRUE, "2"=FALSE)[r2$IRIG]
	))
	p <- do.call(rbind, p)
	# "1400 (middle rice)"
	p$production[p$production %in% "1400\uff08\u4e2d\u7a3b\uff09"] <- "1400"
	mixed <- "9\u30015"

	p <- p[!is.na(p$label), ]
	p <- merge(p, crops, by="label")
	p$pid <- seq_len(nrow(p))
	# there is one production for two crops, or two for one area
	i <- p$label %in% mixed
	p$production[i] <- NA
	p$production <- as.numeric(p$production)

	## one crop for each household and season, with inputs, labour and production
	h <- lapply(1:3, \(i) {
		a <- r3[[i]]
		names(a) <- sub(sfx[i], "", names(a))
		b <- r4[[i]]
		names(b) <- sub(sfx[i], "", names(b))
		e <- r5[[i]]
		names(e) <- sub(sfx[i], "", names(e))
		g <- r6[[i]]
		names(g) <- sub(sfx[i], "", names(g))
		a <- data.frame(
			hhid = paste(a$VLAGE, as.integer(a$HHNO), sep="_"),
			season = season[i],
			label = a$CR,
			h_area = a$AR,
			planting = a$PTG,
			harvest = a$HV
		)
		b <- data.frame(
			hhid = paste(b$VLAGE, as.integer(b$HHNO), sep="_"),
			land_prep_times = b$NP,
			land_prep_labour = b$TMP,
			tractor = b$TRC,
			animal = b$ANC,
			planting_method = b[["CE...11"]],
			planting_cost = b[["CE...10"]],
			seed_rate = b$QS,
			seed_cost = b$VS,
			planting_labour = b$TMCE,
			weeding_times = b$NW,
			herbicide_cost = b$VH,
			weeding_labour = b$TMH
		)
		e <- data.frame(
			hhid = paste(e$VLAGE, as.integer(e$HHNO), sep="_"),
			irrigation_number = e$NI,
			irrigation_labour = e$TMI,
			irrigation_cost = e$VI,
			fertilizer_times = e$NF,
			fertilizer_amount = e$QF,
			fN = e$QNF,
			fP = e$QPF,
			fK = e$QKF,
			fertilizer_cost = e$VF,
			biocide_times = e$NP,
			biocide_cost = e$VP,
			fertilizer_labour = e$TMF,
			biocide_labour = e$TMP,
			harvest_labour = e$TMHT,
			harvest_cost = e$HT,
			fcost = e$FER,
			pcost = e$PEST,
			icost = e$IRR
		)
		g <- data.frame(
			hhid = paste(g$VLAGE, as.integer(g$HHNO), sep="_"),
			h_production = g$CR,
			crop_price = g$PRIC,
			production_status = c("1"="average or above", "2"="below average")[g$PSTUS],
			loss_reason = g$R1,
			yield_loss = g[[grep("^TLOS", names(g))]]
		)
		a <- merge(a, b, by="hhid", all.x=TRUE)
		a <- merge(a, e, by="hhid", all.x=TRUE)
		merge(a, g, by="hhid", all.x=TRUE)
	})
	h <- do.call(rbind, h)

	# one household has two crops in one record, separated by a full-width slash
	i <- grep("\uff0f", h$h_area)
	x <- h[i, ]
	x[] <- lapply(x, \(v) sub(".*\uff0f", "", v))
	h[i, ] <- lapply(h[i, ], \(v) sub("\uff0f.*", "", v))
	h <- rbind(h, x)
	h$compound <- h$fN %in% "\u590d\u5408"
	h[h$compound, c("fN", "fP", "fK")] <- NA

	text <- c("hhid", "season", "label", "planting", "harvest", "planting_method", "production_status", "loss_reason", "compound")
	i <- !(names(h) %in% text)
	h[i] <- lapply(h[i], as.numeric)
	h <- merge(h[(h$h_area > 0) %in% TRUE, ], crops, by="label")
	h$hid <- seq_len(nrow(h))
	h$h_area <- h$h_area * mu
	per_ha <- c("land_prep_labour", "tractor", "animal", "seed_rate", "seed_cost", "planting_labour", "herbicide_cost", "weeding_labour",
		"irrigation_labour", "irrigation_cost", "fertilizer_amount", "fN", "fP", "fK", "fertilizer_cost", "biocide_cost", "yield_loss",
		"planting_cost", "fertilizer_labour", "biocide_labour", "harvest_labour", "harvest_cost", "fcost", "pcost", "icost")
	h[per_ha] <- h[per_ha] / h$h_area
	# hired machines and animals
	h$land_prep_cost <- ifelse(is.na(h$tractor) & is.na(h$animal), NA, rowSums(h[, c("tractor", "animal")], na.rm=TRUE))
	h$land_prep_traction <- ifelse(h$tractor > 0 & h$animal > 0, "tractor;animal", NA)
	h$land_prep_traction[h$tractor > 0 & !(h$animal > 0) %in% TRUE] <- "tractor"
	h$land_prep_traction[h$animal > 0 & !(h$tractor > 0) %in% TRUE] <- "animal"
	h$land_prep_traction[!(h$land_prep_cost > 0) %in% TRUE] <- NA
	h$tractor <- h$animal <- NULL
	# the total is missing or lower than the amount of the types
	types <- rowSums(h[, c("fN", "fP", "fK")], na.rm=TRUE)
	i <- which(types > 0 & (is.na(h$fertilizer_amount) | h$fertilizer_amount < types | h$fertilizer_amount > 300 / mu))
	h$fertilizer_amount[i] <- types[i]
	# the value of the input is often missing; the total cost of the operation is then the same, or includes some labour
	h$fertilizer_cost <- ifelse(is.na(h$fertilizer_cost), h$fcost, h$fertilizer_cost)
	h$biocide_cost <- ifelse(is.na(h$biocide_cost), h$pcost, h$biocide_cost)
	h$irrigation_cost <- ifelse(is.na(h$irrigation_cost), h$icost, h$irrigation_cost)
	h$fcost <- h$pcost <- h$icost <- NULL
	# prices per 100 kg
	i <- which(h$crop_price > 100 & h$crop_price < 200)
	h$crop_price[i] <- h$crop_price[i] / 100
	h$planting_method <- c("1"="direct seeding", "2"="transplanting", "1\uff1b2"="direct seeding;transplanting", "2\u20141"="direct seeding;transplanting")[h$planting_method]
	h$stress <- c("1"="drought", "2"="flood", "3"="wind", "4"="disease", "5"="pests", "6"="weeds", "8"="other",
		"4\u30015"="disease;pests", "4\u20145"="disease;pests", "3\u30014\u30015"="wind;disease;pests",
		"\u5929\u6c14"="weather-related", "\u6c14\u5019"="weather-related", "\u5929\u6c14\u53cd\u590d"="weather-related",
		"\u6c14\u5019\u548c\u75c5\u866b"="weather-related;disease;pests", "\u75c5\u5bb3\u7b49\u5929\u6c14\u5f71\u54cd"="disease;weather-related")[h$loss_reason]
	h$loss_reason <- NULL

	## link the crop of each household and season to the parcels:
	## to all parcels if the total area or production is the same, else to the parcel with the same area or production
	m <- merge(
		h[, c("hid", "hhid", "season", "crop", "variety_type", "h_area", "h_production")],
		p[, c("pid", "hhid", "season", "crop", "variety_type", "area", "production")],
		by=c("hhid", "season", "crop"), suffixes=c("_h", "")
	)
	m$production[is.na(m$production)] <- 0
	m$type <- (m$variety_type_h == m$variety_type) %in% TRUE
	same_area <- abs(m$area - m$h_area) < 0.0015
	same_prod <- (m$production == m$h_production & m$production > 0) %in% TRUE
	m$score <- same_area + 2 * same_prod + 0.5 * m$type
	m$best <- m$score >= 1 & m$score == ave(m$score, m$hid, FUN=max)
	m$best <- m$best & ave(as.integer(m$best), m$hid, FUN=cumsum) == 1
	m$all <- abs(ave(m$area, m$hid, FUN=sum) - m$h_area) < 0.0015 |
		(ave(m$production, m$hid, FUN=sum) == m$h_production & m$h_production > 0) %in% TRUE
	m$alltype <- m$type & abs(ave(m$area * m$type, m$hid, FUN=sum) - m$h_area) < 0.0015
	some <- \(x) ave(as.integer(x), m$hid, FUN=max) == 1
	m$keep <- ifelse(some(m$all), TRUE, ifelse(some(m$alltype), m$alltype, ifelse(some(m$best), m$best, TRUE)))
	m <- m[m$keep, ]
	m$single <- ave(m$hid, m$hid, FUN=length) == 1
	m$same_prod <- (m$production == m$h_production & m$production > 0) %in% TRUE

	h1 <- merge(m[, c("hid", "pid", "single", "same_prod")], h[, setdiff(names(h), c("label", "hhid", "season", "crop", "variety", "variety_type", "yield_part"))], by="hid")
	d1 <- merge(p, h1, by="pid", all.x=TRUE)
	# the area that was planted with the crop, if that was a part of the parcel
	part <- (d1$single & d1$same_prod & d1$h_area < (d1$area - 0.0015)) %in% TRUE
	d1$parcel_area <- d1$area
	d1$field_size <- ifelse(part, d1$h_area, d1$area)
	# typing errors in the production of a parcel
	i <- which(d1$crop == "rice" & d1$production / d1$field_size > 15000 & d1$single & d1$h_production / d1$h_area < 15000)
	d1$production[i] <- d1$h_production[i]
	d1$field_size[i] <- d1$h_area[i]

	# crops that are not in the list of parcels
	d2 <- h[!(h$hid %in% m$hid), ]
	d2$field_size <- d2$h_area
	d2$production <- d2$h_production

	d <- carobiner::bindr(d1, d2)
	d <- merge(d, hh, by="hhid", all.x=TRUE)
	d$yield <- d$production / d$field_size

	## dates. Only the month is used, because the second number can be a day, a week or a ten-day period
	year <- c(late=2004, early=2005, middle=2005)[d$season]
	months <- c("11\u521d"="11", "4\u30015"="4", "5-5"="5", "10-11"="10", "2005-4"="4", "2005-6"="6", "2005-10"="10", "2004-10"="10", "\u5168\u5e74"=NA)
	for (v in c("planting", "harvest")) {
		x <- ifelse(d[[v]] %in% names(months), months[d[[v]]], d[[v]])
		x <- as.numeric(x)
		serial <- as.integer(substr(carobiner::parse_dates(ifelse(x > 30000, x, NA)), 6, 7))
		d[[v]] <- ifelse(x > 30000, serial, floor(x))
	}
	# planting and harvest months that cannot be right for the season
	first <- c(late=6, early=9, middle=2)[d$season]
	last <- c(late=9, early=16, middle=8)[d$season]
	pm <- ifelse(d$season == "early" & d$planting < 9, d$planting + 12, d$planting)
	d$planting[pm < first | pm > last] <- NA
	first <- c(late=8, early=3, middle=6)[d$season]
	last <- c(late=12, early=8, middle=11)[d$season]
	d$harvest[d$harvest < first | d$harvest > last] <- NA
	pyear <- ifelse(d$season == "early" & d$planting %in% 9:12, year - 1, year)
	d$planting_date <- ifelse(is.na(d$planting), as.character(year), sprintf("%d-%02d", as.integer(pyear), as.integer(d$planting)))
	d$harvest_date <- ifelse(is.na(d$harvest), as.character(year), sprintf("%d-%02d", as.integer(year), as.integer(d$harvest)))
	i <- d$season == "early" & is.na(d$planting)
	d$planting_date[i] <- NA

	## values that cannot be right
	d$yield[d$yield < 100] <- NA
	d$yield[d$crop %in% c("rice", "wheat", "barley") & (d$yield > 15000 | d$yield < 300)] <- NA
	d$yield[d$crop %in% c("wheat", "barley") & d$yield > 10000] <- NA
	d$yield[d$yield > 100000] <- NA
	d$yield_loss[d$yield_loss > 15000] <- NA
	d$crop_price[d$crop_price > 5] <- NA
	d$age[d$age < 16] <- NA
	# number of operations: larger numbers are amounts or costs in the wrong column
	for (v in c("land_prep_times", "weeding_times", "irrigation_number", "fertilizer_times", "biocide_times")) {
		d[[v]][d[[v]] > 20 | d[[v]] %% 1 != 0] <- NA
		d[[v]] <- as.integer(d[[v]])
	}
	# more than 10 person-days per mu for one operation
	for (v in grep("_labour$", names(d), value=TRUE)) d[[v]][d[[v]] > 10 / mu] <- NA
	# more than 300 yuan per mu for one input or operation, or almost nothing
	for (v in c("seed_cost", "land_prep_cost", "herbicide_cost", "irrigation_cost", "fertilizer_cost", "biocide_cost", "planting_cost", "harvest_cost")) {
		d[[v]][d[[v]] > 300 / mu | d[[v]] < 1 / mu] <- NA
	}
	# more than 30 kg of seed or 300 kg of fertilizer per mu
	d$seed_rate[d$seed_rate > 30 / mu] <- NA
	d$fertilizer_amount[d$fertilizer_amount > 300 / mu] <- NA

	# coordinates of the counties or villages
	geo <- data.frame(
		village = c("1", "2", "3", "4"),
		location = c("Fangquan", "Xieleqiao", "Changjiang", "Fuxia"),
		adm1 = c("Zhejiang", "Hunan", "Zhejiang", "Jiangxi"),
		adm2 = c("Hangzhou", "Changsha", "Jiaxing", "Nanchang"),
		adm3 = c("Fuyang", "Ningxiang", "Jiashan", "Nanchang Xi\u00e0n"),
		longitude = c(119.96, 112.3669, 120.93, 115.93),
		latitude = c(30.05, 28.0358, 30.83, 28.53),
		geo_uncertainty = c(15000, 5000, 15000, 10000),
		geo_source = c("Mapcarta", "Wikipedia", "Wikipedia", NA)
	)
	d$village <- sub("_.*", "", d$hhid)
	d <- merge(d, geo, by="village", all.x=TRUE)
	d$geo_from_source <- FALSE

	d$country <- "China"
	d$currency <- "CNY"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_isfresh <- TRUE
	d$survey_year <- 2005L
	d$record_id <- seq_len(nrow(d))
	d$fertilizer_used <- d$fertilizer_amount > 0

	## amount of each type of fertilizer
	long <- rbind(
		data.frame(record_id=d$record_id, fertilizer_type="nitrogen", fertilizer_amount=d$fN),
		data.frame(record_id=d$record_id, fertilizer_type="phosphate", fertilizer_amount=d$fP),
		data.frame(record_id=d$record_id, fertilizer_type="potash", fertilizer_amount=d$fK)
	)
	long <- long[(long$fertilizer_amount > 0 & long$fertilizer_amount <= 300 / mu) %in% TRUE, ]
	ftype <- aggregate(long["fertilizer_type"], long["record_id"], paste, collapse=";")
	d <- merge(d, ftype, by="record_id", all.x=TRUE)
	d$fertilizer_type[d$compound %in% TRUE] <- "NPK"
	d$fertilizer_type[is.na(d$fertilizer_type) & d$fertilizer_used %in% TRUE] <- "unknown"
	d$fertilizer_type[d$fertilizer_used %in% FALSE] <- "none"

	drop <- c("pid", "hid", "label", "village", "area", "production", "single", "same_prod", "h_area", "h_production", "planting", "harvest", "fN", "fP", "fK", "compound")
	d <- d[, setdiff(names(d), drop)]

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
