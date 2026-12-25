# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# parcel_area: total area of the parcel (ha); field_size is the area planted with the crop, which can be a part of the parcel
# production_status: production compared with a normal year, according to the farmer
# yield_loss: loss of production reported by the farmer (kg/ha)
# land_prep_labour, planting_labour, irrigation_labour, biocide_labour: labour by operation, family and hired (person-days/ha)

## NEW VALUES
# season: early, middle, late (cropping seasons in the source)
# fertilizer_type: nitrogen, phosphate, potash (type known, product not known)

carob_script <- function(path) {

"
Survey for Assessment of Rural Socio-Economic Conditions in China (1994 - 1995)

To examine and analyze the growth of rice production, economic inefficiency, as well as yield gaps caused by inefficiently using existing resources and technology in China
"

issues <- "
	Changjiang and Fuyang (Fangquan) coordinates are from the county, not the village; the source of the coordinates of Fuxia is not known.
	Fertilizer is only given as nitrogen, phosphate and potash (kg); it is taken as weight of product, so N, P and K are NA.
	The unit of area is not in the coding manual. It is mu (1/15 ha): rice yields are then 5 to 7 t/ha, as expected.
	Seed has no unit in the coding manual; kg was used (about 1 kg/mu for hybrid and 5 to 15 kg/mu for other rice).
	The time of planting seems to be sowing for some households, and transplanting for others.
	Many gardens in Xieleqiao and Fuxia have the same vegetable harvest in all seasons; it may be the harvest of the year.
	Yields of vegetables on gardens of less than 0.1 mu are up to 100 t/ha; areas and harvests are rounded.
	Income per capita is much higher in Changjiang and Fuxia, perhaps because it is for the household; it was not used.
	Middle rice in Fangquan was often not yet harvested at the time of the survey (yield is NA).
"

notes <- "
	Survey of 638 households in four villages; three seasons (late 1994, early 1995 and middle 1995).
	The 2004-05 round is doi:10.7910/DVN/25899; household numbers are the same, but the households cannot be linked (ages do not match).
	One record per parcel, season and crop (sheet LANDU). Yield is production / area.
	Inputs, labour, dates and prices were asked for one crop per household and season, often for one parcel only.
	They are linked by household, season and crop, and by area or production, and are averages if several parcels match.
	Records without field_id are crops in the household sheets that are not in the list of parcels.
	Where only a part of the parcel was planted, field_size is the planted area and parcel_area that of the parcel.
	Only the month of planting and harvest is used; the years in the source are those of data entry.
	fertilizer_amount is the weight of all products; the amounts by type are in the long table.
	land_prep_cost is for hired machines and animals. Labour is in person-days, family and hired.
	Codes 10 (cash crop) and 11 (other) without a crop name were removed, as were seedbeds.
	Impossible yields are NA (cereals > 15 t/ha, vegetables > 100 t/ha), as are zero harvests and typing errors in inputs.
	Crop codes in the early and middle season of Changjiang were corrected with the household sheets (10 parcels).
	Production in the household sheets is only used for crops without a parcel, and to correct impossible yields.
	Irrigation that was paid by the village ('pbv') has no cost.
	NOT PROCESSED: hired labour and wages, by-products, first pesticide application, threshing hours and transport costs.
	NOT PROCESSED: remittances, assets, livestock, marketing, loans, expenditure, income and off-farm work.
"

	uri <- "doi:10.7910/DVN/26631"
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
		carob_completion = 75
	)

	f <- ff[basename(ff) == "CHINA95(060624).xls"]

	# all sheets are read as text, because there is text in columns with numbers
	# "pbv" is paid by the village
	na <- c("", "pbv", "p.b.v.", "nyripe", "page", "missing", "single", "rice", "no", "ans", "No data", "```````````````")
	r1 <- carobiner::read.excel(f, sheet="BASIC", skip=5, col_types="text")
	r2 <- carobiner::read.excel(f, sheet="LANDU", skip=5, col_types="text")
	# the same sheets for the late, early and middle season
	r3 <- lapply(c("AGPRAC1", "AGPRAC2", "AGPRAC3"), \(s) carobiner::read.excel(f, sheet=s, skip=5, col_types="text", na=na))
	r4 <- lapply(c("LABOR1", "LABOR3", "LABOR5"), \(s) carobiner::read.excel(f, sheet=s, skip=5, col_types="text", na=na))
	r5 <- lapply(c("LABOR2", "LABOR4", "LABOR6"), \(s) carobiner::read.excel(f, sheet=s, skip=5, col_types="text", na=na))
	r6 <- lapply(c("PRODL94", "PRODE95", "PRODM95"), \(s) carobiner::read.excel(f, sheet=s, skip=5, col_types="text", na=na))

	# suffix of the variable names by season
	sfx <- c("L94", "E95", "M95")
	season <- c("late", "early", "middle")
	mu <- 1 / 15

	## crop codes and names in the source. Other entries are not an identified crop
	crops <- data.frame(
		label = c("1", "2", "3", "4", "5", "6", "7", "8", "9", "rice", "single", "4 & 9", "4 & 9", "orange", "peach"),
		crop = c("rice", "rice", "rice", "wheat", "barley", "soybean", "sweetpotato", "oilseed", "vegetable", "rice", "rice", "wheat", "vegetable", "orange",
			"peach"),
		variety = c(NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA),
		variety_type = c("japonica", "indica", "hybrid", NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA)
	)
	crops$yield_part <- c(rice="grain", wheat="grain", barley="grain", soybean="seed", oilseed="seed", sweetpotato="roots", peach="fruit", orange="fruit")[crops$crop]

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
	land <- data.frame(hhid = paste(r2$VLAGE, as.integer(r2$HHNO), sep="_"), farmland = as.numeric(r2$PAREA) * mu)
	hh <- merge(hh, aggregate(. ~ hhid, land, sum), by="hhid", all.x=TRUE)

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
		landscape_position = c("1"="lowland flat", "2"="upland flat", "3"="upland sloping", "4"="pond")[r2$TOPOG],
		land_form = c("1"="plain", "2"="hill")[r2$GEOG],
		soil_type = c("1"="red soil", "2"="other")[r2$TSOIL],
		soil_quality = c("1"="good", "2"="average", "3"="poor")[r2$QSOIL],
		irrigated = c("1"=TRUE, "2"=FALSE)[r2$IRIG]
	))
	p <- do.call(rbind, p)
	# notes in the column with the production: name of the crop, not yet harvested ("nyh"), seedbed ("sb")
	i <- p$production %in% c("orange", "peach") & p$label %in% c("10", "11")
	p$label[i] <- p$production[i]
	p$production[p$production %in% c("orange", "peach", "nyh", "nyh.", "sr/nyh", "sb", "M", "M,sb", "made brick", "rice", "single")] <- NA
	# barley, with the code of rice, in the early season of village 3; the household sheet has barley
	p$label[p$village == "3" & p$season == "early" & p$label %in% "2"] <- "5"
	# rice, with codes 4 and 7 in the middle season of village 3; most of these households have rice in the other sheet, and the yields are those of rice
	p$label[p$village == "3" & p$season == "middle" & p$label %in% c("4", "7")] <- "2"
	mixed <- "4 & 9"

	p <- p[!is.na(p$label), ]
	p <- merge(p, crops, by="label")
	p$pid <- seq_len(nrow(p))
	# there is one production for two crops, or two for one area
	i <- p$label %in% mixed
	p$production[i] <- NA
	p$production <- as.numeric(p$production)

	# household 78 of village 4 has the wrong village
	i <- which(r4[[1]]$HHNO == "78" & r4[[1]]$VLAGE == "2")
	r4[[1]]$VLAGE[i[2]] <- "4"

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
			planting_method = b$CE,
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
			biocide_cost = e$VP
		)
		g <- data.frame(
			hhid = paste(g$VLAGE, as.integer(g$HHNO), sep="_"),
			h_production = g$CR,
			crop_price = g$PRIC,
			production_status = c("1"="average or above", "2"="below average")[g$PSTUS],
			loss_reason = g$RLOS,
			yield_loss = g$TLOS
		)
		a <- merge(a, b, by="hhid", all.x=TRUE)
		a <- merge(a, e, by="hhid", all.x=TRUE)
		merge(a, g, by="hhid", all.x=TRUE)
	})
	h <- do.call(rbind, h)

	text <- c("hhid", "season", "label", "planting", "harvest", "planting_method", "production_status", "loss_reason")
	i <- !(names(h) %in% text)
	h[i] <- lapply(h[i], as.numeric)
	h <- merge(h[(h$h_area > 0) %in% TRUE, ], crops, by="label")
	h$hid <- seq_len(nrow(h))
	h$h_area <- h$h_area * mu
	per_ha <- c("land_prep_labour", "tractor", "animal", "seed_rate", "seed_cost", "planting_labour", "herbicide_cost", "weeding_labour",
		"irrigation_labour", "irrigation_cost", "fertilizer_amount", "fN", "fP", "fK", "fertilizer_cost", "biocide_cost", "yield_loss")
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
	h$crop_price[h$crop_price > 10] <- NA
	h$planting_method <- c("1"="direct seeding", "2"="transplanting")[h$planting_method]
	h$stress <- c("1"="drought", "2"="flood", "3"="wind", "4"="disease", "5"="pests", "6"="weeds", "8"="other")[h$loss_reason]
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
	year <- c(late=1994, early=1995, middle=1995)[d$season]
	for (v in c("planting", "harvest")) {
		x <- d[[v]]
		x[x %in% "Jun"] <- "6"
		x[x %in% "Oct"] <- "10"
		x <- as.numeric(x)
		serial <- as.integer(substr(carobiner::parse_dates(ifelse(x > 30000, x, NA)), 6, 7))
		# month and day (e.g. 1102 or 526), or only the month
		d[[v]] <- ifelse(x > 30000, serial, ifelse(x > 100, x %/% 100, x))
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
	for (v in c("seed_cost", "land_prep_cost", "herbicide_cost", "irrigation_cost", "fertilizer_cost", "biocide_cost")) {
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
	d$survey_year <- 1995L
	d$record_id <- seq_len(nrow(d))
	d$fertilizer_used <- d$fertilizer_amount > 0
	# the composition of the fertilizers is not known
	d$N_fertilizer <- d$P_fertilizer <- d$K_fertilizer <- ifelse(d$fertilizer_used, NA, 0)

	## amount of each type of fertilizer
	long <- rbind(
		data.frame(record_id=d$record_id, fertilizer_type="nitrogen", fertilizer_amount=d$fN),
		data.frame(record_id=d$record_id, fertilizer_type="phosphate", fertilizer_amount=d$fP),
		data.frame(record_id=d$record_id, fertilizer_type="potash", fertilizer_amount=d$fK)
	)
	long <- long[(long$fertilizer_amount > 0 & long$fertilizer_amount <= 300 / mu) %in% TRUE, ]
	ftype <- aggregate(long["fertilizer_type"], long["record_id"], paste, collapse=";")
	d <- merge(d, ftype, by="record_id", all.x=TRUE)
	d$fertilizer_type[is.na(d$fertilizer_type) & d$fertilizer_used %in% TRUE] <- "unknown"
	d$fertilizer_type[d$fertilizer_used %in% FALSE] <- "none"

	drop <- c("pid", "hid", "label", "village", "area", "production", "single", "same_prod", "h_area", "h_production", "planting", "harvest", "fN", "fP", "fK")
	d <- d[, setdiff(names(d), drop)]

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
