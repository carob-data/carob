# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# flood_depth: depth of flooding of the parcel at the height of the monsoon season (class)
# planting_month: month of planting (1-12); the year is not known
# planting_week: week of the month in which the crop was planted
# harvest_month: month of harvest (1-12); the year is not known
# harvest_week: week of the month in which the crop was harvested

## NEW VALUES
# crop: thatch grass

carob_script <- function(path) {

"
Survey for assessing changes in agriculture and livelihood in Ayeyarwardy division, Myanmar  (1996)

To assess the impact of adoption of new rice-based technologies on income and employment of rural households under varying agro-ecosystems.
"

issues <- "
	The townships of the four villages are not given, so all records have the same approximate location.
	It is not clear if the wet season crop is that of 1996 or of the year before; there is no planting_date.
	METHOD code 4 (7 records), the variety codes of other crops, and the parcel TYPE are not documented.
	Pulses with variety codes above 5 are not cowpea, but their species is not known (crop is 'pulse').
"

notes <- "
	Survey of the same four villages as in 2004 (doi:10.7910/DVN/26286). The household codes are the same in part, but the ages show that they are not the same households.
	One record for each parcel, season and crop. Parcels without a crop in a season are not included.
	The harvest is labelled as baskets per acre, but it is the total for the parcel. The totals in the household file show this.
	Season 'late wet' is the second monsoon crop.
	Pulses are cowpea (variety codes 1 to 5), oilseeds are groundnut and spices are chili pepper, as the areas in the household file show.
	Weight of a basket: paddy 20.9, pulses 32.7, groundnut in shell 11.4 kg; also sesame 24.5, sunflower 14.5 (JICA report 12145066).
	Yield is NA for maize, chili pepper, jute, vegetables, fruits and other crops, as the unit is not known or not a basket.
	Yield is NA if the harvest was 0, for rice below 100 or above 14000 kg/ha, and for other crops below 50 kg/ha.
	Inputs, costs and labour were recorded for one rice parcel per season. They are linked to the parcel with that area, variety and harvest.
	If the area is that of all rice parcels of the household together, the rates per ha are used for each of them.
	A bag of fertilizer is 50 kg; this gives the urea rates in the household file.
	Labour is all family and hired labour in person-days, without animals and machines. It is NA above 500 days per ha.
	Own and bought seed are the same number for some farmers; this is taken as one amount. Seed rate is NA above 400 kg/ha.
	harvest_cost includes payments in kind. equipment_cost has tractors, threshers, transplanters and sprayers.
	Costs are NA if they come from amounts that are impossible for the area.
	variety_type is the type that the farmers gave to the variety in the cost data.
	NOT PROCESSED: farmyard manure in carts (weight unknown), straw, land tax, wages, winnowing and drying machines, transport.
	NOT PROCESSED: household members, assets, loans, sources of income, and perception of economic change.
"

	uri <- "doi:10.7910/DVN/26287"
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

	f1 <- ff[basename(ff) == "Parcel96.xls"]
	f2 <- ff[basename(ff) == "Cost&Return96.xls"]
	f3 <- ff[basename(ff) == "HHData96.xls"]

	r1 <- carobiner::read.excel(f1)
	r2 <- carobiner::read.excel(f2)
	r3 <- carobiner::read.excel(f3)

	acre <- 0.4046863
	bag <- 50

	# code lists are from the documentation file
	varieties <- c("Manawhari", "Ngasein", "Ngaungote", "Shwewartun", "Taungti", "IR13240", "Beyar Kalama", "Thi Htut Yin", "Ayarmin", "IR747",
		"Yenet 1", "Sitpwa", "Manawthukha", "Shwetasote", "Yar Kyaw", "Shwe Thwe Yin", "Kyaw Kalora", "Ma Gyan Daw", "IR42", "Mayin",
		"Pyi Lone Chantha", "Hmawbi 2", "Hmawbi 1", "Thone Hla Phyu", "Phokawgyi", "Taung Deep", "Ma Gyan Daw", "Shwe Thwe Tun", "Yezin 1", "2SC/CSC",
		"Sinakari", "Taung Pyan", "Sin 3", "Pawsannmwe", NA, "Zi Yar", "Hybrid", "Panwarlay", "SP 121", "Soke Phwa",
		"Hmawbi San", "Hmawbi Kyi", "Yadanar Aung", "Yenet 5", "Pawsan Yin", "Ohn Noe San", "Maung Nyo", "Sticky rice", "Ta Yoke Kyi", "Kyaw Zaya",
		"Htaut Khan", "Zeya", "Kyauk Kyi", "Soke Phwa", "Baekyar")
	reasons <- c("drought", "insects", "diseases", "rats", "weeds", "low input", "flooding", "insufficient water during harvest", "birds", "lack of experience",
		"late sowing", "poor soil fertility", "unpredictable rain", "cold weather", "bad seedlings", "shading by trees", "animal pests", "sloping land", "insects;diseases", "late sowing;poor soil fertility",
		"insufficient water during harvest;insects", "weeds;lack of experience", "insufficient water during harvest;poor soil fertility", "poor soil fertility;sloping land")

	## parcels
	seasons <- c("wet", "late wet", "dry")
	d1 <- lapply(1:3, \(i) data.frame(
		hhid = r1$HHNO,
		field_id = ifelse(r1$PID == ".", NA, r1$PID),
		season = seasons[i],
		crop_code = r1[[paste0("CROP", i)]],
		variety_code = r1[[paste0("VAR", i)]],
		acres = r1[[paste0("ACRE", i)]],
		production = r1[[paste0("HAR", i)]],
		normal = r1[[c("NORMI", "NORM2", "NORM3")[i]]],
		reason = r1[[paste0("WHY", i)]],
		land_tenure = c("owned", "tenant", "rented", "rented-out")[match(r1$TEN, 1:4)],
		field_distance = r1$DPH * 1.609344,
		flood_depth = c("not flooded", "up to 0.3 m", "0.3 to 0.9 m", "more than 0.9 m")[match(r1$DEFL, 1:4)],
		# 4 is 'others'
		soil_texture = c("sandy loam", "clay loam", "clay")[match(r1$STY, 1:3)],
		soil_quality = c("good", "average", "poor", "very poor")[match(r1$SQL, 1:4)],
		irrigated = c(FALSE, TRUE, TRUE)[match(r1$IRR, c(1, 2, 4))],
		irrigation_source = c("none", "canal", "unknown")[match(r1$IRR, c(1, 2, 4))],
		irrigation_lifting = c("motorized pump", NA)[match(r1$IRR, c(2, 4))]
	))
	d1 <- do.call(rbind, d1)
	d1 <- d1[d1$crop_code > 0, ]
	crops <- data.frame(
		crop_code = 1:8,
		crop = c("rice", "maize", "pulse", "groundnut", "vegetable", "chili pepper", "jute", "thatch grass"),
		yield_part = c("grain", "grain", "seed", "pod", NA, "fruit", "stems", NA),
		# kg
		basket = c(20.9, NA, 32.7, 11.4, NA, NA, NA, NA)
	)
	d1 <- merge(d1, crops, by="crop_code")
	d1$crop[d1$crop_code == 3 & d1$variety_code %in% 1:5] <- "cowpea"
	d1$yield <- d1$production * d1$basket / (d1$acres * acre)
	d1$expected_yield <- d1$normal * d1$basket / (d1$acres * acre)
	d1$field_size <- d1$acres * acre
	d1$season_constraint <- reasons[match(d1$reason, 1:24)]
	d1$variety <- ifelse(d1$crop == "rice", varieties[match(d1$variety_code, 1:55)], NA)
	d1$rid <- 1:nrow(d1)

	## costs and inputs of rice
	ha <- r2$SOWNAREA * acre
	labour <- grep("(FAM|HIRE)$", names(r2), value=TRUE)
	labour <- labour[!grepl("^SEED", labour)]
	labour <- setdiff(labour, c("PLOWHIRE", "TRACTHIRE", "NURSHIRE", "CARTHIRE", "CATTHIRE", "NPLOHIRE"))
	d2 <- data.frame(
		hhid = r2$HHNO,
		season = seasons[r2$SEASON],
		variety = varieties[match(r2$VARIETY, 1:55)],
		type_code = r2$Vrty,
		acres = r2$SOWNAREA,
		production = r2$PRODUCE,
		planting_month = as.integer(ifelse(r2$PLANTMO == 0, NA, r2$PLANTMO)),
		planting_week = as.integer(ifelse(r2$PLANTWK == 0, NA, r2$PLANTWK)),
		harvest_month = as.integer(ifelse(r2$HARVMO == 0, NA, r2$HARVMO)),
		harvest_week = as.integer(ifelse(r2$HARVWK == 0, NA, r2$HARVWK)),
		planting_method = c("transplanting", "direct seeding", "transplanting;direct seeding")[match(r2$METHOD, 1:3)],
		land_prep_traction = c("none", "animal", "tractor", "animal;tractor")[1 + (r2$PLOWOWN + r2$PLOWHIRE > 0) + 2 * (r2$TRACTOWN + r2$TRACTHIRE > 0)],
		weeding_times = as.integer(r2$WEEDNO),
		irrigation_number = as.integer(r2$IRRNO),
		fertilizer_times = as.integer(r2$FERTNO),
		N_fertilizer = r2$UREA * bag * 0.46 / ha,
		P_fertilizer = r2$TSP * bag * 0.1923 / ha,
		K_fertilizer = r2$MOP * bag * 0.498 / ha,
		gypsum = r2$GYPSUM * bag / ha,
		fertilizer_amount = (r2$UREA + r2$TSP + r2$MOP + r2$GYPSUM) * bag / ha,
		fertilizer_cost = (r2$UREA * r2$UPRICE + r2$TSP * r2$TSPPRICE + r2$MOP * r2$MOPPRICE + r2$GYPSUM * r2$GYPPRICE) / ha,
		OM_used = r2$FYM > 0,
		OM_type = ifelse(r2$FYM > 0, "farmyard manure", "none"),
		OM_cost = r2$FYM * r2$FYMPRICE / ha,
		pesticide_used = r2$PESTNO > 0 | r2$PESTCOST > 0,
		biocide_times = as.integer(r2$PESTNO),
		pesticide_cost = r2$PESTCOST / ha,
		seed_rate = ifelse(r2$SEEDOWN == r2$SEEDBUY, r2$SEEDOWN, r2$SEEDOWN + r2$SEEDBUY) * 20.9 / ha,
		seed_source = c(NA, "own", "purchased", "own;purchased")[1 + (r2$SEEDOWN > 0) + 2 * (r2$SEEDBUY > 0)],
		labour = rowSums(r2[, labour]) / ha,
		weeding_labour = (r2$WEEDFAM + r2$WEEHIRE) / ha,
		fertilizer_labour = (r2$FERTFAM + r2$FERTHIRE) / ha,
		land_prep_cost = (r2$PLOWHIRE * r2$PLOWRATE + r2$TRACTHIRE * r2$TRACRATE) / ha,
		transplanting_cost = (r2$UPROOT + r2$CARRHIRE * r2$CARRATE + r2$TRANHIRE * r2$TRANRATE + r2$TRACOST) / ha,
		weeding_cost = r2$WEEHIRE * r2$WEWAGE / ha,
		irrigation_cost = (r2$PUMPRENT + r2$DIESEL) / ha,
		harvest_cost = (r2$HARHIRE * r2$HARWAGE + r2$HARAREA * r2$HARRATE + r2$HARAMT * r2$HARPRICE + r2$HARMACH * r2$MACHRATE) / ha,
		equipment_cost = (r2$TRACTHIRE * r2$TRACRATE + r2$TRACOST + r2$SPRAYER + r2$HARMACH * r2$MACHRATE + r2$TRAHOUR * r2$TRARATE + r2$THRESVOL * r2$THRESRATE) / ha,
		crop_price = ifelse(r2$PRICE == 0, NA, r2$PRICE / 20.9),
		currency = "MMK"
	)
	ft <- data.frame(ifelse(r2$UREA > 0, "urea", NA), ifelse(r2$TSP > 0, "TSP", NA), ifelse(r2$MOP > 0, "KCl", NA), ifelse(r2$GYPSUM > 0, "gypsum", NA))
	d2$fertilizer_type <- apply(ft, 1, \(x) paste(x[!is.na(x)], collapse=";"))
	d2$fertilizer_type[d2$fertilizer_type == ""] <- "none"
	# fertilizer was applied, but no amount was given
	i <- d2$fertilizer_type == "none" & r2$FERTNO > 0 & r2$FYM == 0
	d2[i, c("N_fertilizer", "P_fertilizer", "K_fertilizer", "fertilizer_amount", "fertilizer_cost", "fertilizer_type")] <- NA
	i <- d2$fertilizer_type %in% "none"
	d2$fertilizer_times[i] <- 0L
	d2$fertilizer_times[!i & d2$fertilizer_times == 0] <- NA
	d2$fertilizer_used <- d2$fertilizer_type != "none"
	d2$biocide_times[d2$biocide_times == 0 & d2$pesticide_used] <- NA
	# used, but without a cost
	d2$pesticide_cost[d2$pesticide_used & d2$pesticide_cost == 0] <- NA
	d2$OM_cost[d2$OM_used & d2$OM_cost == 0] <- NA
	d2$fertilizer_cost[d2$fertilizer_used %in% TRUE & d2$fertilizer_cost %in% 0] <- NA
	d2$seed_rate[d2$seed_rate == 0 | d2$seed_rate > 400] <- NA
	i <- d2$labour == 0 | d2$labour > 500
	d2[i, c("labour", "weeding_labour", "fertilizer_labour")] <- NA
	# ploughing days or tractor areas that are too large for the parcel
	i <- r2$PLOWHIRE / ha > 100 | r2$TRACTHIRE / r2$SOWNAREA > 5
	d2[i, c("land_prep_cost", "equipment_cost")] <- NA
	d2$transplanting_cost[r2$UPROOT / ha > 10000] <- NA

	# type of each variety, as given most often
	vt <- aggregate(d2["type_code"], d2["variety"], \(x) mean(x == 1))
	vt$variety_type <- ifelse(vt$type_code >= 0.5, "improved", "traditional")
	vt$type_code <- d2$type_code <- NULL
	vt$variety_type[vt$variety == "Hybrid"] <- "hybrid"
	d1 <- merge(d1, vt, by="variety", all.x=TRUE)

	## link the costs to the parcel
	names(d2)[names(d2) %in% c("variety", "acres", "production")] <- c("cost_variety", "cost_acres", "cost_production")
	m <- merge(d1[d1$crop == "rice", c("rid", "hhid", "season", "variety", "acres", "production")], d2, by=c("hhid", "season"))
	total <- aggregate(data.frame(total=m$acres), m[c("hhid", "season")], sum)
	m <- merge(m, total, by=c("hhid", "season"))
	same_area <- abs(m$acres - m$cost_acres) < 0.02
	m$misfit <- 4 * !same_area + 2 * !(m$variety == m$cost_variety) %in% TRUE + !(abs(m$production - m$cost_production) < 2)
	m <- m[order(m$hhid, m$season, m$misfit, abs(m$acres - m$cost_acres), m$rid), ]
	best <- ave(m$misfit, paste(m$hhid, m$season), FUN=min)
	whole <- best >= 4 & abs(m$total - m$cost_acres) < 0.02
	m <- m[whole | !duplicated(m[c("hhid", "season")]), ]
	m <- m[, setdiff(names(m), c("hhid", "season", "variety", "acres", "production", "cost_variety", "cost_acres", "cost_production", "total", "misfit"))]
	d <- merge(d1, m, by="rid", all.x=TRUE)
	# two households with costs but without a parcel
	i <- !(paste(d2$hhid, d2$season) %in% paste(d1$hhid, d1$season)[d1$crop == "rice"])
	x <- d2[i, ]
	x$crop <- "rice"
	x$yield_part <- "grain"
	x$variety <- x$cost_variety
	x$field_size <- x$cost_acres * acre
	x$yield <- x$cost_production * 20.9 / x$field_size
	x$cost_variety <- x$cost_acres <- x$cost_production <- NULL
	x <- merge(x, vt, by="variety", all.x=TRUE)
	d <- carobiner::bindr(d, x)
	# also irrigated according to the costs
	i <- which(d$irrigation_number > 0 & !(d$irrigated %in% TRUE))
	d$irrigated[i] <- TRUE
	d$irrigation_source[i] <- "unknown"
	i <- which(d$variety == "Hybrid")
	d$variety[i] <- NA

	limit <- ifelse(d$crop == "rice", 100, 50)
	d$yield[d$yield < limit | d$yield > 14000] <- NA
	d$expected_yield[d$expected_yield < limit | d$expected_yield > 14000] <- NA
	d$yield_isfresh <- TRUE

	## households
	jobs <- c("cultivation", "agricultural labour", "other agriculture", "business or trade", "cottage industry", "non-agricultural labour", "service", "housewife", "student", "inactive")
	r3$Ownland[r3$Ownland == "."] <- NA
	r3$inchh[r3$inchh == "."] <- NA
	d3 <- data.frame(
		hhid = r3$HHNO,
		location = c("Natpay", "Htonewa", "Tazin Ye Kyaw", "Tuchaung")[r3$Village],
		is_head = TRUE,
		age = ifelse(r3$HAge < 15, NA, r3$HAge),
		sex = c("male", "female")[match(r3$HSex, 1:2)],
		# 0 is also used if there is no information on the head of the household
		education_years = ifelse(r3$HAge < 15, NA, r3$HEdu),
		occupation = jobs[match(r3$HGrFjob, 1:10)],
		hh_size = as.integer(r3$HHSize),
		farmland_owned = as.numeric(r3$Ownland),
		cropland_used = r3$Clvt,
		hh_income = as.numeric(r3$inchh)
	)
	d <- merge(d, d3, by="hhid", all.x=TRUE)
	d$currency <- "MMK"

	d$country <- "Myanmar"
	d$adm1 <- "Ayeyarwady"
	d$longitude <- 94.7321
	d$latitude <- 16.7792
	d$geo_from_source <- FALSE
	d$geo_source <- "LLM memory"
	d$geo_uncertainty <- 130000
	d$survey_year <- 1996L
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	drop <- c("rid", "crop_code", "variety_code", "acres", "production", "normal", "reason", "basket")
	d <- d[, setdiff(names(d), drop)]

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
