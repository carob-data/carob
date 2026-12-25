# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# farm_number: number of the farm, the same in the 1974 and 1976 surveys
# land_rent: rent paid for the land, in kind and in cash (currency/ha)
# crop_amount_consumed: amount of the harvest consumed by the household (kg)
# crop_amount_stored: amount of the harvest that was stored (kg)
# crop_amount_seed: amount of the harvest kept or used as seed (kg)
# crop_amount_labour: amount of the harvest paid to the harvesters and threshers (kg)

## NEW VALUES
# insecticide_product: endrin

carob_script <- function(path) {

"
Preliminary Survey - Anatomy of Peasant Economy

To describe the major socio-economic characteristics of a typical rice village in Southern Luzon through a complete enumeration survey of the village.   This is a benchmark survey for the integrated farm household record-keeping project, titled 'Anatomy of Peasant Economy'.
"

	issues <- "
	The codes of fertilizers and pesticides are in an appendix that is not available; they were read as abbreviations of brands.
	Pesticide codes without a known active ingredient are unknown: ERED, ERAD, GUSA, PARA, PROS and HYDO.
	The dry season is in 1974, but it is not said if this is before or after the wet season.
"

	notes <- "
	1974 survey of all households of Tubuan village; only the parcels with rice are used.
	The survey was repeated in 1976 (doi:10.7910/DVN/26317). Household codes changed; the farm numbers did not.
	The household codes of 1995 and 1996 (doi:10.7910/DVN/26322 and 26323) are like those of 1976.
	The interviews were in November 1974; the dry season is assumed to be the one before that, harvested in 1974.
	Planting and harvest dates are the year of the season.
	1 cavan is 42 kg: seeds are given in cavans and in kg, and the ratio is 42 for all households.
	The costs sheet of the 1976 survey also has 42 kg per cavan.
	Harvests are gross, before the shares of harvesters, threshers and land owners are paid.
	The seed rate is the amount of the harvest that was used as seed; it is the same as the seed in the inputs sheet.
	Inputs, labour and costs are for the wet season, by household; all parcels of a household have the same amount per ha.
	COMP is 14-14-14, T162 is 16-20-0 and SULP is ammonium sulfate; the costs fit with the 1975 prices (doi:10.7910/DVN/26921).
	P and K are from the grades (P2O5 and K2O). Ammonium sulfate has 21% N and 24% S.
	Guano (household 484) is not in the fertilizer amounts, but it is in the fertilizer cost.
	Costs of 0 are missing values if the input was used. The fertilizer cost of household 260 is the cost of seed.
	Harvest cost is the value of the share of harvesters and threshers. It includes weeding if this was paid with the harvest.
	Land rent is the share of the land owner times the price of rice.
	Missing prices for the wet season are from the costs sheet.
	Prices of households 576 and 594 (dry) were in the next column (credit).
	Seed of household 264, parcel 2 (wet) was ten times too high.
	Parcel numbers of households 92 and 125 (dry) were switched, to be the same as in the wet season.
	Data of household 102 were copied to the 1976 survey, where they are not used.
	NOT PROCESSED
	Household 541, without harvest data.
	Family and exchange labour are not in the data. Wages by operation and rents of tractors and animals.
	Amounts of pesticide, because the concentration is not known.
	Rice used to pay credit.
	Assets, land holdings, other income and other household members.
"

	uri <- "doi:10.7910/DVN/26316"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=4, minor=1,
		data_organization = "IRRI",
		publication = NA,
		project = "Anatomy of Peasant Economy",
		design = "complete enumeration of the village",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = NA,
		carob_LLM = "Codex GPT-6;Claude Opus 5.6",
		carob_date = "2026-10-29",
		carob_completion = 70
	)

	f <- ff[basename(ff) == "Tubuan_1974.xls"]
	# read as text, "." is a missing value
	read_sheet <- function(sheet, skip) {
		r <- carobiner::read.excel(f, sheet=sheet, skip=skip, col_types="text", na=".")
		names(r)[1] <- "hhid"
		r[!is.na(r$hhid), ]
	}
	kg_cavan <- 42

	sum_na <- function(x) {
		if (all(is.na(x))) NA else sum(x, na.rm=TRUE)
	}
	paste_na <- function(x) {
		x <- unlist(strsplit(x[!is.na(x)], ";"))
		if (length(x) == 0) NA else paste(sort(unique(x)), collapse=";")
	}

	r1 <- read_sheet("ProdnWS", 4)
	r2 <- read_sheet("ProdnDS", 4)
	r3 <- read_sheet("CRetWS", 5)
	r4 <- read_sheet("CURRWs", 4)
	r5 <- read_sheet("HerbWs", 4)
	r6 <- read_sheet("HiredWs", 4)
	r7 <- read_sheet("PowerWs", 4)
	r8 <- read_sheet("HHINFO", 5)

	# the price is in the next column
	i <- r2$hhid %in% c("576", "594")
	r2$PRICE[i] <- r2$CREDIT[i]
	# ten times too high
	r1$SEEDS[r1$hhid == "264" & r1$PAR == "2"] <- "0.5"
	# numbers of the wet season
	i <- r2$hhid %in% c("92", "125")
	r2$PAR[i] <- unname(c("1"="2", "2"="1")[r2$PAR[i]])
	# the cost of the seed
	i <- r3$hhid == "260"
	r3$SEEDC[i] <- r3$FERTC[i]
	r3$FERTC[i] <- "0"

	## production by parcel
	production <- function(r, season) {
		names(r)[names(r) == "TENURE"] <- "TEN"
		data.frame(
			hhid = r$hhid,
			farm_number = r$FNO,
			season = season,
			field_id = r$PAR,
			field_size = as.numeric(r$AREA),
			tenure = r$TEN,
			yield = as.numeric(r$PRODN) * kg_cavan,
			crop_amount_labour = as.numeric(r$HVTH) * kg_cavan,
			crop_amount_seed = as.numeric(r$SEEDS) * kg_cavan,
			crop_amount_consumed = as.numeric(r$CONSUME) * kg_cavan,
			crop_amount_sold = as.numeric(r$SOLD) * kg_cavan,
			crop_amount_stored = as.numeric(r$STORED) * kg_cavan,
			rent = as.numeric(r$LLORD) * kg_cavan,
			crop_price = as.numeric(r$PRICE) / kg_cavan
		)
	}
	d <- rbind(production(r1, "wet"), production(r2, "dry"))
	d <- d[!is.na(d$yield), ]

	## costs of the household (wet season)
	dh <- data.frame(
		hhid = r3$hhid,
		input_area = as.numeric(r3$AREA),
		price = as.numeric(r3[["PRICE (Cav)"]]) / kg_cavan,
		seed_cost = as.numeric(r3$SEEDC),
		fertilizer_cost = as.numeric(r3$FERTC),
		insecticide_cost = as.numeric(r3$INSTC),
		herbicide_cost = as.numeric(r3$HERBC),
		irrigation_cost = as.numeric(r3$IRRGN),
		land_prep_cost = as.numeric(r3$PLOWC),
		transplanting_cost = as.numeric(r3$TRANSC),
		weeding_cost = as.numeric(r3$WEEDC),
		harvest_cost = as.numeric(r3$GAMA) + as.numeric(r3$THRESH)
	)

	## fertilizer
	grades <- rbind(
		data.frame(FERTKD="UREA", fertilizer_type="urea", N=46, P2O5=0, K2O=0, S=0),
		data.frame(FERTKD="SULP", fertilizer_type="DAS", N=21, P2O5=0, K2O=0, S=24),
		data.frame(FERTKD="COMP", fertilizer_type="NPK", N=14, P2O5=14, K2O=14, S=0),
		data.frame(FERTKD="T162", fertilizer_type="NP", N=16, P2O5=20, K2O=0, S=0)
	)
	x <- merge(r4[c("hhid", "FERTKD", "FERTKG")], grades, by="FERTKD")
	x$fertilizer_amount <- as.numeric(x$FERTKG)
	x$N_fertilizer <- x$fertilizer_amount * x$N / 100
	x$P_fertilizer <- x$fertilizer_amount * x$P2O5 / 2.29 / 100
	x$K_fertilizer <- x$fertilizer_amount * x$K2O / 1.2051 / 100
	x$S_fertilizer <- x$fertilizer_amount * x$S / 100
	v <- c("fertilizer_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer", "S_fertilizer")
	a <- merge(stats::aggregate(x[v], x["hhid"], sum), stats::aggregate(x["fertilizer_type"], x["hhid"], paste_na), by="hhid")
	dh <- merge(dh, a, by="hhid", all.x=TRUE)
	dh$fertilizer_used <- !is.na(dh$fertilizer_type) | (dh$fertilizer_cost > 0)
	dh$fertilizer_type[!dh$fertilizer_used] <- "none"
	dh[!dh$fertilizer_used, v] <- 0
	x <- r4[r4$FERTKD %in% "GUANO", ]
	dh$OM_used <- dh$hhid %in% x$hhid
	dh$OM_type <- ifelse(dh$OM_used, "guano", "none")
	dh$OM_amount <- ifelse(dh$OM_used, as.numeric(x$FERTKG)[match(dh$hhid, x$hhid)], 0)

	## pesticides, by active ingredient
	brands <- rbind(
		data.frame(code="TF-D", class="herbicide", product="2,4-D"),
		data.frame(code="HYDO", class="herbicide", product="unknown"),
		data.frame(code="BROD", class="insecticide", product="chlorpyrifos;fenobucarb"),
		data.frame(code="FURA", class="insecticide", product="carbofuran"),
		data.frame(code="THIO", class="insecticide", product="endosulfan"),
		data.frame(code="ENDR", class="insecticide", product="endrin"),
		data.frame(code="HOPC", class="insecticide", product="fenobucarb"),
		data.frame(code=c("HYTO", "MIPC"), class="insecticide", product="isoprocarb"),
		data.frame(code="GAMA", class="insecticide", product="lindane"),
		data.frame(code="FOLI", class="insecticide", product="methyl parathion"),
		data.frame(code="AZOD", class="insecticide", product="monocrotophos"),
		data.frame(code=c("ERED", "ERAD", "GUSA", "LUID", "PARA", "POSP", "PROS", "SENI", "TUBB"), class="insecticide", product="unknown")
	)
	pest <- rbind(data.frame(hhid=r4$hhid, code=r4$INSTKD), data.frame(hhid=r4$hhid, code=r4$HERBKD), data.frame(hhid=r5$hhid, code=r5$HERBKD))
	pest <- merge(pest, brands, by="code")
	for (cl in c("herbicide", "insecticide")) {
		v <- paste0(cl, c("_product", "_cost", "_used"))
		x <- pest[pest$class == cl, ]
		x <- stats::aggregate(x["product"], x["hhid"], paste_na)
		names(x)[2] <- v[1]
		dh <- merge(dh, x, by="hhid", all.x=TRUE)
		dh[[v[3]]] <- !is.na(dh[[v[1]]]) | (dh[[v[2]]] > 0)
		# a cost, but no product
		dh[[v[1]]][is.na(dh[[v[1]]])] <- ifelse(dh[[v[3]]][is.na(dh[[v[1]]])], "unknown", "none")
	}
	# a cost of 0 for inputs that were used is a missing value
	for (v in c("fertilizer", "insecticide", "herbicide")) {
		i <- dh[[paste0(v, "_used")]] & (dh[[paste0(v, "_cost")]] == 0)
		dh[[paste0(v, "_cost")]][i] <- NA
	}
	dh$seed_cost[dh$seed_cost == 0] <- NA

	## hired labour (days)
	hired <- data.frame(
		hhid = r6$hhid,
		weeding = as.numeric(r6$WEEDH),
		plot_labour_hired = apply(r6[c("PLOWH", "TRANSH", "WEEDH", "HVTHH")], 1, function(x) sum_na(as.numeric(x)))
	)
	dh <- merge(dh, hired, by="hhid", all.x=TRUE)
	dh$hired_labour <- dh$plot_labour_hired > 0
	# hired labour without a payment
	dh$land_prep_cost[dh$land_prep_cost == 0] <- NA
	dh$transplanting_cost[dh$transplanting_cost == 0] <- NA
	dh$harvest_cost[dh$harvest_cost == 0] <- NA
	i <- (dh$weeding_cost == 0) & !is.na(dh$weeding)
	dh$weeding_cost[i] <- NA

	# all tractors have the code of a big tractor, but the rents are for hand tractors
	tractor <- r7$hhid[which(as.numeric(r7$LANDTRAC) > 0)]
	animal <- r7$hhid[r7$CARA %in% "1"]
	x <- rbind(data.frame(hhid=tractor, land_prep_traction="tractor"), data.frame(hhid=animal, land_prep_traction="animal"))
	dh <- merge(dh, stats::aggregate(x["land_prep_traction"], x["hhid"], paste_na), by="hhid", all.x=TRUE)

	## inputs per ha, for all parcels of the household in the wet season
	i <- grepl("_cost$|_amount$|_fertilizer$|^labour$|^weeding_labour$", names(dh))
	dh[i] <- dh[i] / dh$input_area
	dh$season <- "wet"
	d <- merge(d, dh, by=c("hhid", "season"), all.x=TRUE)
	# labour in days for the parcel
	i <- grep("^plot_labour", names(d))
	d[i] <- d[i] * d$field_size / d$input_area

	d$crop_price <- ifelse(is.na(d$crop_price), d$price, d$crop_price)
	d$land_rent <- d$rent * d$crop_price / d$field_size
	d$land_rent[d$tenure %in% "O"] <- 0
	d$seed_rate <- d$crop_amount_seed / d$field_size
	# no seed from the harvest; the source of the seed is not known
	d$seed_rate[which(d$seed_rate == 0)] <- NA
	d$yield <- d$yield / d$field_size

	tenure <- c(L="leasehold", O="owned", S="share tenant", M="mortgaged in")
	d$land_tenure <- unname(tenure[d$tenure])

	## head of the household
	x <- r8[r8$ID %in% "00", ]
	x <- data.frame(
		hhid = x$hhid,
		is_head = TRUE,
		sex = unname(c(Fe="female", Ma="male")[x$SEX]),
		age = as.numeric(x$AGE74),
		education_years = as.numeric(x$YRSCH),
		hh_size = as.integer(table(r8$hhid)[x$hhid])
	)
	d <- merge(d, x, by="hhid", all.x=TRUE)

	d$survey_year <- 1974L
	d$planting_date <- "1974"
	d$harvest_date <- "1974"
	d$country <- "Philippines"
	d$adm1 <- "Laguna"
	d$adm2 <- "Pila"
	d$location <- "Tubuan"
	d$latitude <- 14.2332
	d$longitude <- 121.3483
	d$geo_uncertainty <- 1500
	d$geo_source <- "https://github.com/faeldon/philippines-json-maps"
	d$geo_from_source <- FALSE

	d$crop <- "rice"
	d$yield_part <- "grain"
	d$yield_isfresh <- TRUE
	d$currency <- "PHP"
	d$trial_id <- paste(d$hhid, d$season, sep="_")
	d$record_id <- as.integer(1:nrow(d))
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d[c("input_area", "tenure", "rent", "price", "weeding")] <- NULL

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
