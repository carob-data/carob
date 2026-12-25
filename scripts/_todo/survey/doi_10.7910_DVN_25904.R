# R script for "carob"
# license: GPL (>=3)
## NEW VARIABLES
# parcel_area: total area of the parcel (ha); field_size is the area planted, and a parcel can have several crops
# land_rent: rent paid for the land, in kind and in cash (currency/ha)
# crop_amount_labour: amount of the crop used as payment for harvesting, threshing and other labour (kg)
# rodenticide_used, rodenticide_times, rodenticide_product, rodenticide_cost: as for the other pesticides
## NEW VALUES
# insecticide_product: endrin
carob_script <- function(path) {
"
Central Luzon Loop Survey (1966-1967)
The objective of the study is to monitor the changes in rice farming in the major rice producing area of the Philippines - the Central Luzon region, which is called as the 'rice bowl of the Philippines.'
"
	issues <- "
	Variety names are as reported, with spelling differences removed.
	Varieties 1, 3, 7, 9, 52, 53, 64 and 72 are reported as numbers; the meaning is not known.
	Fertilizer 'puti' (white) is not known, and household 104, 283 and 618 used products without a name.
	The S in 16-20-0 (about 13%) is not included because the product may not have been ammonium phosphate sulfate.
	Active ingredients of pesticide brands were not checked with product labels.
	Rice yield is of rough rice as harvested; the moisture content was not reported.
"
	notes <- "
	One record per parcel, season and crop; the records are from the Production and Farm Char sheets.
	Seasons are 1 (wet) and 2 (dry). There are no dates; planting_date is the year of the survey.
	Household codes are the same in all surveys of the Central Luzon Loop; this is a panel.
	Municipality is from the place of farm work in the surveys of 2011 and 2015 (same household codes).
	71 of the 95 households are not in these surveys; they have the centroid of the province.
	The province is from the first digit of the household code, checked with the places in 2011 and 2015.
	The use of the harvest (sold, consumed, seed) was not recorded; all of it is 'stored' in the sheet.
	Household size is not included because only the household head was listed.
	Labour is in person-days (persons x days x hours / 8) per parcel and season, over all operations.
	Weeding labour is in person-days per ha.
	Products applied on the same day are counted as one application (for example N_splits).
	Costs are NA if an operation was only done by permanent labour, which is paid with a share of the harvest.
	Harvest cost is for harvesting and threshing labour, including the value of the share paid in kind.
	Equipment cost is for machines used for land preparation, harvesting and threshing, paid in cash or in kind.
	Land rent includes the value of the share of the harvest for the landlord. It is NA if none was reported.
	Irrigation cost is the fee, fuel and pump rental. In the sheet the fee already includes payments in kind.
	P and K are elemental; computed from the amount and the grade of each product, as in the sheet.
	Ammonium sulfate has 24% S; this is not in the sheet.
	N, P and K are NA if a product without a known grade was used, except for foliar products and organic fertilizer.
	Fertilizer and pesticide applications are also in the long table (DAP is days after transplanting or seeding).
	The type of pesticide is as reported, except for brands that are known to be another type.
	Pesticide brands with an unknown active ingredient are 'unknown'.
	18 records (e.g. households 150 and 270) have production but 'no data' for all operations and inputs.
	For these, production was derived from its value and price; the yield was kept.
	Three parcels with a harvest of 0 have yield NA.
	1-12-24-12 (household unknown) was interpreted as 12-24-12.
	Compost was 500 bags on one parcel; the weight is not known.
	NOT PROCESSED
	Crop Care QTY and UNIT: amounts of product, without the concentration of the active ingredient.
	Farm Char YRACQ and PMKTVAL: year of acquisition and market value of the land.
	Fuel and food costs of the operations.
	Household members other than the head.
"
	uri <- "doi:10.7910/DVN/25904"
	group <- "survey"
	ff  <- carobiner::get_data(uri, path, group)
	meta <- carobiner::get_metadata(uri, path, group, major=4, minor=1,
		data_organization = "IRRI",
		publication = "doi:10.1371/journal.pone.0136562",
		project = "Loop Survey",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = NA,
		carob_LLM = "Codex GPT-6;Claude Opus 5.6",
		carob_date = "2026-10-29",
		carob_completion = 85
	)
	f <- ff[basename(ff) == "Central Luzon Loop 1966-67.xlsx"]
	# read as text because of values such as "SB" (seedbed)
	# do not use unique(): identical rows are repeated operations
	na <- c("", "-99", "2 GANTAL")
	r1 <- carobiner::read.excel(f, sheet="HHInfo", skip=2, col_types="text", na=c(na, "no data", "na", "Na"))
	r2 <- carobiner::read.excel(f, sheet="Farm Char", skip=2, col_types="text", na=na)
	r3 <- carobiner::read.excel(f, sheet="Land Prep", skip=2, col_types="text", na=na)
	r4 <- carobiner::read.excel(f, sheet="Crop Estab", skip=2, col_types="text", na=na)
	r5 <- carobiner::read.excel(f, sheet="Crop Care", skip=2, col_types="text", na=na)
	r6 <- carobiner::read.excel(f, sheet="Fertilizer", skip=2, col_types="text", na=na)
	r7 <- carobiner::read.excel(f, sheet="HarvThreshPharvest", skip=2, col_types="text", na=na)
	r8 <- carobiner::read.excel(f, sheet="Production", skip=2, col_types="text", na=na)
	r9 <- carobiner::read.excel(f, sheet="Seeds", skip=2, col_types="text", na=na)
	# households with only production data. All other values are missing, not zero
	r3 <- r3[!(toupper(r3$ACTIVITY) %in% "NO DATA"), ]
	r4 <- r4[!(toupper(r4$ACTIVITY) %in% "NO DATA"), ]
	r5 <- r5[!(toupper(r5$ACTIVTY) %in% "NO DATA"), ]
	r6 <- r6[!(toupper(r6$ACTIVTY) %in% "NO DATA"), ]
	r7 <- r7[!(toupper(r7$ACTIVITY) %in% "NO DATA"), ]
	seasons <- c("1"="wet", "2"="dry")
	keys <- c("hhid", "season", "plot_id")
	# the columns that identify a parcel
	get_keys <- function(r) {
		data.frame(hhid=r$HHCODE, season=unname(seasons[r$SEASON]), plot_id=r$PARNO)
	}
	sum_na <- function(x) if (all(is.na(x))) NA else sum(x, na.rm=TRUE)
	paste_na <- function(x) {
		x <- sort(unique(x[!is.na(x)]))
		if (length(x) == 0) NA else paste(x, collapse=";")
	}
	# aggregate variables (v) by parcel
	agg <- function(x, v, fun, by=keys) {
		stats::aggregate(x[v], x[by], fun)
	}
	# sum by row; no value is zero
	row_sum <- function(r, v) {
		rowSums(sapply(r[v], as.numeric), na.rm=TRUE)
	}
	# cost of an operation. Work by permanent labour is paid with a share of the harvest, the cost is unknown
	get_cost <- function(r, v) {
		x <- row_sum(r, v)
		ifelse(x == 0 & row_sum(r, "PLMAN") > 0, NA, x)
	}
	## household head. There is one record per household, for both seasons
	d1 <- data.frame(
		hhid = r1$HHCODE,
		is_head = r1[["HOUSEHOLD MEMBER"]] %in% "head",
		sex = unname(c(M="male", F="female")[toupper(r1$SEX)]),
		age = as.numeric(r1$AGE),
		civil_status = tolower(r1[["CIVIL STATUS"]]),
		education_years = as.numeric(r1$EDUCATION),
		occupation = tolower(gsub(" +", " ", r1[["PRIMARY OCCUPATION"]]))
	)
	# the head, or the first person listed if there is no head
	d1 <- d1[order(d1$hhid, !d1$is_head), ]
	d1 <- d1[!duplicated(d1$hhid), ]
	d1$is_head <- NULL
	## parcels
	d2 <- data.frame(get_keys(r2),
		field_size = as.numeric(r2$FSIZE),
		use = tolower(r2$VARIETY),
		land_tenure = tolower(r2$TENURE),
		irrigation = r2$IRRTYPE,
		land_rent = row_sum(r2, c("LRENTC", "LRENTKCS")),
		# IREXGRC includes the cash equivalent (IREXGRK_cash) of the fees paid in kind
		irrigation_cost = row_sum(r2, c("IREXGRC", "IRFUECST", "IRPRNFEE"))
	)
	# unknown if all fields are empty
	d2$irrigation_cost[d2$irrigation_cost == 0] <- NA
	
	tenure <- c("owner operator,clt, ao"="owned", leaseholder="leasehold", "pawned-in, mortgaged-in"="mortgaged in", 
			"borrower, bn"="borrowed", "rented-in"="rented in", "permanent labor"="permanent labourer")
	i <- d2$land_tenure %in% names(tenure)
	d2$land_tenure[i] <- tenure[d2$land_tenure[i]]
	d2$land_rent[d2$land_rent == 0 & !(d2$land_tenure %in% "owned")] <- NA
	# "Irrigated" is with water from a gravity irrigation system
	d2$irrigated <- d2$irrigation != "Rainfed"
	d2$irrigation_source <- unname(c(Irrigated="canal")[d2$irrigation])
	d2$irrigation_lifting <- unname(c(Irrigated="gravity", Pump="motorized pump")[d2$irrigation])
	# land of the household by season
	owned <- d2$land_tenure %in% "owned"
	land <- data.frame(d2[c("hhid", "season")], 
		cropland = d2$field_size,
		cropland_owned = ifelse(owned, d2$field_size, 0),
		cropland_rentedin = ifelse(owned | is.na(d2$land_tenure), 0, d2$field_size)
	)
	land <- agg(land, names(land)[-(1:2)], sum_na, by=c("hhid", "season"))
	parcel <- agg(d2, "field_size", sum_na)
	names(parcel)[4] <- "parcel_area"
	d2$crop <- "rice"
	# parts of a parcel with the same crop but a different variety or tenure
	v <- c("use", "land_tenure", "irrigation_source", "irrigation_lifting")
	d2 <- merge(agg(d2, c("field_size", "land_rent", "irrigation_cost"), sum_na, by=c(keys, "crop")), 
			agg(d2, v, paste_na, by=c(keys, "crop")), by=c(keys, "crop")) |>
			merge(agg(d2, "irrigated", any, by=c(keys, "crop")), by=c(keys, "crop"))
	## production
	d8 <- data.frame(get_keys(r8),
		crop = "rice",
		area = as.numeric(r8$FSIZE),
		rice_variety = r8$VARIETY,
		yield = as.numeric(r8$PRODNKG),
		crop_price = as.numeric(r8$PRICE),
		crop_amount_labour = row_sum(r8, c("TSHRQTYKG", "HSHRQTYKG", "PLSHAREKG", "OTHSHRKG")),
		lease = as.numeric(r8$LEASEQTYKG) * as.numeric(r8$PRICE)
	)
	harvest <- c("yield", "crop_price", grep("^crop_amount", names(d8), value=TRUE))
	# no harvest reported
	d8[which(d8$yield == 0), harvest] <- NA
	d <- merge(d2, d8, by=c(keys, "crop"), all=TRUE)
	d$field_size <- ifelse(is.na(d$area), d$field_size, d$area)
	# the land rent is not in Farm Char for some tenants who gave a share of the harvest to the landlord
	i <- which((is.na(d$land_rent) | d$land_rent == 0) & d$lease > 0)
	d$land_rent[i] <- d$lease[i]
	d <- merge(d, parcel, by=keys, all.x=TRUE)

	## varieties
	vars <- c(RAMINADBE3="BE3;Raminad", BENCER="Bencer", BINATO="Binato", BINONDOC="Binondoc", BINONTON="Binonton",
		INANO="Inano", INAPOSTOL="Inapostol", INTAN="Intan", KALIBU="Kalibu", MACAM="Macan", MACAN="Macan",
		MACAPAGAL="Macapagal", MALAGKIT="Malagkit", MILAGROSA="Milagrosa", MILAGROSAMERDEKA="Milagrosa Merdeka",
		PETA="Peta", PETARAMADIA="Peta;Ramadia", PINILAPIL="Pinilapil", RAMADIA="Ramadia", RAMADYA="Ramadia",
		RAMNADYA="Ramadia", RAMINAD="Raminad", RAMINADTJEREMAS="Raminad;Tjeremas", RAMITAN="Ramitan",
		SERUPKETCHEL="Serup Ketchel", SURIGAO="Surigao", SUTAVE="Sutave", TEJAHA="Tejaha", TJEREMAS="Tjeremas",
		TJEREMASPULOT="Tjeremas Pulot", URAY="Uray", WAGWAG="Wagwag")
	d$variety <- ifelse(is.na(d$rice_variety), d$use, d$rice_variety)
	d$variety <- lapply(strsplit(toupper(d$variety), "[,/;&+]"), \(v) {
			v <- gsub("[^A-Z0-9]", "", v)
			i <- v %in% names(vars)
			v[i] <- vars[v[i]]
			paste(sort(unique(v[v != "" & !is.na(v)])), collapse=";")
		}) |> unlist()
	d$variety[d$variety == "" | d$crop != "rice"] <- NA
	d$use <- d$rice_variety <- d$area <- d$lease <- NULL
	## land preparation
	d3 <- data.frame(get_keys(r3),
		land_prep_method = unname(c(PLOWING="ploughing", HARROWING="harrowing", ROTAVATING="rotovating")[toupper(r3$ACTIVITY)]),
		# codes from the manual: 1 animal, 2 hand tractor, 3 big tractor, 4 small tractor, 5 spade, 7 rotavator 
		land_prep_implement = unname(c("1"="animal", "2"="2 wheel tractor", "3"="4 wheel tractor", "4"="4 wheel tractor", 
				"5"="manual", "7"="rotovator")[r3$POWSOURCE]),
		land_prep_cost = get_cost(r3, "WAGE")
	)
	# there are also records for clearing the field, and the cleaning and repair of dikes
	i <- is.na(d3$land_prep_method)
	d3$land_prep_implement[i] <- NA
	d3$land_prep_times <- as.integer(!i)
	d3 <- merge(agg(d3, c("land_prep_method", "land_prep_implement"), paste_na), 
				agg(d3, c("land_prep_times", "land_prep_cost"), sum), by=keys)
	## planting
	# includes the cost of preparing the seedbed, and of moving and replanting the seedlings 
	d4 <- data.frame(get_keys(r4),
		planting_method = unname(c(TRANSPLANTING="transplanting", "DIRECT SEEDING"="direct seeding")[toupper(r4$ACTIVITY)]),
		planting_cost = get_cost(r4, "WAGE")
	)
	d4 <- merge(agg(d4, "planting_method", paste_na), agg(d4, "planting_cost", sum), by=keys)
	# days after transplanting or seeding. Other values are text such as "SB" (seedbed) and "basal" 
	get_dap <- function(x) {
		as.integer(ifelse(grepl("^-?[0-9.]+$", x), x, NA))
	}
	get_timing <- function(x) {
		x <- tolower(ifelse(grepl("^-?[0-9.]+$|^\\?$", x), NA, x))
		ifelse(x %in% "sb", "seedbed", x)
	}
	## crop care
	d5 <- data.frame(get_keys(r5),
		activity = tolower(r5$ACTIVTY),
		brand = tolower(trimws(r5$BRAND)),
		DAP = get_dap(r5[["DBT/DAT"]]),
		timing = get_timing(r5[["DBT/DAT"]]),
		cost = as.numeric(r5$COST),
		app_cost = get_cost(r5, "WAGE"),
		labour = row_sum(r5, c("FAMMAN", "EXCHMAN", "HIREDMAN", "PLMAN"))
	)
	# brands with a known active ingredient, or that are not of the type of product that is in the activity
	brands <- rbind(
		data.frame(brand="thiodan", class="insecticide", ai="endosulfan"),
		data.frame(brand=c("folidol", "meptox"), class="insecticide", ai="methyl parathion"),
		data.frame(brand="endrin", class="insecticide", ai="endrin"),
		data.frame(brand="sevin", class="insecticide", ai="carbaryl"),
		data.frame(brand="diazinon", class="insecticide", ai="diazinon"),
		data.frame(brand="ddt", class="insecticide", ai="DDT"),
		data.frame(brand="epn 300", class="insecticide", ai="epn"),
		data.frame(brand="2,4d", class="herbicide", ai="2,4-D"),
		data.frame(brand="rat poison", class="rodenticide", ai="unknown")
	)
	i <- match(d5$brand, brands$brand)
	d5$product <- ifelse(is.na(i), "unknown", brands$ai[i])
	d5$class <- ifelse(is.na(i), sub(" .*", "", d5$activity), brands$class[i])
	d5$weeding <- grepl("weeding", d5$activity)
	d5agg <- unique(d5[keys])
	types <- c("herbicide", "insecticide", "rodenticide")
	for (cl in types) {
		x <- d5[d5$class %in% cl, ]
		x$used <- TRUE
		# products used on the same day are one application
		x$times <- as.integer(is.na(x$DAP) & is.na(x$timing) | !duplicated(x[c(keys, "DAP", "timing")]))
		a <- merge(agg(x, "used", any), agg(x, "times", sum), by=keys) |> 
				merge(agg(x, "product", \(i) paste_na(unlist(strsplit(i, ";")))), by=keys) |> 
				merge(agg(x, "cost", sum_na), by=keys)
		names(a)[4:7] <- paste0(cl, "_", names(a)[4:7])
		if (cl %in% c("herbicide", "insecticide")) {
			names(x)[names(x) == "app_cost"] <- paste0(cl, "_app_cost")
			a <- merge(a, agg(x, paste0(cl, "_app_cost"), sum), by=keys)
		}
		d5agg <- merge(d5agg, a, by=keys, all.x=TRUE)
		v <- paste0(cl, "_used")
		# parcels with crop care records but no application of this type
		d5agg[[v]][is.na(d5agg[[v]])] <- FALSE
		d5agg[[paste0(cl, "_times")]][!d5agg[[v]]] <- 0L
	}
	weed <- d5[d5$weeding, ]
	# person-days of 0 with work reported is unknown
	weed$weeding_labour <- ifelse(weed$labour == 0, NA, weed$labour)
	weed$weeding_done <- TRUE
	weed$weeding_labour_cost <- weed$app_cost
	weed <- merge(agg(weed, "weeding_done", any), agg(weed, "weeding_labour", sum_na), by=keys) |>
		merge(agg(weed, "weeding_labour_cost", sum), by=keys)
	d5agg <- merge(d5agg, weed, by=keys, all.x=TRUE)
	d5agg$weeding_done[is.na(d5agg$weeding_done)] <- FALSE
	## fertilizer
	d6 <- data.frame(get_keys(r6),
		brand = tolower(trimws(r6$BRAND)),
		DAP = get_dap(r6$DBTDAT),
		timing = get_timing(r6$DBTDAT),
		# the grades (%)
		N = as.numeric(r6$N),
		P = as.numeric(r6$P),
		K = as.numeric(r6$K),
		fertilizer_amount = as.numeric(r6$QTYKG),
		fertilizer_cost = as.numeric(r6$FERCOST)
	)
	d6$fertilizer_app_cost <- get_cost(r6, "WAGE")
	d6agg <- agg(d6, "fertilizer_app_cost", sum)
	d6$fertilizer_app_cost <- NULL
	# products that were not named
	i <- paste(d6$hhid, d6$plot_id, d6$season) %in% c("104 1 wet", "618 1 dry")
	d6$brand[i & is.na(d6$brand) & d6$fertilizer_amount > 0] <- "unknown"
	d6$brand[d6$hhid == "283" & is.na(d6$brand) & d6$DAP %in% 17] <- "unknown"
	d6[d6$brand %in% "1-12-24-12", c("N", "P", "K")] <- list(12, 24, 12)
	# records without a product are additional labour, or "no operation"
	d6 <- d6[!is.na(d6$brand), ]
	ftype <- c("ammonium sulfate"="DAS", urea="urea", "12-12-12"="NPK", "12-24-12"="NPK", "1-12-24-12"="NPK",
		"14-14-14"="NPK", "16-20-0"="NP", puti="unknown", unknown="unknown")
	d6$fertilizer_type <- unname(ftype[d6$brand])
	organic <- c(compost="compost")
	d6$OM_type <- unname(organic[d6$brand])
	# the nutrients in organic and foliar products are not included 
	d6[!is.na(d6$OM_type) | d6$fertilizer_type %in% "foliar", c("N", "P", "K")] <- 0
	d6$N_fertilizer <- d6$fertilizer_amount * d6$N / 100
	d6$P_fertilizer <- d6$fertilizer_amount * d6$P / 229
	d6$K_fertilizer <- d6$fertilizer_amount * d6$K / 120.51
	d6$S_fertilizer <- d6$fertilizer_amount * ifelse(d6$fertilizer_type %in% "DAS", 0.24, 0)
	# unknown product
	d6$S_fertilizer[is.na(d6$N)] <- NA
	# products used on the same day are one application
	i <- which(d6$N > 0)
	d6$N_splits <- ifelse(is.na(d6$N), NA, 0L)
	d6$N_splits[i] <- as.integer(is.na(d6$DAP[i]) & is.na(d6$timing[i]) | !duplicated(d6[i, c(keys, "DAP", "timing")]))
	d6$fertilizer_used <- !is.na(d6$fertilizer_type)
	i <- d6$fertilizer_used
	d6$OM_used <- !i
	d6$OM_amount <- ifelse(i, 0, d6$fertilizer_amount)
	d6$fertilizer_amount[!i] <- 0
	d6[!i, c("N_fertilizer", "P_fertilizer", "K_fertilizer", "S_fertilizer")] <- 0
	nutrients <- c("N_fertilizer", "P_fertilizer", "K_fertilizer", "S_fertilizer")
	v <- c(nutrients, "N_splits", "fertilizer_amount", "OM_amount")
	a <- merge(agg(d6, v, sum), agg(d6, "fertilizer_cost", sum_na), by=keys) |> 
		merge(agg(d6, c("fertilizer_used", "OM_used"), any), by=keys) |> 
		merge(agg(d6, c("fertilizer_type", "OM_type"), paste_na), by=keys)
	d6agg <- merge(d6agg, a, by=keys, all.x=TRUE)
	# no fertilizer was used
	i <- is.na(d6agg$fertilizer_used)
	d6agg[i, c(v, "fertilizer_cost")] <- 0L
	d6agg[i, c("fertilizer_used", "OM_used")] <- FALSE
	## harvest
	# harvesting and threshing, not hauling and drying. WAGECS is the value of the share of the harvest for the workers
	h7 <- r7[toupper(r7$ACTIVITY) %in% c("HARVESTING", "THRESHING", "HARVESTING AND THRESHING COMBINED"), ]
	d7 <- data.frame(get_keys(h7), harvest_cost = get_cost(h7, c("WAGE", "WAGECS")))
	d7 <- agg(d7, "harvest_cost", sum)
	# machines for land preparation, harvesting and threshing. RENTCS is the value of the share for the owner of the machine
	equipment <- rbind(
		data.frame(get_keys(r3), equipment_cost = row_sum(r3, "RENTAL")),
		data.frame(get_keys(h7), equipment_cost = row_sum(h7, c("RENTAL", "RENTCS")))
	)
	d7 <- merge(d7, agg(equipment, "equipment_cost", sum), by=keys, all=TRUE)
	## seed
	d9 <- data.frame(get_keys(r9),
		seed_rate = as.numeric(r9$QTYSEED),
		seed_cost = as.numeric(r9$SEEDVAL)
	)
	# no value
	d9$seed_rate[d9$seed_rate == 0] <- NA
	d9$seed_cost[is.na(d9$seed_rate)] <- NA
	## labour, over all operations
	labour <- lapply(list(r3, r4, r5, r6, r7), \(r) {
		data.frame(get_keys(r),
			plot_labour_hh = row_sum(r, "FAMMAN"),
			plot_labour_exchange = row_sum(r, "EXCHMAN"),
			plot_labour_hired = row_sum(r, c("HIREDMAN", "PLMAN"))
		)
	})
	labour <- do.call(rbind, labour)
	labour <- agg(labour, c("plot_labour_hh", "plot_labour_exchange", "plot_labour_hired"), sum)
	labour$plot_labour <- labour$plot_labour_hh + labour$plot_labour_exchange + labour$plot_labour_hired
	## combine. The operations are for rice only
	mng <- merge(d3, d4, by=keys, all=TRUE) |> merge(d5agg, by=keys, all=TRUE) |> merge(d6agg, by=keys, all=TRUE) |> 
			merge(d7, by=keys, all=TRUE) |> merge(d9, by=keys, all=TRUE) |> merge(labour, by=keys, all=TRUE)
	mng$crop <- "rice"
	d <- merge(d, mng, by=c(keys, "crop"), all.x=TRUE)
	# households with only production data
	d$crop_amount_labour[is.na(d$plot_labour)] <- NA
	# from parcel to ha
	v <- c("yield", "land_rent", "seed_rate", "weeding_labour", "fertilizer_amount", "OM_amount", nutrients, grep("_cost$", names(d), value=TRUE))
	d[v] <- d[v] / d$field_size
	d <- merge(d, land, by=c("hhid", "season"), all.x=TRUE)
	d <- merge(d, d1, by="hhid", all.x=TRUE)
	## dates
	# there are no dates, only the year of the survey
	d$planting_date <- unname(c(wet="1966", dry="1967")[d$season])
	## location
	# the municipality where the farmer worked on the own farm according to the surveys of 2011 and 2015. 
	# The first digit of the household code is for the province 
	d$adm1 <- unname(c("1"="Bulacan", "2"="Nueva Ecija", "3"="Pangasinan", "5"="Tarlac", "6"="Pampanga")[substr(d$hhid, 1, 1)])
	places <- rbind(
		data.frame(hhid=104, adm2="San Rafael", location="San Rafael"),
		data.frame(hhid=c(112, 114:116, 119), adm2="San Miguel", location="San Miguel"),
		data.frame(hhid=205, adm2="Gapan", location="Gapan"),
		data.frame(hhid=c(213, 216), adm2="San Leonardo", location="San Leonardo"),
		data.frame(hhid=234, adm2="Cabanatuan", location="Cabanatuan"),
		data.frame(hhid=239, adm2="Talavera", location="San Miguel"),
		data.frame(hhid=240, adm2="Cabanatuan", location="Cabu"),
		data.frame(hhid=242, adm2="Talavera", location="La Torre"),
		data.frame(hhid=255, adm2="Bongabon", location="Curva"),
		data.frame(hhid=253, adm2="Bongabon", location="Bongabon"),
		data.frame(hhid=262, adm2="San Jose", location="San Jose"),
		data.frame(hhid=267, adm2="Lupao", location="Lupao"),
		data.frame(hhid=303, adm2="Umingan", location="Umingan"),
		data.frame(hhid=309, adm2="Tayug", location="Tayug"),
		data.frame(hhid=313, adm2="Santa Maria", location="Santa Maria"),
		data.frame(hhid=c(325, 326), adm2="Sison", location="Sison"),
		data.frame(hhid=c(618, 619), adm2="Lubao", location="Lubao")
	)
	d <- merge(d, places, by="hhid", all.x=TRUE)
	# centroids and radius (m) of the municipalities, or of the province if the municipality is not known
	geo <- rbind(
		data.frame(adm1="Bulacan", adm2="San Rafael", longitude=120.9768, latitude=14.9834, geo_uncertainty=9686),
		data.frame(adm1="Bulacan", adm2="San Miguel", longitude=121.0024, latitude=15.1816, geo_uncertainty=15385),
		data.frame(adm1="Nueva Ecija", adm2="Gapan", longitude=121.0247, latitude=15.2899, geo_uncertainty=15391),
		data.frame(adm1="Nueva Ecija", adm2="San Leonardo", longitude=120.9409, latitude=15.3417, geo_uncertainty=7733),
		data.frame(adm1="Nueva Ecija", adm2="Cabanatuan", longitude=121.002, latitude=15.5095, geo_uncertainty=14070),
		data.frame(adm1="Nueva Ecija", adm2="Talavera", longitude=120.9441, latitude=15.6133, geo_uncertainty=9810),
		data.frame(adm1="Nueva Ecija", adm2="Bongabon", longitude=121.2259, latitude=15.6542, geo_uncertainty=12754),
		data.frame(adm1="Nueva Ecija", adm2="San Jose", longitude=120.9991, latitude=15.7796, geo_uncertainty=11759),
		data.frame(adm1="Nueva Ecija", adm2="Lupao", longitude=120.9117, latitude=15.8511, geo_uncertainty=8290),
		data.frame(adm1="Pangasinan", adm2="Umingan", longitude=120.7968, latitude=15.8821, geo_uncertainty=17556),
		data.frame(adm1="Pangasinan", adm2="Tayug", longitude=120.7429, latitude=16.015, geo_uncertainty=4553),
		data.frame(adm1="Pangasinan", adm2="Santa Maria", longitude=120.6946, latitude=15.9548, geo_uncertainty=7101),
		data.frame(adm1="Pangasinan", adm2="Sison", longitude=120.5531, latitude=16.167, geo_uncertainty=10566),
		data.frame(adm1="Pampanga", adm2="Lubao", longitude=120.5628, latitude=14.9238, geo_uncertainty=11104),
		data.frame(adm1="Bulacan", adm2=NA, longitude=121.1061, latitude=14.9792, geo_uncertainty=50624),
		data.frame(adm1="Nueva Ecija", adm2=NA, longitude=121.0007, latitude=15.6407, geo_uncertainty=59234),
		data.frame(adm1="Pangasinan", adm2=NA, longitude=120.3368, latitude=15.9939, geo_uncertainty=69572),
		data.frame(adm1="Tarlac", adm2=NA, longitude=120.4652, latitude=15.5106, geo_uncertainty=41504),
		data.frame(adm1="Pampanga", adm2=NA, longitude=120.6663, latitude=15.0322, geo_uncertainty=35413)
	)
	d <- merge(d, geo, by=c("adm1", "adm2"), all.x=TRUE)
	d$geo_source <- "https://github.com/faeldon/philippines-json-maps (PSGC municipality boundaries, 3Q 2026)"
	d$geo_from_source <- FALSE
	d$country <- "Philippines"
	d$trial_id <- paste(d$hhid, d$season, sep="_")
	d$record_id <- as.integer(1:nrow(d))
	d$is_survey <- TRUE
	d$on_farm <- TRUE
	d$yield_part <- ifelse(d$crop %in% "rice", "grain", NA)
	d$yield_isfresh <- ifelse(is.na(d$yield), NA, TRUE)
	d$currency <- "PHP"
	## separate applications
	id <- d[d$crop == "rice", c(keys, "record_id", "field_size")]
	x5 <- d5[d5$class %in% types, c(keys, "DAP", "timing", "class", "product")]
	for (cl in types) {
		x5[[paste0(cl, "_product")]] <- ifelse(x5$class == cl, x5$product, NA)
	}
	x5$class <- x5$product <- NULL
	x6 <- d6[c(keys, "DAP", "timing", "fertilizer_type", nutrients, "fertilizer_amount", "OM_type", "OM_amount")]
	dlong <- merge(carobiner::bindr(x6, x5), id, by=keys)
	v <- c(nutrients, "fertilizer_amount", "OM_amount")
	dlong[v] <- dlong[v] / dlong$field_size
	dlong[c(keys, "field_size")] <- NULL
	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
