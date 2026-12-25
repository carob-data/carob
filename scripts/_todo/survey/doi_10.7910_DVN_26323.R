# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# land_rent: rent paid for the land, in kind and in cash (currency/ha)
# crop_amount_labour: amount of the crop used as payment for harvesting, threshing and other labour (kg)

carob_script <- function(path) {

"
Laguna Village Farmer Resurvey

To examine how the influence of various modernizing forces affect the income level of the villagers, and how income distribution among household has changed over time.
"

	issues <- "
	The weight of a cavan is not in the data. The 45 kg of the 1995 survey (doi:10.7910/DVN/26322) was used.
	The kind of the numbers after a month in the harvest dates (day or week) is not known; only the month is used.
	Active ingredients of Philippine pesticide brands were not checked with product labels.
	Porsnail is taken as metaldehyde, as in the data of doi:10.7910/DVN/26228 (IRRI); not confirmed with a product label.
	The tenure codes are not in the codebook. Codes that start with SBE are not used.
	The source of the coordinates is not known; they are 0.4 km from the centroid of Pila municipality.
"

	notes <- "
	1996 survey of the farm households of Tubuan village, for the 1995 wet season and the 1996 dry season.
	Many households are also in the 1995 survey (doi:10.7910/DVN/26322), with the same code, for earlier seasons.
	One record per household, season and parcel; the sheets have no parcel numbers.
	Harvests are gross, before the shares of harvesters, threshers and land owners are paid.
	Seed amounts are cavans of 45 kg.
	Fertilizer is in bags of 50 kg: the prices per bag are those per 50 kg in the 1995 Laguna Loop survey (doi:10.7910/DVN/26327).
	P and K are from the grades (P2O5 and K2O). Ammonium sulfate has 21% N and 24% S.
	N, P, K and S do not include manure (amount in an unknown unit).
	Parcels with a list of inputs without fertilizer or pesticide did not get any.
	Parcels were matched with the inputs by area. Some inputs were reported for two or three parcels together.
	Land rent is the amount of rice that was paid times the price that the household got for its rice.
	Planting date is the year of the season.
	MRG is a liquid fertilizer without a known composition.
	Yields of 210 and 300 kg/ha of household 287 are after a typhoon.
	Irrigated is FALSE if all water was rain. In the dry season it is NA, because rain and creek are one source.
	The source of the water of pumps is not known.
	Seed of households 455, 456 and 486 (dry) is from the inputs sheet.
	NOT PROCESSED
	Share of the water from each source (%).
	Hours of labour, and use of tractors, animals, threshers and pumps, by operation.
	Fuel and irrigation fees (only for some parcels); amounts of pesticide (unit not known).
	Assets, land holdings, credit, cost sharing, occupations and other household members.
"

	uri <- "doi:10.7910/DVN/26323"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "IRRI",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = NA,
		carob_LLM = "Codex GPT-6;Claude Opus 5.6",
		carob_date = "2026-10-29",
		carob_completion = 70
	)

	f <- ff[basename(ff) == "LVFResurvey1.xls"]
	r1 <- carobiner::read.excel(f, sheet="ProdnWS", skip=10, col_types="text")
	r2 <- carobiner::read.excel(f, sheet="ProdDS", skip=9, col_types="text")
	r3 <- carobiner::read.excel(f, sheet="CurrentWS", skip=11, col_types="text")
	r4 <- carobiner::read.excel(f, sheet="CurrentDS", skip=10, col_types="text")
	r5 <- carobiner::read.excel(f, sheet="OutletWS", skip=9, col_types="text")
	r6 <- carobiner::read.excel(f, sheet="OutletDS", skip=9, col_types="text")
	# the column names are in three rows
	r7 <- carobiner::read.excel(f, sheet="HMember", skip=8, col_names=FALSE, col_types="text")
	names(r7)[c(3, 11:14)] <- c("HHCODE", "RELATION", "SEX", "AGE", "EDUC")

	# text in numeric columns
	num <- function(x) as.numeric(ifelse(x %in% c("?", "na", "Bought"), NA, x))
	kg_cavan <- 45

	# the harvest date is a month and a week, or a month and a number that can be a day or a week
	get_month <- function(x) {
		months <- paste(tolower(month.abb), collapse="|")
		x <- tolower(x)
		x <- ifelse(grepl(months, x), sub(paste0("^.*?(", months, ").*"), "\\1", x, perl=TRUE), NA)
		match(x, tolower(month.abb))
	}

	## production by parcel
	production <- function(r, season) {
		names(r) <- sub("(WS|DS|D)$", "", names(r))
		r <- r[grepl("^[0-9.]+$", r$PRODN), ]
		data.frame(
			hhid = r$HHCODE,
			season = season,
			field_size = round(as.numeric(r$AREA), 4),
			tenure = r$TENR,
			yield = as.numeric(r$PRODN) * kg_cavan,
			seed = num(r$SEEDS) * kg_cavan,
			rent = num(r$RENT) * kg_cavan,
			name = tolower(gsub("[ -]", "", r$VAR)),
			month = get_month(r$HVDATE),
			# harvesting and threshing
			crop_amount_labour = (num(r$HVSHR) + num(r$THRSHR)) * kg_cavan,
			damage = tolower(r$CROPDM),
			canal = num(r$IRGNIA),
			pump = num(r$IRGPUMP),
			rain = num(r$IRGRAIN)
		)
	}
	d <- rbind(production(r1, "wet"), production(r2, "dry"))
	d$seed[d$hhid == "455" & d$season == "dry"] <- 0.5 * kg_cavan
	d$seed[d$hhid == "456" & d$season == "dry"] <- 25
	d$seed[d$hhid == "486" & d$season == "dry"] <- 0.67 * kg_cavan
	d$seed_rate <- d$seed / d$field_size
	d$yield <- d$yield / d$field_size

	d$irrigated <- !is.na(d$canal) | !is.na(d$pump)
	d$irrigated[!d$irrigated & (d$season == "dry" | is.na(d$rain))] <- NA
	d$irrigation_source <- ifelse(is.na(d$canal), ifelse(d$irrigated %in% FALSE, "none", NA), "canal")
	d$irrigation_lifting <- ifelse(is.na(d$pump), NA, "motorized pump")

	stress <- rbind(
		data.frame(damage=c("typhoon", "typhoon rosing"), stress="wind"),
		data.frame(damage="typhoon & rats", stress="rodents;wind"),
		data.frame(damage=c("eaten by rats", "rat damage"), stress="rodents"),
		data.frame(damage=c("rat damage & golden snail", "rat & army worm"), stress="pests;rodents"),
		data.frame(damage="rats & drought", stress="drought;rodents"),
		data.frame(damage="flooded", stress="flood"),
		data.frame(damage=c("drought", "insufficient water", "lack of water", "water shortage"), stress="drought"),
		data.frame(damage=c("golden snail", "golden snails", "golden snail damage", "snail damage", "white heads", "army worms",
				"army worms & stem borer", "stem borer late stage", "insect damage"), stress="pests")
	)
	d$stress <- stress$stress[match(d$damage, stress$damage)]

	tenure <- c(L="leasehold", O="owned", S="share tenant", CLT="certificate of land transfer", M="mortgaged in")
	d$land_tenure <- unname(tenure[d$tenure])

	# standardized names. There was no "PSB Rc74" yet; the household had IR74 in the season before
	varieties <- rbind(
		data.frame(name=c("rc10", "c10"), variety="PSB Rc10"),
		data.frame(name=c("rc14", "c14"), variety="PSB Rc14"),
		data.frame(name=c("rc1412", "rc1214"), variety="PSB Rc12;PSB Rc14"),
		data.frame(name="rc18", variety="PSB Rc18"),
		data.frame(name=c("rc20", "c20"), variety="PSB Rc20"),
		data.frame(name="c4", variety="C4"),
		data.frame(name="ir64", variety="IR64"),
		data.frame(name=c("ir74", "rc74"), variety="IR74"),
		data.frame(name="burdagol", variety="Burdagol"),
		data.frame(name="rc14,burdogol", variety="Burdagol;PSB Rc14"),
		data.frame(name="sinandomeng", variety="Sinandomeng")
	)
	d$variety <- varieties$variety[match(d$name, varieties$name)]

	# the harvest of the wet season can be in January of the next year
	years <- c(wet=1995, dry=1996)
	d$harvest_date <- ifelse(is.na(d$month), NA, sprintf("%d-%02d", years[d$season] + (d$season == "wet" & d$month < 6), d$month))
	d$planting_date <- as.character(years[d$season])

	## price of rice. Mean of the sales of the household in the season
	sales <- function(r, season) {
		names(r) <- sub("[WD]S?$", "", toupper(names(r)))
		data.frame(hhid=r$HHCODE, season=season, sold=as.numeric(r$QTYSOLD), price=as.numeric(r$PRICE))
	}
	ds <- na.omit(rbind(sales(r5, "wet"), sales(r6, "dry")))
	ds$value <- ds$sold * ds$price
	ds <- stats::aggregate(ds[c("sold", "value")], ds[c("hhid", "season")], sum)
	ds$crop_price <- ds$value / ds$sold / kg_cavan
	d <- merge(d, ds[c("hhid", "season", "crop_price")], by=c("hhid", "season"), all.x=TRUE)
	d$land_rent <- d$rent * d$crop_price / d$field_size

	## inputs. The area is only on the first record of a parcel
	inputs <- function(r, season) {
		names(r) <- sub("(W|D)$", "", names(r))
		first <- grepl("^[0-9.]+$", r$AREA)
		x <- data.frame(
			hhid = r$HHCODE,
			season = season,
			parcel = cumsum(first),
			input = tolower(r$INPUT),
			brand = tolower(trimws(r$KIND)),
			quantity = r$QTY,
			cost = rowSums(cbind(num(r$COSTK), num(r$COSTC)), na.rm=TRUE)
		)
		# "?" or no value
		x$cost[is.na(num(r$COSTK)) & is.na(num(r$COSTC))] <- NA
		x$input_area <- round(as.numeric(r$AREA[first]), 4)[x$parcel]
		# households without a crop in this season
		x[!is.na(x$input), ]
	}
	di <- rbind(inputs(r3, "wet"), inputs(r4, "dry"))
	keys <- c("hhid", "season", "input_area")

	# parcels for which the inputs were reported together
	together <- rbind(
		data.frame(hhid="91", season="wet", field_size=1.75, input_area=3.5),
		data.frame(hhid="91", season="dry", field_size=1.75, input_area=3.5),
		data.frame(hhid="516", season="wet", field_size=c(2.7, 1.3), input_area=4),
		data.frame(hhid="516", season="dry", field_size=c(2.7, 1.3), input_area=4)
	)
	d <- merge(d, together, by=c("hhid", "season", "field_size"), all.x=TRUE)
	d$input_area <- ifelse(is.na(d$input_area), d$field_size, d$input_area)

	# inputs of parcels with the same area are averaged
	area <- unique(di[c(keys, "parcel")])
	area <- stats::aggregate(list(area=area$input_area), area[keys], sum)
	di <- merge(di, area, by=keys)
	di$cost <- di$cost / di$area
	paste_na <- function(x) {
		x <- unlist(strsplit(x[!is.na(x)], ";"))
		if (length(x) == 0) NA else paste(sort(unique(x)), collapse=";")
	}

	## seed
	x <- di[grepl("^seed", di$input) & !is.na(di$cost), ]
	area <- merge(area, stats::aggregate(x["cost"], x[keys], sum), by=keys, all.x=TRUE)
	names(area)[names(area) == "cost"] <- "seed_cost"

	## fertilizer. Manure is not included in the amounts of fertilizer
	fert <- di[grepl("^fert", di$input), ]
	grades <- rbind(
		data.frame(brand="urea", fertilizer_type="urea", N=46, P2O5=0, K2O=0, S=0),
		data.frame(brand=c("14-14-14", "complete"), fertilizer_type="NPK", N=14, P2O5=14, K2O=14, S=0),
		data.frame(brand="21-0-0", fertilizer_type="DAS", N=21, P2O5=0, K2O=0, S=24),
		data.frame(brand="mrg", fertilizer_type="foliar", N=0, P2O5=0, K2O=0, S=0)
	)
	manure <- c("chicken manure"="poultry manure", "chiken manure"="poultry manure", "pig manure"="animal dung")
	fert$OM_type <- unname(manure[fert$brand])
	x <- merge(fert, grades, by="brand")
	# liquid fertilizer, amount in an unknown unit
	x$quantity[x$fertilizer_type == "foliar"] <- "0"
	# number of bags of 50 kg
	x$fertilizer_amount <- as.numeric(x$quantity) * 50 / x$area
	x$N_fertilizer <- x$fertilizer_amount * x$N / 100
	x$P_fertilizer <- x$fertilizer_amount * x$P2O5 / 2.29 / 100
	x$K_fertilizer <- x$fertilizer_amount * x$K2O / 1.2051 / 100
	x$S_fertilizer <- x$fertilizer_amount * x$S / 100
	v <- c("fertilizer_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer", "S_fertilizer")
	a <- merge(stats::aggregate(x[v], x[keys], sum), stats::aggregate(x["fertilizer_type"], x[keys], paste_na), by=keys)
	a <- merge(a, stats::aggregate(x["cost"], x[keys], sum), by=keys)
	names(a)[names(a) == "cost"] <- "fertilizer_cost"
	area <- merge(area, a, by=keys, all.x=TRUE)
	# parcels with a list of inputs that does not have fertilizer
	i <- is.na(area$fertilizer_type)
	area[i, c(v, "fertilizer_cost")] <- 0
	area$fertilizer_type[i] <- "none"
	area$fertilizer_used <- !i
	x <- fert[!is.na(fert$OM_type), ]
	area <- merge(area, stats::aggregate(x["OM_type"], x[keys], paste_na), by=keys, all.x=TRUE)
	area$OM_used <- !is.na(area$OM_type)
	area$OM_type[!area$OM_used] <- "none"

	## pesticides, by active ingredient. Rodenticides are not used
	brands <- rbind(
		data.frame(brand="machete", class="herbicide", product="butachlor"),
		data.frame(brand="2-4d", class="herbicide", product="2,4-D"),
		data.frame(brand="brodan", class="insecticide", product="chlorpyrifos;fenobucarb"),
		data.frame(brand="lorsban", class="insecticide", product="chlorpyrifos"),
		data.frame(brand="cymbush", class="insecticide", product="cypermethrin"),
		data.frame(brand="azocord", class="insecticide", product="cypermethrin;monocrotophos"),
		data.frame(brand="azodrin", class="insecticide", product="monocrotophos"),
		data.frame(brand="trebon", class="insecticide", product="etofenprox"),
		data.frame(brand="karate", class="insecticide", product="lambda-cyhalothrin"),
		data.frame(brand="furadan", class="insecticide", product="carbofuran"),
		data.frame(brand="thiodan", class="insecticide", product="endosulfan"),
		data.frame(brand="parapest", class="insecticide", product="methyl parathion"),
		data.frame(brand="bayluscide", class="molluscicide", product="niclosamide"),
		data.frame(brand="porsnail", class="molluscicide", product="metaldehyde"),
		data.frame(brand="racumin", class="rodenticide", product=NA)
	)
	pest <- di[grepl("^(herb|insec|incec|pest)", di$input), ]
	pest <- merge(pest, brands, by="brand", all.x=TRUE)
	# without a brand
	pest$product[is.na(pest$class)] <- "unknown"
	pest$class[is.na(pest$class)] <- "insecticide"
	for (cl in c("herbicide", "insecticide", "molluscicide")) {
		x <- pest[pest$class == cl, ]
		a <- merge(stats::aggregate(x["product"], x[keys], paste_na), stats::aggregate(x["cost"], x[keys], sum), by=keys)
		names(a)[4:5] <- paste0(cl, c("_product", "_cost"))
		area <- merge(area, a, by=keys, all.x=TRUE)
		used <- !is.na(area[[paste0(cl, "_product")]])
		area[[paste0(cl, "_used")]] <- used
		area[[paste0(cl, "_product")]][!used] <- "none"
		area[[paste0(cl, "_cost")]][!used] <- 0
	}
	area$area <- NULL
	d <- merge(d, area, by=keys, all.x=TRUE)

	## household
	dh <- r7[r7$RELATION %in% "H", ]
	dh <- data.frame(
		hhid = dh$HHCODE,
		is_head = TRUE,
		sex = unname(c(F="female", M="male")[dh$SEX]),
		age = as.numeric(dh$AGE),
		education_years = as.numeric(dh$EDUC),
		hh_size = as.integer(table(r7$HHCODE)[dh$HHCODE])
	)
	d <- merge(d, dh, by="hhid", all.x=TRUE)

	d$survey_year <- 1996L
	d$country <- "Philippines"
	d$adm1 <- "Laguna"
	d$adm2 <- "Pila"
	d$location <- "Tubuan"
	d$latitude <- 14.233
	d$longitude <- 121.367
	d$geo_from_source <- FALSE

	d$crop <- "rice"
	d$yield_part <- "grain"
	d$yield_isfresh <- TRUE
	d$currency <- "PHP"
	d$trial_id <- paste(d$hhid, d$season, sep="_")
	d$record_id <- as.integer(1:nrow(d))
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d[c("input_area", "tenure", "seed", "rent", "name", "month", "damage", "canal", "pump", "rain")] <- NULL

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
