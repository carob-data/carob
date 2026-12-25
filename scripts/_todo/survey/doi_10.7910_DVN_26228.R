# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# land_rent: rent paid for the land, in kind (currency/ha)
# crop_amount_consumed: amount of the crop used as food by the household (kg)
# crop_amount_seed: amount of the crop kept for seed (kg)
# crop_amount_stored: amount of the crop that was stored (kg)
# crop_amount_labour: amount of the crop used as payment for harvesting, threshing and other labour (kg)
# rodenticide_used, rodenticide_times, rodenticide_product, rodenticide_cost, rodenticide_app_cost: as for the other pesticides
# molluscicide_amount: amount of active ingredient applied (kg/ha)
# molluscicide_app_cost: cost of molluscicide application per ha (currency/ha)

## NEW VALUES
# fertilizer_type: NK (17-0-17 and 17-0-0)
# herbicide_product: anilofos
# insecticide_product: phenthoate, profenofos
# rodenticide_product: zinc phosphide, coumatetralyl, warfarin, fluoroacetamide, cypermethrin

carob_script <- function(path) {

"
Policy Oriented Research Impact Assessment (PORIA):  Economic Assessment of a Change in Chemical Registration Policy Due to IRRI Research on Pesticide Use and Philippine Farmers' Health

This is a follow-up survey on Rola & Pingali's 1989/90 pesticide health cost study. The survey documented changes in farmers' knowledge about, attitude towards, and practices in pesticide use.
"

	issues <- "
	HANDPICKING.xlsx (wet season) has the same data as HANDPICKING_1.xlsx (dry season); the wet season data are missing.
	Snailkill, Bayonet and Porsnail are metaldehyde in this source; not confirmed with a product label.
	'1081' was interpreted as fluoroacetamide; it could also be 1080 (sodium fluoroacetate).
	Ten applications of Nominee in containers of 1 L have the price of 250 ml, so that herbicide_amount may be four times too high.
	Labour may be counted twice if two fertilizers were applied together, as it is recorded for each product.
	Numbers such as 'C 1' and 'C 9' were interpreted as PSB Rc1 and PSB Rc9.
"

	notes <- "
	Files without a suffix are for the wet season of 2006, files with '_1' for the dry season of 2006-07.
	One record per household and season. All data are for the main parcel, which can differ between the seasons.
	Four households without a rice crop in the dry season are not included.
	Same places as the 1989/90 IRRI pesticide survey. Household codes are not those of the Loop Surveys.
	Yield is the harvest divided by the area. YIELD in the source is wrong for household 3128 in the dry season.
	Crop price only for households that sold rice; other prices in the source are the mean of the location.
	Rent in kind was valued with the price in the source; land_rent is 0 for owners and NA if no payment was recorded.
	Characteristics of the farmer are from the wet season, and missing for the nine households that were replaced.
	Tenure in the wet season is that of the parcel with the same area as the main parcel.
	Municipality is from the barangay, because some were wrong in the dry season file.
	Years that contradict the season were corrected. Planting date is the date of transplanting or of direct seeding.
	Seed rate is NA for two households with an impossible amount (1005 wet, 3107 dry).
	N, P and K were computed from the grade, as the source has errors for 17-0-17, Crop Giant and manure.
	N, P and K are NA if a fertilizer without a known grade was used, except for foliar and organic products.
	Ammonium sulfate has 21% N and 24% S. KCl written as 0-0-70 was used as 0-0-60.
	Fertilizers and pesticides that were used on the seedbed are included (timing is 'seedbed' in the long table).
	Products that were in the table of another type of input were reclassified by brand.
	Pesticide amounts are active ingredient, from the concentration in the source. Liquids have 1 kg per L.
	Pesticide amounts are from the number and size of the containers, as totals in the source are wrong for Hit, Trap and Snailkill.
	Container sizes that contradict the price were corrected for Bayluscide (1018), Almix (1034) and Snailkill (3143), dry season.
	Nominee and 2,4-D were switched for household 1010 in the wet season, as the prices show.
	Unidentified brands are 'unknown'; amounts are then NA.
	DAP is days after transplanting (or after direct seeding), and negative before it.
	Labour is in person-days (persons x days x hours / 8) per parcel and season, over all operations.
	Labour for handpicking of snails is included in the dry season only.
	Costs of labour are NA if there was hired labour without a recorded payment, or if it was paid with a share of the harvest.
	Harvest cost is the payment for harvesting and threshing, including the value of rice.
	Equipment cost is the rent and fuel for land preparation, harvesting and threshing; it can include the operator.
	Coordinates are the centroid of the barangay.
	MISSING
	Grain moisture content.
	NOT PROCESSED
	Amounts of rodenticide: these are doubtful in the source.
	Household members, crops of other parcels, farm assets, loans, other income and training.
	Pest knowledge, pest management and health questions; pests that the pesticides were used against.
	Food for workers; milling; price of inputs; travel to input suppliers.
"

	uri <- "doi:10.7910/DVN/26228"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "IRRI",
		publication = NA,
		project = "Policy Oriented Research Impact Assessment (PORIA)",
		design = "quota sample of 151 rice farm households, randomly selected from lists of the Municipal Agriculturists",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6; Claude Opus 5.6",
		carob_completion = 85
	)

	# read as text because of mixed dates and text in numeric columns
	read <- function(name) carobiner::read.excel(ff[basename(ff) == paste0(name, ".xlsx")], col_types="text")

	keys <- c("hhid", "season")
	clean_text <- function(x) tolower(trimws(gsub(" +", " ", x)))
	# amounts in kind, and unit prices, that are not a number
	num <- function(x) as.numeric(ifelse(grepl("[a-zA-Z/]", x), NA, gsub(",", "", x)))
	num0 <- function(x) ifelse(is.na(num(x)), 0, num(x))
	sum_na <- function(x) if (all(is.na(x))) NA else sum(x, na.rm=TRUE)
	paste_na <- function(x) {
		x <- unlist(strsplit(x[!is.na(x)], ";"))
		if (length(x) == 0) NA else paste(sort(unique(x)), collapse=";")
	}
	# aggregate variables (v) by household and season
	agg <- function(x, v, fun) stats::aggregate(x[v], x[keys], fun)

	# labour (person-days of 8 hours) and its cost. All tables have the same sequence of columns, starting with "first":
	# the number of men, women, days and hours for family and exchange labour, food, the same for hired labour,
	# and the payment in cash and in kind. The wet season has the value of the payment in kind in CASHKIND
	get_labour <- function(r, first) {
		i <- match(first, names(r))
		days <- function(j) (num0(r[[j]]) + num0(r[[j+1]])) * num0(r[[j+2]]) * num0(r[[j+3]]) / 8
		x <- data.frame(plot_labour_hh = days(i), plot_labour_exchange = days(i+4), plot_labour_hired = days(i+9))
		if (!is.null(r$IFAM)) {
			x <- data.frame(plot_labour_hh = num0(r$IFAM), plot_labour_exchange = num0(r$IEXC), plot_labour_hired = num0(r$IHIR)) / 8
		}
		kind <- if (is.null(r$CASHKIND)) r[[i+15]] else r$CASHKIND
		pay <- num0(r[[i+13]]) + num0(kind)
		# not known if there was hired labour but no payment
		x$labour_cost <- ifelse((pay == 0) & (x$plot_labour_hired > 0), NA, pay)
		x
	}

	# dates are in different formats, and some have no year or a wrong year. The year is from the season
	get_date <- function(x, season) {
		x <- tolower(x)
		months <- paste(tolower(month.abb), collapse="|")
		x <- sub("nobember", "november", x)
		named <- grepl(months, x)
		slash <- grepl("^[0-9]+/[0-9]+/", x)
		mon <- day <- rep(NA_integer_, length(x))
		mon[named] <- match(regmatches(x, regexpr(months, x)), tolower(month.abb))
		mon[slash] <- as.integer(sub("/.*", "", x[slash]))
		# the day has one or two digits, and is not the start of a year
		p <- "^[a-z]+ *([0-9]{1,2})([^0-9].*)?$"
		i <- named & grepl(p, x)
		day[i] <- as.integer(sub(p, "\\1", x[i]))
		day[slash] <- as.integer(sub("^[0-9]+/([0-9]+)/.*", "\\1", x[slash]))
		year <- ifelse(season == "dry" & mon < 8, 2007, 2006)
		ifelse(is.na(mon), NA, ifelse(day %in% c(NA, 0), sprintf("%d-%02d", year, mon), sprintf("%d-%02d-%02d", year, mon, day)))
	}

	## production
	r1w <- read("PRODUCTION")
	r1d <- read("PRODUCTION_1")
	# no rice crop in the dry season
	r1d <- r1d[r1d$Area != "0", ]

	kgsack <- num(r1w[["Kg/sack"]])
	d1w <- data.frame(
		hhid = r1w$ID,
		season = "wet",
		field_size = num(r1w$AREA),
		harvest = num(r1w$TotHarvestkg),
		harvest_date = get_date(r1w$HARVMO, "wet"),
		price = num(r1w$PRICE),
		sold = (r1w$SaleYes %in% "1") & !((r1w$WETPRICE %in% c(NA, "0")) & (r1w$DRYPRICE %in% c(NA, "0"))),
		crop_amount_sold = num0(r1w$SALE),
		crop_amount_consumed = num0(r1w$SKHOME) * kgsack,
		crop_amount_seed = num0(r1w$SKSEED) * kgsack,
		crop_amount_stored = num0(r1w$STORESK) * num0(r1w$STOREKGSK),
		crop_amount_labour = (num0(r1w$SKHARV) + num0(r1w$SKTRESH) + num0(r1w$SKLABOR) + num0(r1w$SKOPERATOR)) * kgsack,
		rent = (num0(r1w$SKTENANT) + num0(r1w$SKLESSEE)) * kgsack
	)
	d1d <- data.frame(
		hhid = r1d$ID,
		season = "dry",
		field_size = round(num(r1d$Area), 4),
		harvest = num(r1d$TotHarvestkg),
		harvest_date = get_date(r1d$prodate, "dry"),
		price = num(r1d$PRICE),
		sold = !(is.na(r1d$WetP) & is.na(r1d$DryP)),
		crop_amount_sold = num0(r1d$prodsalekg),
		crop_amount_consumed = num0(r1d$prodhomekg),
		crop_amount_seed = num0(r1d$prodseedkg),
		crop_amount_stored = num0(r1d$storeqty) * num(r1d$prodkg),
		crop_amount_labour = num0(r1d$prodharvkg) + num0(r1d$prodthreskg) + num0(r1d$prodsharkg) + num0(r1d$prodpermkg) + num0(r1d$prodfarmkg) + num0(r1d$prodoperkg),
		rent = num0(r1d$prodtenantkg) + num0(r1d$prodlesseekg)
	)
	d <- rbind(d1w, d1d)
	d$yield <- d$harvest / d$field_size
	d$crop_price <- ifelse(d$sold, d$price, NA)
	d$rent <- d$rent * d$price / d$field_size
	d$price <- d$sold <- d$harvest <- NULL
	area <- d[c(keys, "field_size")]

	## household and location
	r2w <- read("GENERAL INFO")
	r2d <- read("GENERAL INFO_1")
	d2 <- data.frame(
		hhid = r2w$ID,
		age = num(r2w$AGE),
		sex = unname(c(M="male", F="female")[r2w$SEX]),
		hh_size = as.integer(ifelse(r2w$HHSIZE == "0", NA, r2w$HHSIZE)),
		education_years = num(r2w$EDUC),
		farming_experience = num(r2w$YRFARM)
	)
	d <- merge(d, d2, by="hhid", all.x=TRUE)

	location <- rbind(
		data.frame(hhid=r2w$ID, season="wet", location=trimws(r2w$BRGY)),
		data.frame(hhid=r2d$ID, season="dry", location=trimws(r2d$Bgy))
	)
	d <- merge(d, location, by=keys, all.x=TRUE)
	geo <- data.frame(
		location = c("Caalibangbangan", "Lagare", "Niugan", "Sala", "Parian", "Pulong Dayap", "Masapang", "San Benito", "Kabatete", "Kilib", "Kulapi", "Palola"),
		adm1 = rep(c("Nueva Ecija", "Laguna", "Quezon"), c(2, 6, 4)),
		adm2 = rep(c("Cabanatuan", "Cabuyao", "Calamba", "Calauan", "Victoria", "Lucban"), c(2, 2, 1, 1, 2, 4)),
		longitude = c(120.9339, 121.0068, 121.1307, 121.1252, 121.1492, 121.335, 121.3429, 121.3167, 121.5739, 121.5738, 121.5681, 121.5288),
		latitude = c(15.5153, 15.5122, 14.2625, 14.2694, 14.2144, 14.1727, 14.1915, 14.1942, 14.1413, 14.1333, 14.1179, 14.0815),
		geo_uncertainty = c(2346, 1383, 2292, 1851, 1137, 3000, 2303, 2265, 1098, 1871, 1323, 4759)
	)
	d <- merge(d, geo, by="location", all.x=TRUE)
	d$geo_source <- "https://github.com/faeldon/philippines-json-maps (PSGC barangay boundaries, 3Q 2026)"
	d$geo_from_source <- FALSE

	## tenure
	r3w <- read("FARM PARCELS")
	r3d <- read("FARM PARCELS_1")
	d3w <- do.call(rbind, lapply(1:6, \(i) data.frame(
		hhid = r3w$ID,
		season = "wet",
		parcel_size = num0(r3w[[paste0("PAREA", i)]]),
		tenure = r3w[[paste0("PTENURE", i)]]
	)))
	d3w <- d3w[d3w$parcel_size > 0, ]
	# the main parcel is not identified in the wet season
	d3w <- merge(d3w, area, by=keys)
	d3w$main <- abs(d3w$parcel_size - d3w$field_size) < 0.001
	d3d <- data.frame(
		hhid = r3d$ID,
		season = "dry",
		parcel_size = num0(r3d$Parcelarea),
		tenure = r3d$tenure,
		parcel = r3d$Parcelno
	)
	d3d <- merge(d3d, data.frame(hhid=r2d$ID, main_parcel=r2d$Parcel), by="hhid")
	d3d$main <- !is.na(d3d$main_parcel) & (d3d$parcel == d3d$main_parcel)
	v <- c(keys, "parcel_size", "tenure", "main")
	d3 <- rbind(d3w[v], d3d[v])
	tenure <- c("1"="owned", "2"="share tenant", "3"="leasehold", "4"="amortizing owner", "5"="mortgaged in",
		"Owner"="owned", "Share-tenant"="share tenant", "Leasehold"="leasehold", "Amortizing owner"="amortizing owner", "Mortgaged-in\""="mortgaged in")
	d3$land_tenure <- ifelse(d3$main, tenure[d3$tenure], NA)
	d3$farmland <- d3$parcel_size
	d3 <- merge(agg(d3, "farmland", sum), agg(d3, "land_tenure", paste_na), by=keys)
	# parcels with the same area but different tenure
	d3$land_tenure[grepl(";", d3$land_tenure)] <- NA
	d <- merge(d, d3, by=keys, all.x=TRUE)
	d$land_rent <- ifelse(d$land_tenure %in% "owned", 0, ifelse(d$rent > 0, d$rent, NA))
	d$rent <- NULL

	## planting and seed
	r4w <- read("SEED")
	r4d <- read("SEED_1")
	r5w <- read("CROP ESTABLISHMENT")
	r5d <- read("CROP ESTABLISHMENT_1")

	varieties <- rbind(
		data.frame(name=c("angelica", "rc 123 or angelica"), variety="Angelica"),
		data.frame(name=c("angelica 122", "r 122-angelica", "rc 122"), variety="NSIC Rc122"),
		data.frame(name=c("bordagol", "burdagol"), variety="Burdagol"),
		data.frame(name="bordagol/dinorado", variety="Burdagol;Dinorado"),
		data.frame(name="r40 or bordagol", variety="Burdagol;PSB Rc40"),
		data.frame(name=c("11-63", "rc 1163"), variety="11-63"),
		data.frame(name="c 4", variety="C4"),
		data.frame(name="42", variety="IR42"),
		data.frame(name="ir 52", variety="IR52"),
		data.frame(name=c("ir 64", "ir64"), variety="IR64"),
		data.frame(name=c("ir 66", "66"), variety="IR66"),
		data.frame(name="jasmine", variety="Jasmine"),
		data.frame(name="malagkit", variety="Malagkit"),
		data.frame(name=c("hybrid mestiso", "mestizo (hybrid)"), variety="Mestizo"),
		data.frame(name="m6", variety="M6"),
		data.frame(name="m9", variety="M9"),
		data.frame(name=c("112", "rc 112"), variety="NSIC Rc112"),
		data.frame(name="rc 113", variety="NSIC Rc113"),
		data.frame(name=c("128", "rc 128"), variety="NSIC Rc128"),
		data.frame(name=c("rc 130", "c 130", "nc 130", "pg 130", "psb 130"), variety="NSIC Rc130"),
		data.frame(name="nsec 140", variety="NSIC Rc140"),
		data.frame(name=c("144", "rc 144"), variety="NSIC Rc144"),
		data.frame(name=c("146", "rc 146", "nsc146", "146 (pg7)", "pj 7"), variety="NSIC Rc146"),
		data.frame(name="pj 14", variety="PJ14"),
		data.frame(name="pj 25", variety="PJ25"),
		data.frame(name="pj 27", variety="PJ27"),
		data.frame(name="c 1", variety="PSB Rc1"),
		data.frame(name=c("c 2", "rc 2"), variety="PSB Rc2"),
		data.frame(name="c 2, c 9", variety="PSB Rc2;PSB Rc9"),
		data.frame(name=c("c 3", "rc 3"), variety="PSB Rc3"),
		data.frame(name=c("c 9", "rc 9"), variety="PSB Rc9"),
		data.frame(name="c 12", variety="PSB Rc12"),
		data.frame(name="c 13", variety="PSB Rc13"),
		data.frame(name=c("c 14", "rc 14"), variety="PSB Rc14"),
		data.frame(name=c("c 18", "rc 18"), variety="PSB Rc18"),
		data.frame(name="r 20", variety="PSB Rc20"),
		data.frame(name="rc 25", variety="PSB Rc25"),
		data.frame(name="rc 28", variety="PSB Rc28"),
		data.frame(name="rc 32", variety="PSB Rc32"),
		data.frame(name="rc 36", variety="PSB Rc36"),
		data.frame(name=c("rc 52", "52"), variety="PSB Rc52"),
		data.frame(name="rc 74", variety="PSB Rc74"),
		data.frame(name="rc 80", variety="PSB Rc80"),
		data.frame(name=c("sl 8", "hybrid sl8", "hybrid sl8h", "hybrid (sl8)"), variety="SL-8"),
		data.frame(name="tinayabas", variety="Tinayabas")
	)
	# other names ("0", "CAT", "Hybrid", "Hybrid-HL", "don't know") are not a variety
	varnames <- rbind(
		data.frame(hhid=rep(r4w$ID, 4), season="wet", name=clean_text(unlist(r4w[paste0("RICEVAR", 1:4)]))),
		data.frame(hhid=r4d$ID, season="dry", name=clean_text(r4d$Ricevar))
	)
	d4a <- merge(varnames, varieties, by="name") |> agg("variety", paste_na)

	sources <- rbind(
		data.frame(code="1", seed_source="dealer"),
		data.frame(code=c("2", "7, coop"), seed_source="cooperative"),
		data.frame(code="3", seed_source="seed grower"),
		data.frame(code=c("4", "4 DA municipal"), seed_source="government"),
		data.frame(code="5", seed_source="other farmer"),
		data.frame(code="6", seed_source="own"),
		data.frame(code=c("7 exchange to co-farmer", "7, exchange fr co-farmer"), seed_source="exchange with other farmer"),
		data.frame(code="7 landlord", seed_source="landlord"),
		data.frame(code="7, IRRI thru coop", seed_source="research institute")
	)
	d4b <- rbind(
		data.frame(hhid=rep(r4w$ID, 4), season="wet", code=unlist(r4w[paste0("VARSRC", 1:4)])),
		data.frame(hhid=r4d$ID, season="dry", code=r4d$Sources)
	)
	d4b <- merge(d4b, sources, by="code") |> agg("seed_source", paste_na)

	d4c <- rbind(
		# more than one price, or a price per bag, is not used
		data.frame(hhid=r4w$ID, season="wet", seed=num(r4w$VARQ) * num(r4w$VARQa1), price=ifelse(r4w$VARP2 == "0", num(r4w$VARP1), NA)),
		data.frame(hhid=r4d$ID, season="dry", seed=num(r4d$Qtycav) * num(r4d$Qtykgcav), price=num(r4d$Price))
	)
	d4c$seed[d4c$seed == 0] <- NA
	# 25 sacks for 2.6 ha and 100 sacks for 0.8 ha
	d4c$seed[(d4c$hhid == "1005" & d4c$season == "wet") | (d4c$hhid == "3107" & d4c$season == "dry")] <- NA
	d4c$price[d4c$price == 0] <- NA
	# a second line of a household for the same seed
	d4c <- d4c[!(d4c$season == "dry" & is.na(d4c$seed) & (d4c$hhid %in% c("3135", "3155"))), ]
	d4c <- merge(d4c, area, by=keys)
	d4c$seed_rate <- d4c$seed / d4c$field_size
	d4c$seed_cost <- d4c$price * d4c$seed_rate
	d4c <- agg(d4c, c("seed_rate", "seed_cost"), sum)

	# activity 6 is transplanting or sowing. It has a date, and activity 1 has the days between seeding and transplanting
	i <- r5d$Activity %in% "6. transplanting/sowing (indicate dd/mm/yy)"
	d5d <- merge(r2d, data.frame(ID=r5d$ID[i], date6=r5d$DateDAS[i]), by="ID", all.x=TRUE)
	i <- r5w$CROPESACT == "1"
	d5w <- merge(r4w, data.frame(ID=r5w$ID[i], DAT=num(r5w$C1DATE[i])), by="ID", all.x=TRUE)
	methods <- c("1"="transplanting", "2"="direct seeding", "Transplanting (tanim)"="transplanting", "Direct seeding (sabog tanim)"="direct seeding")
	beds <- c("1"="dapog", "2"="wetbed", "3"="drybed", "Dapog (plastic)"="dapog", "Wet bed (punla)"="wetbed", "Dry bed (laplap)"="drybed")
	d5 <- rbind(
		data.frame(hhid = d5w$ID, season = "wet",
			planting_method = unname(methods[d5w$CROPES]),
			seedbed_method = unname(beds[d5w$SEEDBED]),
			planting_date = get_date(d5w$CROPDATE, "wet"),
			transplanting_days = ifelse(d5w$DAT < 0, -d5w$DAT, NA)
		),
		data.frame(hhid = d5d$ID, season = "dry",
			planting_method = unname(methods[d5d$Methodcrop]),
			seedbed_method = unname(beds[d5d$Methodbed]),
			planting_date = get_date(ifelse(is.na(d5d$Dateplanting), d5d$date6, d5d$Dateplanting), "dry"),
			transplanting_days = num(d5d$Ageseedling)
		)
	)
	i <- d5$planting_method %in% "transplanting"
	d5$transplanting_date <- ifelse(i, d5$planting_date, NA)
	d5$transplanting_days[!i] <- NA
	d5$seedbed_method[!i] <- NA

	## land preparation
	r6w <- read("LAND PREP")
	r6d <- read("LAND PREP_1")
	methods <- c("3"="ploughing", "4"="rotovating", "5"="harrowing", "4. Plowing (araro)"="ploughing", "5. Rotavating"="rotovating",
		"6. Harrowing (suyod)  basag halang linang"="harrowing", "6a. Basag"="harrowing", "6b. Halang"="harrowing", "6c. Linang"="harrowing")
	d6 <- rbind(
		data.frame(hhid = r6w$ID, season = "wet",
			method = unname(methods[r6w$LandPrep]),
			burning = r6w$LandPrep == "1",
			power = r6w$L1POWER,
			# paid with rice
			rental = ifelse(is.na(r6w$L1RENT), 0, num(r6w$L1RENT)),
			fuel = num0(r6w$L1LI) * num0(r6w$L1LIP),
			get_labour(r6w, "L1FM")
		),
		data.frame(hhid = r6d$ID, season = "dry",
			method = unname(methods[r6d$LActivity]),
			burning = grepl("Burning", r6d$LActivity),
			power = r6d$Lpower,
			rental = num0(r6d$Lrental),
			fuel = num0(r6d$Lfuel),
			get_labour(r6d, "Flperm")
		)
	)
	# all activities are listed for all households in the wet season
	labour <- d6$plot_labour_hh + d6$plot_labour_exchange + d6$plot_labour_hired
	i <- !is.na(d6$method) & (labour > 0 | !(d6$power %in% c("0", NA)) | !(d6$rental %in% 0))
	d6$land_prep_method <- ifelse(i, d6$method, NA)
	power <- c("2"="animal", "3"="2 wheel tractor", "3,2"="2 wheel tractor;animal", "3, 2"="2 wheel tractor;animal",
		"3, 5"="2 wheel tractor", "4"="4 wheel tractor")
	d6$land_prep_implement <- ifelse(i, power[d6$power], NA)
	d6$land_prep_times <- as.integer(i)
	d6$previous_crop_burnt <- d6$burning & labour > 0
	# the operator is included in the rent
	d6$labour_cost[is.na(d6$labour_cost) & !(d6$rental %in% 0)] <- 0

	## harvest
	r7w <- read("HARVESTING")
	r7d <- read("HARVESTING_1")
	d7 <- rbind(
		data.frame(hhid = r7w$ID, season = "wet", activity = r7w$HARVACT,
			rental = ifelse(is.na(r7w$HR1RENT), 0, num(r7w$HR1RENT)),
			fuel = num0(r7w$HR1LI) * num0(r7w$HR1LIP),
			get_labour(r7w, "HR1FM")
		),
		data.frame(hhid = r7d$ID, season = "dry", activity = substr(r7d$htActivity, 1, 1),
			rental = num0(r7d$htrental),
			fuel = num0(r7d$htfuel),
			get_labour(r7d, "htfperm")
		)
	)

	## irrigation
	r8w <- read("IRRIGATION")
	r8d <- read("IRRIGATION_1")
	fees <- r8d[c("ID", "Irrigfeewet")]
	d8w <- merge(r8w, fees, by="ID", all.x=TRUE)
	d8 <- rbind(
		data.frame(hhid = d8w$ID, season = "wet",
			code = d8w$IRRIG,
			water = clean_text(d8w$irrigation),
			# some fees for the wet season were only recorded in the dry season survey
			fee = ifelse(num0(d8w$IRRFEEW) > 0, num0(d8w$IRRFEEW), num(d8w$Irrigfeewet)),
			pump = num0(d8w$PUMPLI) * num0(d8w$PUMPLIPR),
			get_labour(d8w, "PFM")
		),
		data.frame(hhid = r8d$ID, season = "dry",
			code = ifelse(grepl("^5", r8d$Source), "1,3", r8d$Source),
			water = NA,
			fee = num(r8d$Irrigfeedry),
			pump = num0(r8d$Totalfuel) + num0(r8d$Rental),
			get_labour(r8d, "Fpersonm")
		)
	)
	irrigation <- data.frame(
		code = c("1", "1,3", "2", "4", "3"),
		irrigated = c(TRUE, TRUE, TRUE, TRUE, FALSE),
		irrigation_source = c("canal", "canal", NA, NA, "none"),
		irrigation_lifting = c("gravity", "gravity", "motorized pump", "motorized pump", NA)
	)
	d8 <- merge(d8, irrigation, by="code", all.x=TRUE)
	d8$irrigation_source[grepl("bukal|spring", d8$water)] <- "spring"
	d8$irrigation_source[grepl("river|ilog", d8$water)] <- "river"
	d8$irrigation_source[grepl("creek", d8$water)] <- "stream"
	d8 <- merge(d8, area, by=keys)
	cost <- ifelse(d8$pump > 0, num0(d8$fee) + d8$pump, d8$fee)
	cost[is.na(cost) & (grepl("no fee", d8$water) | d8$code %in% "3")] <- 0
	d8$irrigation_cost <- cost / d8$field_size

	## weeding
	r9w <- read("WEEDING")
	r9d <- read("WEEDING_1")
	d9 <- rbind(
		data.frame(hhid = r9w$ID, season = "wet", days = r9w$W1DATE, gama = num0(r9w$IGAMA) / 8, get_labour(r9w, "W1FM")),
		data.frame(hhid = r9d$ID, season = "dry", days = r9d$wDateDAT, gama = 0, get_labour(r9d, "wFperm"))
	)
	# "gama" is weeding that is paid with a share of the harvest
	d9$labour_cost[d9$gama > 0] <- NA
	d9$plot_labour_hired <- d9$plot_labour_hired + d9$gama

	## fertilizers and pesticides
	# "cols" are the days, brand, number, size and unit of the containers, cost, and the first labour column
	get_apps <- function(name, season, type, cols) {
		r <- read(name)
		data.frame(hhid = r$ID, season = season, type = type, timing = NA,
			days = r[[cols[1]]],
			brand = clean_text(r[[cols[2]]]),
			number = num(r[[cols[3]]]),
			size = num(r[[cols[4]]]),
			unit = r[[cols[5]]],
			cost = num(r[[cols[6]]]),
			grade = if (is.null(r$F1GRADE)) NA else r$F1GRADE,
			get_labour(r, cols[7])
		)
	}
	apps <- rbind(
		get_apps("FERTILIZER", "wet", "fertilizer", c("F1DATE", "F1TYPE", "F1NOLOC", "F1QTY", "F1QUNIT", "FERTCOST", "F1FM")),
		get_apps("FERTILIZER_1", "dry", "fertilizer", c("fDateDAT", "ftype", "fQtylocal", "fQtywt", "fQtyunit", "FERTCOST", "F1FM")),
		get_apps("INSECTICIDE", "wet", "insecticide", c("I1DATE", "I1TYPE", "I1NOLOC", "I1QTY", "I1QUNIT", "INSCOST", "I1FM")),
		get_apps("INSECTICIDE_1", "dry", "insecticide", c("iDateDAT", "itypeinsecticde", "iQtylocal", "iQtywt", "iQtyunit", "INSCOST", "I1FM")),
		get_apps("HERBICIDE", "wet", "herbicide", c("H1DATE", "H1TYPE", "H1NOLOC", "H1QTY", "H1QUNIT", "HERBCOST", "H1FM")),
		get_apps("HERBICIDE_1", "dry", "herbicide", c("hDateDAT", "htypechem", "hQtylocal", "hQtywt", "hQtyunit", "HERBCOST", "H1FM")),
		get_apps("FUNGICIDE", "wet", "fungicide", c("FU1DATE", "FU1TYPE", "FU1NOLOC", "FU1QTY", "FU1QUNIT", "FUNCOST", "FU1FM")),
		get_apps("FUNGICIDE_1", "dry", "fungicide", c("fDateDAT", "ftypefungicide", "fQtylocal", "fQtywt", "fQtyunit", "FUNCOST", "FN1FM")),
		get_apps("MOLLUSCICIDE", "wet", "molluscicide", c("M1DATE", "M1TYPE", "M1NOLOC", "M1QTY", "M1QUNIT", "MOLCOST", "M1FM")),
		get_apps("MOLLUSCICIDE_1", "dry", "molluscicide", c("mDateDAT", "mtypemolluscide", "mQtylocal", "mQtywt", "mQtyunit", "MOLCOST", "M1FM")),
		get_apps("RODENTICIDE", "wet", "rodenticide", c("R1DATE", "R1TYPE", "R1NOLOC", "R1QTY", "R1QUNIT", "RODCOST", "R1FM")),
		get_apps("RODENTICIDE_1", "dry", "rodenticide", c("rDateDAT", "rtyperodenticide", "rQtylocal", "rQtywt", "rQtyunit", "RODCOST", "R1FM"))
	)

	# amounts, prices and costs that contradict the price and size of the containers, or the source
	at <- function(id, season, brand) apps$hhid == id & apps$season == season & apps$brand %in% brand
	apps$cost[at("2059", "wet", "hit")] <- 400
	apps$cost[at("2086", "wet", "hit")] <- 560
	apps$cost[at("3115", "wet", "snail kill")] <- 75
	apps$cost[at("1011", "wet", "snail kill")] <- 100
	apps$cost[at("1023", "wet", "almix")] <- 525
	apps$cost[at("2098", "dry", "2,4d")] <- 65
	# chicken manure with a price per sack, but an amount in kg
	apps$cost[at("3113", "wet", "chicken manure")] <- NA
	# the amounts and prices of these two products were switched
	i <- at("1010", "wet", c("nominee", "2 4-d"))
	apps$brand[i] <- rev(apps$brand[i])
	# 3 L, 14 x 3 g, 0.5 kg
	apps$size[at("1018", "dry", "bayluscide")] <- 1
	apps$size[at("1034", "dry", "almix")] <- 3
	apps$size[at("3143", "dry", "snailkill")] <- 0.5
	# 1.5 bags of 50 kg
	apps$size[at("1003", "wet", "nitrogen 45")] <- 50
	apps$cost[at("1003", "wet", "nitrogen 45")] <- 1350
	# 8 kg for 0.5 ha
	apps$number[at("2078", "wet", "advance")] <- NA
	# price per bag is too low
	apps$cost[at("3117", "wet", "urea") | at("3149", "dry", "14-14-14") | at("2078", "wet", "advance")] <- NA

	# seedbeds. The price is per container
	r10w <- read("SEEDBED")
	r10d <- read("SEEDBED_1")
	seedbed <- rbind(
		data.frame(hhid = r10w$ID, season = "wet", type = tolower(r10w$S1TYPE), timing = "seedbed", days = r10w$S1DATE, brand = clean_text(r10w$S1BRAND),
			number = num(r10w$S1NOLOC), size = num(r10w$S1QTY), unit = r10w$S1QUNIT,
			price = num(r10w$S1PRICE), punit = clean_text(r10w$S1PUNIT), grade = NA, get_labour(r10w, "S1FM")),
		data.frame(hhid = r10d$ID, season = "dry", type = tolower(r10d$typechem), timing = "seedbed", days = r10d$DateDBT, brand = clean_text(r10d$brandchem),
			number = num(r10d$Qtylocal), size = num(r10d$Qtywt), unit = ifelse(is.na(r10d$Qtyunit), "kg", r10d$Qtyunit),
			price = num(r10d$Priceqty), punit = clean_text(r10d$Qtypunit), grade = NA, get_labour(r10d, "Fsperm"))
	)
	# to kg (or L)
	units <- c(kg=1, L=1, l=1, g=0.001, ml=0.001)
	seedbed$cost <- seedbed$number * seedbed$size * units[seedbed$unit] * seedbed$price /
			(as.numeric(sub(" .*", "", seedbed$punit)) * units[sub(".* ", "", seedbed$punit)])

	apps <- rbind(apps, seedbed[names(apps)])
	apps$amount <- apps$number * apps$size * units[apps$unit]
	apps$cost[apps$cost == 0] <- NA
	apps$app_cost <- apps$labour_cost
	# household 2098, dry season
	apps$brand[is.na(apps$brand)] <- "unknown fertilizer"
	i <- apps$brand == "crop giant" & apps$season == "wet"
	apps$brand[i] <- paste(apps$brand[i], apps$grade[i])

	# class, active ingredient and its concentration (fraction, from the source)
	brands <- rbind(
		data.frame(brand=c("2 4-d", "2,4d"), class="herbicide", product="2,4-D", ai=0.4),
		data.frame(brand="active", class="herbicide", product="anilofos;ethoxysulfuron", ai=0.26),
		data.frame(brand="advance", class="herbicide", product="butachlor;propanil", ai=0.7),
		data.frame(brand="almix", class="herbicide", product="metsulfuron;chlorimuron-ethyl", ai=0.2),
		data.frame(brand=c("clincher", "clincher 100 ec"), class="herbicide", product="cyhalofop-butyl", ai=0.1),
		data.frame(brand="direk", class="herbicide", product="butachlor", ai=0.8),
		data.frame(brand=c("grammoxone", "gramoxone"), class="herbicide", product="paraquat dichloride", ai=0.2),
		data.frame(brand=c("grassedge", "grassedge ec"), class="herbicide", product="2,4-D;thiobencarb", ai=0.8),
		data.frame(brand="machete", class="herbicide", product="butachlor", ai=0.6),
		data.frame(brand="nominee", class="herbicide", product="bispyribac-sodium", ai=0.1055),
		data.frame(brand=c("power", "tanistar"), class="herbicide", product="glyphosate", ai=0.16),
		data.frame(brand=c("pyanchor", "pyanchor 5 ec"), class="herbicide", product="pyribenzoxim", ai=0.05),
		data.frame(brand=c("ricestar", "rice star"), class="herbicide", product="fenoxaprop-p-ethyl", ai=0.069),
		data.frame(brand="rogue", class="herbicide", product="2,4-D;butachlor", ai=0.6),
		data.frame(brand=c("round-up", "round up"), class="herbicide", product="glyphosate", ai=0.48),
		data.frame(brand="sofit", class="herbicide", product="pretilachlor", ai=0.3),
		data.frame(brand=c("sonic", "tornado"), class="herbicide", product="unknown", ai=NA),
		data.frame(brand="actara", class="insecticide", product="thiamethoxam", ai=0.25),
		data.frame(brand="admire", class="insecticide", product="imidacloprid", ai=0.05),
		data.frame(brand=c("attack", "boxer", "bushwack 5 ec", "cipo", "cipo 5ec", "cymbush", "flash", "flash 5 ec", "king", "magnum", "magnum ec", "poker", "wiper", "zoom"), class="insecticide", product="cypermethrin", ai=0.05),
		data.frame(brand=c("bendix", "vindex"), class="insecticide", product="fenobucarb;phenthoate", ai=0.35),
		data.frame(brand=c("brodan", "supremo"), class="insecticide", product="chlorpyrifos;fenobucarb", ai=0.315),
		data.frame(brand="bulldock", class="insecticide", product="beta-cyfluthrin", ai=0.025),
		data.frame(brand=c("cartap", "padan"), class="insecticide", product="cartab", ai=0.5),
		data.frame(brand="chix", class="insecticide", product="cypermethrin", ai=0.025),
		data.frame(brand="decis-r", class="insecticide", product="deltamethrin", ai=0.01),
		data.frame(brand=c("etrofolan", "hytox"), class="insecticide", product="isoprocarb", ai=0.5),
		data.frame(brand=c("furadan", "furadan 3g", "furadan g"), class="insecticide", product="carbofuran", ai=0.03),
		data.frame(brand="hopcin", class="insecticide", product="fenobucarb", ai=0.5),
		data.frame(brand="karate", class="insecticide", product="lambda-cyhalothrin", ai=0.025),
		data.frame(brand="lanette", class="insecticide", product="methomyl", ai=0.4),
		data.frame(brand="lorsban", class="insecticide", product="chlorpyrifos", ai=0.4),
		data.frame(brand="malathion", class="insecticide", product="malathion", ai=0.57),
		data.frame(brand="penant", class="insecticide", product="phenthoate", ai=0.5),
		data.frame(brand=c("selecron", "selectron"), class="insecticide", product="profenofos", ai=0.5),
		data.frame(brand="sevin", class="insecticide", product="carbaryl", ai=0.5),
		data.frame(brand="steward", class="insecticide", product="indoxacarb", ai=0.3),
		data.frame(brand="trebon", class="insecticide", product="etofenprox", ai=0.1),
		data.frame(brand=c("boomerang", "demetrin", "laban", "no name", "plus"), class="insecticide", product="unknown", ai=NA),
		data.frame(brand="armure 300 ec", class="fungicide", product="difenoconazole;propiconazole", ai=0.3),
		data.frame(brand="biozeb 455 sc", class="fungicide", product="mancozeb", ai=0.455),
		data.frame(brand="dithane", class="fungicide", product="mancozeb", ai=0.43),
		data.frame(brand=c("funguran", "kop-hydroxide 50 wp"), class="fungicide", product="copper hydroxide", ai=0.77),
		data.frame(brand="top 70 wp", class="fungicide", product="thiophanate-methyl", ai=0.7),
		data.frame(brand=c("bayluscide", "hit", "hit wp"), class="molluscicide", product="niclosamide", ai=0.25),
		data.frame(brand=c("maso", "shatter", "shatter 70 wp", "surekill", "surekill wp", "trap"), class="molluscicide", product="niclosamide", ai=0.7),
		data.frame(brand=c("bayonet", "bayonet 6 % pellet", "kuhol kill", "kuholkil", "meta bait", "metabait", "snail kil", "snail kill", "snailkil", "snailkill"), class="molluscicide", product="metaldehyde", ai=0.06),
		data.frame(brand="porsnail", class="molluscicide", product="metaldehyde", ai=0.75),
		data.frame(brand="doblado", class="molluscicide", product="metaldehyde;niclosamide", ai=0.55),
		data.frame(brand="1081", class="rodenticide", product="fluoroacetamide", ai=NA),
		data.frame(brand="cymbus-5", class="rodenticide", product="cypermethrin", ai=NA),
		data.frame(brand="racumin", class="rodenticide", product="coumatetralyl", ai=NA),
		data.frame(brand=c("ratkill", "zinc phosphide"), class="rodenticide", product="zinc phosphide", ai=NA),
		data.frame(brand="ratoxin", class="rodenticide", product="warfarin", ai=NA)
	)
	# composition of fertilizers (%)
	grades <- rbind(
		data.frame(brand=c("urea", "46-0-0", "viking", "nitrogen 45"), fertilizer_type="urea", OM_type=NA, N=46, P2O5=0, K2O=0, S=0),
		data.frame(brand=c("21-0-0", "ammonium sulfate", "sulfate", "sulphate"), fertilizer_type="DAS", OM_type=NA, N=21, P2O5=0, K2O=0, S=24),
		data.frame(brand=c("14-14-14", "complete"), fertilizer_type="NPK", OM_type=NA, N=14, P2O5=14, K2O=14, S=0),
		data.frame(brand=c("17-7-17", "osaka planters"), fertilizer_type="NPK", OM_type=NA, N=17, P2O5=7, K2O=17, S=0),
		data.frame(brand="ammonium", fertilizer_type="NPK", OM_type=NA, N=16, P2O5=16, K2O=8, S=0),
		data.frame(brand=c("16-20-0", "16-20", "ammonium phosphate", "philphos"), fertilizer_type="NP", OM_type=NA, N=16, P2O5=20, K2O=0, S=0),
		data.frame(brand="20-10-0", fertilizer_type="NP", OM_type=NA, N=20, P2O5=10, K2O=0, S=0),
		data.frame(brand="17-0-17", fertilizer_type="NK", OM_type=NA, N=17, P2O5=0, K2O=17, S=0),
		data.frame(brand="17-0-0", fertilizer_type="NK", OM_type=NA, N=17, P2O5=0, K2O=0, S=0),
		data.frame(brand="25-0-0", fertilizer_type="NH4Cl", OM_type=NA, N=25, P2O5=0, K2O=0, S=0),
		data.frame(brand=c("0-0-60", "0-0-70"), fertilizer_type="KCl", OM_type=NA, N=0, P2O5=0, K2O=60, S=0),
		data.frame(brand="0-18-0", fertilizer_type="SSP", OM_type=NA, N=0, P2O5=18, K2O=0, S=12),
		data.frame(brand=c("crop giant", "crop giant 15-15-30"), fertilizer_type="foliar", OM_type=NA, N=15, P2O5=15, K2O=30, S=0),
		data.frame(brand="crop giant 19-19-19", fertilizer_type="foliar", OM_type=NA, N=19, P2O5=19, K2O=19, S=0),
		data.frame(brand=c("foliar", "foliar agri-saver"), fertilizer_type="foliar", OM_type=NA, N=0, P2O5=0, K2O=0, S=0),
		data.frame(brand=c("zinc sulfate", "zinc sulfate (koop)"), fertilizer_type="ZnSO4", OM_type=NA, N=0, P2O5=0, K2O=0, S=11.95),
		data.frame(brand="zinc sulphide", fertilizer_type="Zinc sulfide", OM_type=NA, N=0, P2O5=0, K2O=0, S=NA),
		data.frame(brand="zinc oxide", fertilizer_type="Zinc oxide", OM_type=NA, N=0, P2O5=0, K2O=0, S=0),
		data.frame(brand="calcium", fertilizer_type="unknown", OM_type=NA, N=0, P2O5=0, K2O=0, S=0),
		data.frame(brand=c("granular", "unknown fertilizer"), fertilizer_type="unknown", OM_type=NA, N=NA, P2O5=NA, K2O=NA, S=NA),
		data.frame(brand=c("chicken manure", "ipot"), fertilizer_type=NA, OM_type="poultry manure", N=NA, P2O5=NA, K2O=NA, S=NA),
		data.frame(brand="cow manure", fertilizer_type=NA, OM_type="cattle dung", N=NA, P2O5=NA, K2O=NA, S=NA),
		data.frame(brand="manure", fertilizer_type=NA, OM_type="animal dung", N=NA, P2O5=NA, K2O=NA, S=NA),
		data.frame(brand=c("organic", "organic fertilizer"), fertilizer_type=NA, OM_type="unknown", N=NA, P2O5=NA, K2O=NA, S=NA)
	)
	apps <- merge(apps, brands, by="brand", all.x=TRUE)
	apps <- merge(apps, grades, by="brand", all.x=TRUE)
	apps$class[!is.na(apps$fertilizer_type)] <- "fertilizer"
	apps$class[!is.na(apps$OM_type)] <- "OM"
	# unidentified brands have the type of the table
	i <- is.na(apps$class)
	apps$class[i] <- apps$type[i]
	apps$product[i] <- "unknown"
	# Padan granules have 4% active ingredient
	apps$ai[apps$brand == "padan" & apps$season == "dry" & is.na(apps$timing)] <- 0.04
	labour_apps <- apps
	# growth regulators, a surfactant and a soil conditioner
	apps <- apps[!(apps$brand %in% c("brassinolide", "ga3", "agrisol a-150 k", "power of 3 (amway)")), ]

	apps <- merge(apps, area, by=keys)
	apps$cost <- apps$cost / apps$field_size
	apps$app_cost <- apps$app_cost / apps$field_size
	apps$amount <- apps$amount / apps$field_size
	apps$DAP <- as.integer(round(ifelse(is.na(apps$timing), num(apps$days), NA)))

	d10 <- area[keys]
	types <- c("herbicide", "insecticide", "fungicide", "molluscicide", "rodenticide")
	for (cl in types) {
		x <- apps[apps$class == cl, ]
		v <- paste0(cl, c("_used", "_times", "_product", "_amount", "_cost", "_app_cost"))
		x[[v[1]]] <- TRUE
		x[[v[2]]] <- paste(x$timing, x$days)
		x[[v[3]]] <- x$product
		x[[v[4]]] <- x$amount * x$ai
		x[[v[5]]] <- x$cost
		x[[v[6]]] <- x$app_cost
		a <- merge(agg(x, v[1], any), agg(x, v[2], \(i) length(unique(i))), by=keys) |> merge(agg(x, v[3], paste_na), by=keys) |>
				merge(agg(x, v[4:6], sum), by=keys)
		d10 <- merge(d10, a, by=keys, all.x=TRUE)
		none <- is.na(d10[[v[1]]])
		d10[[v[1]]][none] <- FALSE
		d10[[v[3]]][none] <- "none"
		d10[none, v[c(2, 4:6)]] <- 0
		d10[[v[2]]] <- as.integer(d10[[v[2]]])
	}
	d10$rodenticide_amount <- NULL

	fert <- apps[apps$class == "fertilizer", ]
	fert$N_fertilizer <- fert$amount * fert$N / 100
	fert$P_fertilizer <- fert$amount * fert$P2O5 / 2.29 / 100
	fert$K_fertilizer <- fert$amount * fert$K2O / 1.2051 / 100
	fert$S_fertilizer <- fert$amount * fert$S / 100
	fert$fertilizer_amount <- fert$amount
	fert$fertilizer_cost <- fert$cost
	fert$fertilizer_app_cost <- fert$app_cost
	v <- c("N_fertilizer", "P_fertilizer", "K_fertilizer", "S_fertilizer", "fertilizer_amount", "fertilizer_cost", "fertilizer_app_cost")
	i <- fert$N_fertilizer %in% 0
	fert$N_splits <- ifelse(i, NA, paste(fert$timing, fert$days))
	d11 <- merge(agg(fert, v, sum), agg(fert, "fertilizer_type", paste_na), by=keys) |>
			merge(agg(fert, "N_splits", \(i) length(unique(i[!is.na(i)]))), by=keys)
	d11 <- merge(area[keys], d11, by=keys, all.x=TRUE)
	d11$fertilizer_used <- !is.na(d11$fertilizer_type)
	d11$fertilizer_type[!d11$fertilizer_used] <- "none"
	d11[!d11$fertilizer_used, c(v, "N_splits")] <- 0
	d11$N_splits <- as.integer(d11$N_splits)

	om <- apps[apps$class == "OM", ]
	om$OM_amount <- om$amount
	om$OM_cost <- om$cost
	d12 <- merge(agg(om, "OM_type", paste_na), agg(om, c("OM_amount", "OM_cost"), sum), by=keys)
	d12 <- merge(area[keys], d12, by=keys, all.x=TRUE)
	d12$OM_used <- !is.na(d12$OM_type)
	d12$OM_type[!d12$OM_used] <- "none"
	d12[!d12$OM_used, c("OM_amount", "OM_cost")] <- 0

	## labour, over all operations
	d13w <- data.frame(hhid=r5w$ID, season="wet", activity=r5w$CROPESACT, get_labour(r5w, "C1FM"))
	d13d <- data.frame(hhid=r5d$ID, season="dry", activity=substr(r5d$Activity, 1, 1), get_labour(r5d, "Fperm"))
	d13 <- rbind(d13w, d13d)
	# the file for the wet season has the data of the dry season
	r14 <- read("HANDPICKING_1")
	d14 <- data.frame(hhid=r14$ID, season="dry", get_labour(r14, "hpFsperm"))
	v <- c("plot_labour_hh", "plot_labour_exchange", "plot_labour_hired")
	labour <- lapply(list(d6, d7, d8, d9, labour_apps, d13, d14), \(x) x[c(keys, v)])
	labour <- agg(do.call(rbind, labour), v, sum)
	labour$plot_labour <- rowSums(labour[v])

	## costs per ha
	d6 <- merge(d6, area, by=keys)
	d6$land_prep_cost <- d6$labour_cost / d6$field_size
	d6$equipment_cost <- (d6$rental + d6$fuel) / d6$field_size
	d6 <- merge(agg(d6, c("land_prep_times", "land_prep_cost", "equipment_cost"), sum),
				agg(d6, c("land_prep_method", "land_prep_implement"), paste_na), by=keys) |>
			merge(agg(d6, "previous_crop_burnt", any), by=keys)

	# harvesting and threshing
	d7 <- merge(d7[d7$activity %in% c("1", "2", "3", "4"), ], area, by=keys)
	d7$harvest_cost <- d7$labour_cost / d7$field_size
	d7$equipment_cost2 <- (d7$rental + d7$fuel) / d7$field_size
	d7 <- agg(d7, c("harvest_cost", "equipment_cost2"), sum)
	# no record of the payment
	d7$harvest_cost[d7$harvest_cost == 0] <- NA

	# transplanting or sowing
	d13 <- merge(d13[d13$activity == "6", ], area, by=keys)
	d13$planting_cost <- d13$labour_cost / d13$field_size
	d13 <- agg(d13, "planting_cost", sum)

	d9 <- merge(d9, area, by=keys)
	d9$weeding_labour <- (d9$plot_labour_hh + d9$plot_labour_exchange + d9$plot_labour_hired) / d9$field_size
	d9$weeding_cost <- d9$labour_cost / d9$field_size
	d9$weeding_times <- d9$days
	d9 <- merge(agg(d9, c("weeding_labour", "weeding_cost"), sum), agg(d9, "weeding_times", \(i) length(unique(i))), by=keys)
	d9 <- merge(area[keys], d9, by=keys, all.x=TRUE)
	d9$weeding_done <- !is.na(d9$weeding_labour)
	d9[!d9$weeding_done, c("weeding_labour", "weeding_cost", "weeding_times")] <- 0
	d9$weeding_times <- as.integer(d9$weeding_times)
	d9$weeding_method <- ifelse(d9$weeding_done, "manual", NA)

	## combine
	d8 <- d8[c(keys, "irrigated", "irrigation_source", "irrigation_lifting", "irrigation_cost")]
	for (x in list(d4a, d4b, d4c, d5, d6, d7, d8, d9, d10, d11, d12, d13, labour)) {
		d <- merge(d, x, by=keys, all.x=TRUE)
	}
	d$equipment_cost <- d$equipment_cost + d$equipment_cost2
	d$equipment_cost2 <- NULL

	d$trial_id <- paste(d$hhid, d$season, sep="_")
	d$record_id <- as.integer(1:nrow(d))
	d$survey_year <- 2007L
	d$country <- "Philippines"
	d$crop <- "rice"
	d$yield_part <- "grain"
	d$yield_isfresh <- TRUE
	d$currency <- "PHP"
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	## separate applications
	v <- c(keys, "DAP", "timing")
	x1 <- fert[c(v, "fertilizer_type", "N_fertilizer", "P_fertilizer", "K_fertilizer", "S_fertilizer", "fertilizer_amount")]
	x2 <- om[c(v, "OM_type", "OM_amount")]
	x3 <- apps[apps$class %in% types, c(v, "class", "product", "amount", "ai")]
	for (cl in types) {
		x3[[paste0(cl, "_product")]] <- ifelse(x3$class == cl, x3$product, NA)
		x3[[paste0(cl, "_amount")]] <- ifelse(x3$class == cl, x3$amount * x3$ai, NA)
	}
	x3$class <- x3$product <- x3$amount <- x3$ai <- x3$rodenticide_amount <- NULL
	dlong <- carobiner::bindr(x1, x2, x3)
	dlong <- merge(dlong, d[c(keys, "record_id")], by=keys)
	dlong[keys] <- NULL

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
