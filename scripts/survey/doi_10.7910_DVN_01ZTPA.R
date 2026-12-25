# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# parcel_area: total area of the parcel (ha); field_size is the area planted, and a parcel can have several crops
# land_rent: rent paid for the land, in kind and in cash (currency/ha)
# crop_amount_consumed: amount of the crop used as food by the household (kg)
# crop_amount_labour: amount of the crop used as payment for harvesting, threshing and other labour (kg)

## NEW VALUES
# fertilizer_type: NK (17-0-17 and 17-0-0), Yara (unspecified Yara product)


carob_script <- function(path) {

"
Central Luzon Loop Survey (2015-2016)

The objective of the study is to monitor the changes in rice farming in the major rice producing area of the Philippines - the Central Luzon region, which is called as the 'rice bowl of the Philippines.
"

	issues <- "
	Active ingredients and classes of Philippine pesticide brands were not checked with product labels.
	Snailkill, Porsnail and Bayonet are taken as metaldehyde, as in the data of doi:10.7910/DVN/26228 (IRRI); not confirmed with a product label.
	Rc number of varieties given only as a number was interpreted (<= 102 is PSB Rc, others NSIC Rc); 42 may be IR42.
	25-0-0 was taken to be ammonium chloride; this is an interpretation.
	Organic fertilizer up to 3000 kg on a 1.9 ha parcel; its nutrients are not included.
	Place of the household is from where the farmer works on the own farm, not from the farm itself.
"

	notes <- "
	One record per parcel, season and crop; other crops than rice have no production data.
	Households with only fallow land in a season are not included for that season (13 household-seasons).
	Parcel codes or areas that differ between sheets were matched (HH 118, 217, 321, 322, 401, 403 and 624).
	Four parcels with a harvest of 0 have yield NA.
	Municipality is from the reported place of (farm) work of the household head; other coordinates are the region centroid.
	Labour is in person-days (persons x days x hours / 8) per parcel and season, over all operations.
	Costs are NA if part of the work was done by permanent labour ('PL'), which is paid with a share of the harvest.
	Equipment cost is for machines used for land preparation, harvesting and threshing.
	Ammonium sulfate has no nutrient data in the sheet; 21% N and 24% S were used.
	N, P and K are NA if a fertilizer without a known grade was used, except for foliar products and organic fertilizer.
	60-0-0 (HH 228) was interpreted as 0-0-60.
	Fertilizer and pesticide applications are also in the long table (DAP is days after transplanting or seeding).
	'Pesticide application' includes insecticides, molluscicides, fungicides and herbicides; reclassified by brand.
	Pesticide brands that could not be identified are 'unknown'.
	Household size of HH 263, 264 and 501 (2015) was the household code; corrected with the list of members.
	Year typos corrected: harvest of HH 111, 118 and 327, and planting of HH 618.
	Planting after harvest for HH 210 and 230 (2016); planting date set to the year.
	NOT PROCESSED
	Crop Care QTY and UNIT: amounts of product, without the concentration of the active ingredient.
	Farm Char YRACQ and PMKTVAL: year of acquisition and market value of the land.
	Fuel and food costs of the operations; household members other than the head.
"

	uri <- "doi:10.7910/DVN/01ZTPA"
	group <- "survey"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "IRRI",
		publication = NA,
		project = "Loop Survey",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = "Cedric Ngakou;Robert Hijmans",
		carob_LLM = "Claude Fable 5;Claude Opus 5.6",
		carob_date = "2026-09-18",
		carob_completion = 85,
		carob_effort = 5
	)

	f <- ff[basename(ff) == "Central Luzon Loop 2015-206.xlsx"]

	# read as text because of values such as "PL" (permanent labour), "SB" (seedbed), and mixed dates
	# do not use unique(): identical rows are repeated operations
	r1 <- carobiner::read.excel(f, sheet="HHInfo", skip=5, col_types="text")
	r2 <- carobiner::read.excel(f, sheet="Farm Char", skip=5, col_types="text")
	r3 <- carobiner::read.excel(f, sheet="Land Prep", skip=7, col_types="text")
	r4 <- carobiner::read.excel(f, sheet="Crop Estab", skip=5, col_types="text")
	r5 <- carobiner::read.excel(f, sheet="Crop Care", skip=6, col_types="text")
	r6 <- carobiner::read.excel(f, sheet="Fertilizer", skip=8, col_types="text")
	r7 <- carobiner::read.excel(f, sheet="HarvThreshPHarv", skip=7, col_types="text")
	r8 <- carobiner::read.excel(f, sheet="Production", skip=7, col_types="text")
	r9 <- carobiner::read.excel(f, sheet="Seeds", skip=5, col_types="text")

	# parcel codes and areas that do not match between sheets
	r8$PARNO[r8$HHCODE == "321" & r8$SEASON == "2"] <- "2"
	r9$PARNO[r9$HHCODE == "217" & r9$SEASON == "1"] <- "1"
	fix_area <- function(r) {
		id <- paste(r$HHCODE, r$SEASON, r$PARNO)
		r$FSIZE[id == "322 2 1"] <- "1.2"
		r$FSIZE[id == "624 2 1"] <- "1.3"
		r$FSIZE[id == "403 2 1"] <- "1.5"
		r
	}
	r3 <- fix_area(r3)
	r4 <- fix_area(r4)
	r5 <- fix_area(r5)
	r6 <- fix_area(r6)
	r7 <- fix_area(r7)
	r9$FSIZE[r9$HHCODE == "401" & r9$SEASON == "1"] <- "1.8"
	r9$FSIZE[r9$HHCODE == "403" & r9$SEASON == "1"] <- "1.5"
	r9$FSIZE[r9$HHCODE == "118" & r9$SEASON == "2"] <- "1"
	# no variety in Farm Char, but there is one in Production
	r2$VARIETY[r2$HHCODE == "314" & r2$SEASON == "1" & r2$PARNO == "2"] <- "216"

	seasons <- c("1"="wet", "2"="dry")
	keys <- c("hhid", "season", "plot_id", "field_size")
	# the columns that identify a parcel. The area is needed because parts of a parcel 
	# with the same number can be used differently
	get_keys <- function(r) {
		data.frame(
			hhid = r$HHCODE,
			season = unname(seasons[r$SEASON]),
			plot_id = r$PARNO,
			# one area is ".0.3"
			field_size = round(as.numeric(gsub("^\\.0", "0", r$FSIZE)), 4)
		)
	}
	sum_na <- function(x) if (all(is.na(x))) NA else sum(x, na.rm=TRUE)
	paste_na <- function(x) {
		x <- sort(unique(x[!is.na(x)]))
		if (length(x) == 0) NA else paste(x, collapse=";")
	}
	min_na <- function(x) if (all(is.na(x))) NA else min(x, na.rm=TRUE)
	# aggregate variables (v) by parcel
	agg <- function(x, v, fun) {
		stats::aggregate(x[v], x[keys], fun)
	}
	# sum of the costs per ha. "PL" is permanent labour, with an unknown cost. No value means no cost 
	cost_ha <- function(x, area) {
		pl <- toupper(x) %in% "PL"
		# one value has a typo
		x <- gsub("566..67", "566.67", x, fixed=TRUE)
		x[pl] <- NA
		x <- as.numeric(x)
		x <- ifelse(is.na(x), 0, x)
		x[pl] <- NA
		x / area
	}

	## household
	d1 <- data.frame(
		hhid = r1$HHCODE,
		season = unname(seasons[r1$SEASON]),
		hh_size = as.integer(r1[["HOUSEHOLD SIZE"]]),
		is_head = r1[["HOUSEHOLD MEMBER"]] == "head",
		sex = unname(c(M="male", F="female")[r1$SEX]),
		age = as.numeric(r1$AGE),
		civil_status = tolower(r1[["CIVIL STATUS"]]),
		education_years = as.numeric(r1$EDUCATION),
		occupation = tolower(gsub(" +", " ", r1[["PRIMARY OCCUPATION"]]))
	)
	size <- stats::aggregate(d1["hh_size"], d1[c("hhid", "season")], sum_na)
	size$hh_size[size$season == "wet" & size$hhid == "263"] <- 6L
	size$hh_size[size$season == "wet" & size$hhid %in% c("264", "501")] <- 5L
	d1$hh_size <- NULL
	# the head, or the first person listed if there is no head
	d1 <- d1[order(d1$hhid, d1$season, !d1$is_head), ]
	d1 <- d1[!duplicated(d1[c("hhid", "season")]), ]
	d1 <- merge(d1, size, by=c("hhid", "season"))

	## parcels
	d2 <- data.frame(get_keys(r2),
		use = tolower(r2$VARIETY),
		tenure = tolower(r2$TENURE),
		irrigation = r2$IRRTYPE,
		soil_texture = tolower(r2[["SOIL TYPE"]]),
		land_rent = as.numeric(r2$LRENTKCS),
		rent_cash = as.numeric(r2$LRENTC),
		irrigation_cost = rowSums(cbind(as.numeric(r2$IREXGRC), as.numeric(r2$IREXGRK_cash),
			as.numeric(r2$IRFUECST), as.numeric(ifelse(r2$IRPRNFEE == "2 cavans", NA, r2$IRPRNFEE))), na.rm=TRUE)
	)
	# the parcel number is missing for one record
	d2$plot_id[is.na(d2$plot_id)] <- "unknown"
	# one record was entered twice (household 220)
	d2 <- d2[!(d2$hhid == "220" & duplicated(d2[c(keys, "use")])), ]
	d2$land_rent <- rowSums(d2[c("land_rent", "rent_cash")], na.rm=TRUE) / d2$field_size
	# unknown cost if all fields are empty
	d2$irrigation_cost[d2$irrigation_cost == 0] <- NA
	d2$irrigation_cost <- d2$irrigation_cost / d2$field_size
	d2$irrigated <- d2$irrigation != "Rainfed"
	d2$irrigation_source <- c("Gravity"="canal", "NIA,Pump"="canal", "Gravity (Spring)"="spring")[d2$irrigation]
	d2$irrigation_lifting <- c("Gravity"="gravity", "Gravity (Spring)"="gravity", "Pump"="motorized pump", 
			"Rainfed, pump"="motorized pump", "NIA,Pump"="gravity;motorized pump")[d2$irrigation]

	# local terms: malagkit, lagkitin is sticky (clay); buhaghag is loose (sand); galas is rough
	p <- d2$soil_texture
	p[grepl("^clay loam", p) | (p %in% "lagkitin galas")] <- "clay loam"
	p[grepl("^clayee", p)] <- "clay"
	p[grepl("^sandy loam", p)] <- "sandy loam"
	p[p %in% c("sandy", "sandy (buhaghag)")] <- "sand"
	p[p %in% "no idea"] <- NA
	d2$soil_texture <- p

	p <- d2$tenure
	p[grepl("^mortgaged.in|^pawned.in", p)] <- "mortgaged in"
	p[grepl("^mortgaged-out", p)] <- "mortgaged out"
	p[grepl("^borrowed", p)] <- "borrowed"
	p[p %in% "own"] <- "owned"
	p[p %in% "sub-st"] <- "sub-tenant"
	d2$land_tenure <- p

	# land of the household by season
	out <- d2$land_tenure %in% c("rented out", "lent out", "mortgaged out")
	fallow <- d2$use %in% "fallow"
	land <- data.frame(d2[c("hhid", "season")], 
		cropland = ifelse(out, 0, d2$field_size),
		cropland_owned = ifelse(out | (d2$land_tenure %in% "owned"), d2$field_size, 0),
		cropland_rentedin = ifelse(!is.na(d2$land_tenure) & !out & d2$land_tenure != "owned", d2$field_size, 0),
		cropland_rentedout = ifelse(out, d2$field_size, 0),
		cropland_fallow = ifelse(fallow, d2$field_size, 0)
	)
	land <- stats::aggregate(land[-(1:2)], land[1:2], sum)
	parcel <- stats::aggregate(list(parcel_area=d2$field_size), d2[c("hhid", "season", "plot_id")], sum)
	d2 <- merge(d2, parcel, by=c("hhid", "season", "plot_id"))
	
	# remove land that is not used by the household. Empty records of household 303 (wet season) and 
	# others are for land without a crop
	out <- d2$land_tenure %in% c("rented out", "lent out", "mortgaged out")
	d2 <- d2[!(out | is.na(d2$use) | d2$use == "fallow"), ]

	crops <- c(corn="maize", mongo="mung bean", mungbean="mung bean", "corn, mongo"="maize;mung bean", "corn; mongo"="maize;mung bean", 
		onion="onion", mango="mango", papaya="papaya", peanut="groundnut", squash="squash", veg="vegetable", 
		vegetable="vegetable", chilli="chili pepper")
	d2$crop <- unname(crops[d2$use])
	d2$crop[is.na(d2$crop)] <- "rice"
	d2 <- d2[c(keys, "crop", "parcel_area", "land_tenure", "soil_texture", "irrigated", "irrigation_source", 
			"irrigation_lifting", "irrigation_cost", "land_rent", "use")]

	## production
	d8 <- data.frame(get_keys(r8),
		crop = "rice",
		rice_variety = r8$VARIETY,
		yield = as.numeric(r8$PRODNKG),
		crop_price = as.numeric(r8$PRICE),
		crop_amount_sold = as.numeric(r8$SOLDKG),
		crop_amount_consumed = as.numeric(r8$HOMEKG),
		crop_amount_labour = as.numeric(r8$TSHRQTYKG) + as.numeric(r8$HSHRQTYKG) + as.numeric(r8$COMBHVTHQKG) +
				 as.numeric(r8$PLSHAREKG) + as.numeric(r8$OTHSHRKG)
	)
	d8$yield <- d8$yield / d8$field_size
	d8[which(d8$yield == 0), c("yield", "crop_amount_sold", "crop_amount_consumed", "crop_amount_labour")] <- NA
	
	# household 242 has two records for the same parcel; the production is for both varieties
	d2 <- d2[!(d2$hhid == "242" & d2$season == "dry" & d2$use == "222"), ]
	d <- merge(d2, d8, by=c(keys, "crop"), all=TRUE)
	# household 302 used two rice varieties on parcel 1. The production is for variety 222
	i <- d$hhid == "302" & d$season == "wet" & d$use %in% "rc18"
	d[i, c("yield", "crop_price", "crop_amount_sold", "crop_amount_consumed", "crop_amount_labour")] <- NA
	d$rice_variety[i] <- "RC18"

	# the varieties have the numbers of the release
	p <- ifelse(is.na(d$rice_variety), d$use, d$rice_variety)
	p[p %in% "160222"] <- "160, 222"
	p <- lapply(strsplit(p, " *[,/] *"), \(v) {
			v <- toupper(trimws(v))
			v <- gsub("^C(?=[0-9])|^RC(?=[0-9])", "", v, perl=TRUE)
			i <- grepl("^[0-9]+$", v)
			nr <- as.numeric(ifelse(i, v, 0))
			# these are not variety names
			v[v %in% c("HYBRID", "OFFSPRING")] <- NA
			v[i] <- paste0(ifelse(nr[i] <= 102, "PSB Rc", "NSIC Rc"), nr[i])
			paste(sort(v), collapse=";")
		}) |> unlist()
	p <- gsub("SL8", "SL-8H", p)
	p <- gsub("BIGANTE PLUS", "Bigante Plus", p)
	p <- gsub("BIGANTE", "Bigante", p)
	p <- gsub("DIAMOND X", "Diamond X", p)
	p <- gsub("OPTIMUS", "Optimus", p)
	p <- gsub("MALAGKIT", "Malagkit", p)
	p <- gsub("RED RICE", "red rice", p)
	p <- gsub("PIONEER", "Pioneer", p)
	p <- gsub("KENNEDY", "Kennedy", p)
	p <- gsub("PLATON", "Platon", p)
	p <- gsub("DIAMOND", "Diamond", p)
	p <- gsub("ANGELICA", "Angelica", p)
	p <- gsub("SUPER", "Super", p)
	i <- d$crop == "rice"
	d$variety <- ifelse(i & p != "", p, NA)
	d$use <- d$rice_variety <- NULL

	## land preparation
	d3 <- data.frame(get_keys(r3),
		land_prep_method = c(Harrowing="harrowing", Plowing="ploughing", Rotavating="rotovating")[r3$ACTIVITY],
		land_prep_implement = tolower(r3$POWSOURCE),
		land_prep_cost = r3$WAGE,
		equipment_cost = r3$RENTAL
	)
	# there are also records for the cleaning and repair of dikes ("dukit", "Pre LP") 
	i <- c("power tiller"="2 wheel tractor", "big tractor"="4 wheel tractor", carabao="animal", cow="animal")
	d3$land_prep_implement <- ifelse(is.na(d3$land_prep_method), NA, i[d3$land_prep_implement])
	d3$land_prep_times <- as.integer(!is.na(d3$land_prep_method))
	d3$land_prep_cost <- cost_ha(d3$land_prep_cost, d3$field_size)
	equipment <- data.frame(d3[keys], equipment_cost = cost_ha(d3$equipment_cost, d3$field_size))
	d3 <- merge(agg(d3, c("land_prep_method", "land_prep_implement"), paste_na), 
				agg(d3, c("land_prep_times", "land_prep_cost"), sum), by=keys)

	## planting
	dates <- c("03 Sept. 2015"="2015-09-03", "27 Aug. 2015"="2015-08-27", "7/16-22/2015"="2015-07-16",
		"17 N0v 2015"="2015-11-17", "10 Nov. 2015"="2015-11-10", "28 Nov. 2015"="2015-11-28", "25 Nov. 2015"="2015-11-25",
		"15 Nov. 2015"="2015-11-15", "03 Dec. 2015"="2015-12-03", "22 Oct. 2015"="2015-10-22", "29 Oct. 2015"="2015-10-29",
		"15 Oct. 2015"="2015-10-15", "25 Oct. 2015"="2015-10-25")
	get_date <- function(x) {
		i <- x %in% names(dates)
		x[!i] <- as.character(as.Date(as.numeric(x[!i]), origin="1899-12-30"))
		x[i] <- dates[x[i]]
		x
	}

	d4 <- data.frame(get_keys(r4),
		planting_method = c(Transplanting="transplanting", "Direct-seeding"="direct seeding")[r4$ACTIVITY],
		planting_date = get_date(r4$DATE),
		planting_cost = cost_ha(r4$WAGE, as.numeric(r4$FSIZE))
	)
	# includes the cost of preparing the seedbed, and of moving and replanting the seedlings 
	d4 <- merge(agg(d4, "planting_method", paste_na), agg(d4, "planting_cost", sum), by=keys) |>
		merge(agg(d4[!is.na(d4$planting_method), ], "planting_date", min_na), by=keys, all.x=TRUE)

	## crop care
	d5 <- data.frame(get_keys(r5),
		activity = tolower(r5$ACTIVTY1),
		brand = tolower(trimws(r5$BRAND)),
		DAP = as.integer(ifelse(r5[["DBT/DAT"]] == "SB", NA, r5[["DBT/DAT"]])),
		timing = ifelse(r5[["DBT/DAT"]] %in% "SB", "seedbed", NA),
		cost = as.numeric(r5$COST),
		labour = as.numeric(r5$FAMMAN) + as.numeric(r5$EXCHMAN) + ifelse(is.na(r5$HIREDMAN), 0, as.numeric(r5$HIREDMAN)) + as.numeric(r5$PLMAN)
	)

	# "pesticide application" has all types of products. They are classified by brand
	brands <- rbind(
		data.frame(brand="brodan", class="insecticide", ai="chlorpyrifos;fenobucarb"),
		data.frame(brand="azodrin", class="insecticide", ai="monocrotophos"),
		data.frame(brand="marshall", class="insecticide", ai="carbosulfan"),
		# BPMC/isoprocarb carbamates common in Philippine rice
		data.frame(brand="hopcin", class="insecticide", ai="fenobucarb"),
		data.frame(brand="hytox", class="insecticide", ai="isoprocarb"),
		data.frame(brand=c("etrofolan", "etropolan"), class="insecticide", ai="isoprocarb"),
		data.frame(brand="metarisium", class="insecticide", ai="metarhizium anisopliae"),
		# chix is beta-cypermethrin
		data.frame(brand=c("chix", "cymbush", "supermethrin", "magnum"), class="insecticide", ai="cypermethrin"),
		data.frame(brand="karate", class="insecticide", ai="lambda-cyhalothrin"),
		data.frame(brand="bulldock", class="insecticide", ai="beta-cyfluthrin"),
		data.frame(brand="solomon", class="insecticide", ai="imidacloprid;beta-cyfluthrin"),
		data.frame(brand="virtako", class="insecticide", ai="chlorantraniliprole;thiamethoxam"),
		data.frame(brand="prevathon", class="insecticide", ai="chlorantraniliprole"),
		data.frame(brand="actara wp", class="insecticide", ai="thiamethoxam"),
		data.frame(brand="malathion", class="insecticide", ai="malathion"),
		data.frame(brand="lannate", class="insecticide", ai="methomyl"),
		data.frame(brand="furadan", class="insecticide", ai="carbofuran"),
		data.frame(brand="lorsban", class="insecticide", ai="chlorpyrifos"),
		data.frame(brand="padan", class="insecticide", ai="cartab"),
		data.frame(brand="trebon", class="insecticide", ai="etofenprox"),
		data.frame(brand="folidol", class="insecticide", ai="methyl parathion"),
		# insecticide brands without a confident active-ingredient match
		data.frame(brand=c("arriba", "rocket", "kriss", "trojan", "soil 21", "assasin 580"), class="insecticide", ai="unknown"),
		# golden apple snail control
		data.frame(brand=c("bayluscide", "surekill", "nicloscide", "niclosicide"), class="molluscicide", ai="niclosamide"),
		data.frame(brand=c("snailkill", "porsnail", "bayonet"), class="molluscicide", ai="metaldehyde"),
		data.frame(brand="metabait", class="molluscicide", ai="metaldehyde"),
		data.frame(brand=c("funguran", "kocide", "kocide wp"), class="fungicide", ai="copper hydroxide"),
		data.frame(brand="nativo wp", class="fungicide", ai="tebuconazole;trifloxystrobin"),
		data.frame(brand="armure", class="fungicide", ai="propiconazole;difenoconazole"),
		data.frame(brand="machete", class="herbicide", ai="butachlor"),
		data.frame(brand=c("roundup", "round up"), class="herbicide", ai="glyphosate"),
		data.frame(brand="sofit", class="herbicide", ai="pretilachlor"),
		data.frame(brand="clincher", class="herbicide", ai="cyhalofop-butyl"),
		data.frame(brand="nominee", class="herbicide", ai="bispyribac-sodium"),
		data.frame(brand="2-4d", class="herbicide", ai="2,4-D"),
		data.frame(brand="agroxone", class="herbicide", ai="mcpa"),
		data.frame(brand="almix", class="herbicide", ai="metsulfuron;chlorimuron-ethyl"),
		data.frame(brand="ronstar", class="herbicide", ai="oxadiazon"),
		data.frame(brand="rice star", class="herbicide", ai="fenoxaprop-p-ethyl"),
		data.frame(brand="pyanchor", class="herbicide", ai="pyribenzoxim"),
		data.frame(brand="topshot", class="herbicide", ai="cyhalofop-butyl;penoxsulam"),
		# "londox" taken to be Londax (bensulfuron-methyl)
		data.frame(brand="londox", class="herbicide", ai="bensulfuron methyl"),
		data.frame(brand="grassedge", class="herbicide", ai="2,4-D;thiobencarb")
	)
	i <- match(d5$brand, brands$brand)
	d5$class <- brands$class[i]
	d5$product <- ifelse(is.na(i), "unknown", brands$ai[i])
	# if the brand is not known, use the activity
	j <- is.na(i)
	d5$class[j] <- sub(" .*", "", d5$activity[j])
	d5$class[d5$class %in% "pesticide"] <- "biocide"
	d5$weeding <- grepl("weeding", d5$activity)
	d5$class[d5$weeding] <- NA
	# foliar fertilizer
	d5$class[d5$brand %in% "crop giant"] <- "foliar"

	d5agg <- unique(d5[keys])
	types <- c("herbicide", "insecticide", "fungicide", "molluscicide", "biocide")
	for (cl in types) {
		x <- d5[d5$class %in% cl, ]
		x$cost <- x$cost / x$field_size
		x$used <- TRUE
		x$times <- 1L
		a <- merge(agg(x, "used", any), agg(x, "times", sum), by=keys) |> 
				merge(agg(x, "product", \(i) paste_na(unlist(strsplit(i, ";")))), by=keys) |> 
				merge(agg(x, "cost", sum_na), by=keys)
		names(a)[5:8] <- paste0(cl, "_", names(a)[5:8])
		d5agg <- merge(d5agg, a, by=keys, all.x=TRUE)
		v <- paste0(cl, "_used")
		# parcels with crop care records but no application of this type
		d5agg[[v]][is.na(d5agg[[v]])] <- FALSE
		d5agg[[paste0(cl, "_times")]][!d5agg[[v]]] <- 0L
	}
	weed <- d5[d5$weeding, ]
	weed$weeding_labour <- weed$labour / weed$field_size
	# person-days of 0 with work reported is unknown
	weed$weeding_labour[weed$weeding_labour == 0] <- NA
	weed$weeding_done <- TRUE
	weed <- merge(agg(weed, "weeding_done", any), agg(weed, "weeding_labour", sum_na), by=keys)
	d5agg <- merge(d5agg, weed, by=keys, all.x=TRUE)
	d5agg$weeding_done[is.na(d5agg$weeding_done)] <- FALSE

	## fertilizer
	d6 <- data.frame(get_keys(r6),
		brand = tolower(r6$BRAND),
		DAP = as.integer(ifelse(r6$DBTDAT == "SB", NA, r6$DBTDAT)),
		timing = ifelse(r6$DBTDAT %in% "SB", "seedbed", NA),
		N_fertilizer = as.numeric(r6$TOT_N),
		# TOT_P and TOT_K are elemental: 14-14-14 has QTYKG * 0.14 / 2.29 for P 
		P_fertilizer = as.numeric(r6$TOT_P),
		K_fertilizer = as.numeric(r6$TOT_K),
		S_fertilizer = 0,
		fertilizer_amount = as.numeric(r6$QTYKG),
		fertilizer_cost = as.numeric(r6$FERCOST)
	)
	# remove empty records and pesticides (these are also in the Crop Care sheet)
	d6 <- d6[!(is.na(d6$brand) | (d6$brand %in% c("2-4d", "magnum", "surekill"))), ]
	
	# 60-0-0 does not exist. 0-0-60 (KCl) is common 
	i <- d6$brand == "60-0-0"
	d6$K_fertilizer[i] <- d6$fertilizer_amount[i] * 0.6 / 1.2051
	d6$N_fertilizer[i] <- 0
	
	i <- d6$brand %in% c("ammonium sulfate", "sulfate", "21-0-0")
	d6$N_fertilizer[i] <- d6$fertilizer_amount[i] * 0.21
	d6$P_fertilizer[i] <- d6$K_fertilizer[i] <- 0
	d6$S_fertilizer[i] <- d6$fertilizer_amount[i] * 0.24
	d6$brand[i] <- "DAS"

	ftype <- c(DAS="DAS", urea="urea", "46-0-0"="urea", "0-0-60"="KCl", "60-0-0"="KCl", "14-14-14"="NPK", "15-15-15"="NPK", 
		"16-20-0"="NP", "17-0-17"="NK", "17-0-0"="NK", "0-0-17"="NK", "25-0-0"="NH4Cl", "yara"="Yara", "yara mila"="Yara", "yaramila"="Yara")
	# 17-0-0 and 0-0-17 are probably incomplete records of 17-0-17
	d6$fertilizer_type <- unname(ftype[d6$brand])
	i <- d6$brand %in% c("17-0-0", "0-0-17")
	d6$N_fertilizer[i] <- d6$fertilizer_amount[i] * 0.17
	d6$K_fertilizer[i] <- d6$fertilizer_amount[i] * 0.17 / 1.2051
	
	organic <- d6$brand %in% c("organic fertilizer", "bio organic")
	# very small amounts, mostly foliar products such as crop giant; the nutrients are ignored
	foliar <- is.na(d6$fertilizer_type) & !organic
	d6$fertilizer_type[foliar] <- "foliar"
	v <- c("N_fertilizer", "P_fertilizer", "K_fertilizer")
	d6[foliar | organic, v] <- 0
	d6$fertilizer_amount[foliar & is.na(d6$fertilizer_amount)] <- 0
	
	v <- c(v, "S_fertilizer", "fertilizer_amount", "fertilizer_cost")
	d6$S_fertilizer[d6$fertilizer_type %in% "Yara"] <- NA
	d6[v] <- d6[v] / d6$field_size
	d6$OM_used <- organic
	d6$OM_type <- ifelse(organic, "unknown", NA)
	d6$OM_amount <- ifelse(organic, d6$fertilizer_amount, 0)
	d6$fertilizer_amount[organic] <- 0
	d6$N_splits <- as.integer(d6$N_fertilizer > 0)
	
	d6agg <- merge(agg(d6, v[1:5], sum), agg(d6, "fertilizer_cost", sum_na), by=keys) |> 
		merge(agg(d6, "N_splits", sum), by=keys) |> 
		merge(agg(d6, c("fertilizer_type", "OM_type"), paste_na), by=keys) |> 
		merge(agg(d6, "OM_used", any), by=keys) |> 
		merge(agg(d6, "OM_amount", sum), by=keys)
	d6agg$fertilizer_used <- TRUE

	## harvest
	d7 <- data.frame(get_keys(r7),
		activity = r7$ACTIVITY,
		harvest_date = get_date(r7$DATE),
		harvest_cost = cost_ha(r7$WAGE, as.numeric(r7$FSIZE)),
		equipment_cost = cost_ha(r7$RENTAL, as.numeric(r7$FSIZE))
	)
	# harvesting and threshing, not hauling and drying
	d7 <- d7[grepl("Harvesting|Threshing", d7$activity), ]
	d7 <- merge(agg(d7[grepl("Harvesting", d7$activity), ], "harvest_date", min_na), agg(d7, "harvest_cost", sum), by=keys, all=TRUE) |>
		# machines for land preparation, harvesting and threshing
		merge(agg(rbind(equipment, d7[names(equipment)]), "equipment_cost", sum), by=keys, all=TRUE)

	## seed
	d9 <- data.frame(get_keys(r9),
		seed_rate = as.numeric(r9$QTYSEED),
		seed_cost = as.numeric(r9$SEEDVAL),
		seed_source = tolower(r9$SEEDSRC)
	)
	d9$seed_rate <- d9$seed_rate / d9$field_size
	d9$seed_cost <- d9$seed_cost / d9$field_size

	## labour, over all operations
	labour <- lapply(list(r3, r4, r5, r6, r7), \(r) {
		data.frame(get_keys(r),
			plot_labour_hh = as.numeric(r$FAMMAN),
			plot_labour_exchange = as.numeric(r$EXCHMAN),
			plot_labour_hired = ifelse(is.na(r$HIREDMAN), 0, as.numeric(r$HIREDMAN)) + as.numeric(r$PLMAN)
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
	# parcel 1 of household 302, see above
	i <- which(d$hhid == "302" & d$season == "wet" & d$variety %in% "PSB Rc18")
	d[i, setdiff(names(mng), c(keys, "crop"))] <- NA

	hh <- merge(d1, land, by=c("hhid", "season"), all=TRUE)
	d <- merge(hh, d, by=c("hhid", "season"))

	## dates
	i <- d$season == "wet" & d$hhid %in% c("111", "118", "327") & grepl("^2016|^2013", d$harvest_date)
	d$harvest_date[i] <- gsub("^20..", "2015", d$harvest_date[i])
	i <- d$season == "wet" & d$hhid == "618" & d$planting_date %in% "2016-02-08"
	d$planting_date[i] <- "2015-02-08"
	i <- which(d$planting_date > d$harvest_date)
	d$planting_date[i] <- NA
	d$transplanting_date <- ifelse(d$planting_method %in% "transplanting", d$planting_date, NA)
	i <- is.na(d$planting_date)
	d$planting_date[i] <- c(wet="2015", dry="2016")[d$season[i]]
	
	## location
	# the municipality where the household head (or another member) works on the own farm, or owns land
	bul <- "Bulacan"; nue <- "Nueva Ecija"; pan <- "Pangasinan"; tar <- "Tarlac"
	places <- rbind(
		data.frame(hhid=c(104, 105, 109, 110), adm1=bul, adm2="San Rafael", location="San Rafael"),
		data.frame(hhid=c(111, 114:116, 118, 119), adm1=bul, adm2="San Miguel", location="San Miguel"),
		data.frame(hhid=c(201:205, 208), adm1=nue, adm2="Gapan", location="Gapan"),
		data.frame(hhid=c(210, 212, 213, 217, 220:222, 224), adm1=nue, adm2="San Leonardo", location="San Leonardo"),
		data.frame(hhid=c(225:227, 230, 231), adm1=nue, adm2="San Leonardo", location="Tabuating"),
		data.frame(hhid=c(234, 236), adm1=nue, adm2="Cabanatuan", location="Cabanatuan"),
		data.frame(hhid=c(238, 239), adm1=nue, adm2="Talavera", location="San Miguel"),
		data.frame(hhid=240, adm1=nue, adm2="Cabanatuan", location="Cabu"),
		data.frame(hhid=242, adm1=nue, adm2="Talavera", location="La Torre"),
		data.frame(hhid=244, adm1=nue, adm2="Talavera", location="San Pascual"),
		data.frame(hhid=c(246, 247, 249), adm1=nue, adm2="Talavera", location="Talavera"),
		data.frame(hhid=250, adm1=nue, adm2="Santo Domingo", location="Santo Domingo"),
		data.frame(hhid=c(251, 252), adm1=nue, adm2="Mu\u00f1oz", location="Mu\u00f1oz"),
		data.frame(hhid=c(254, 255), adm1=nue, adm2="Bongabon", location="Curva"),
		data.frame(hhid=c(253, 295), adm1=nue, adm2="Bongabon", location="Bongabon"),
		data.frame(hhid=c(262:264), adm1=nue, adm2="San Jose", location="San Jose"),
		data.frame(hhid=c(267, 268), adm1=nue, adm2="Lupao", location="Lupao"),
		data.frame(hhid=c(301:303, 305, 334), adm1=pan, adm2="Umingan", location="Umingan"),
		data.frame(hhid=c(306, 309), adm1=pan, adm2="Tayug", location="Tayug"),
		data.frame(hhid=c(310, 312:314), adm1=pan, adm2="Santa Maria", location="Santa Maria"),
		data.frame(hhid=316, adm1=pan, adm2="Rosales", location="Rosales"),
		data.frame(hhid=321, adm1=pan, adm2="Villasis", location="Villasis"),
		data.frame(hhid=322, adm1=pan, adm2="Urdaneta", location="Urdaneta"),
		data.frame(hhid=c(326:329, 331, 333), adm1=pan, adm2="Sison", location="Sison"),
		data.frame(hhid=c(401, 403), adm1="La Union", adm2="Rosario", location="Rosario"),
		data.frame(hhid=501:508, adm1=tar, adm2="San Manuel", location="San Manuel"),
		data.frame(hhid=509, adm1=tar, adm2="Moncada", location="Moncada"),
		data.frame(hhid=513, adm1=tar, adm2="Tarlac", location="Burot"),
		data.frame(hhid=c(618, 619, 624), adm1="Pampanga", adm2="Lubao", location="Lubao"),
		# only "Nueva Ecija" 
		data.frame(hhid=c(216, 223), adm1=nue, adm2=NA, location=NA)
	)
	d <- merge(d, places, by="hhid", all.x=TRUE)

	# centroids and radius (m) of the municipalities
	src <- "https://github.com/faeldon/philippines-json-maps (PSGC municipality boundaries, 3Q 2026)"
	geo <- data.frame(
		adm1 = c(bul, bul, nue, nue, nue, nue, nue, nue, nue, nue, nue, pan, pan, pan, pan, pan, pan, pan, "La Union", tar, tar, tar, "Pampanga"),
		adm2 = c("San Rafael", "San Miguel", "Gapan", "San Leonardo", "Cabanatuan", "Talavera", "Santo Domingo", "Mu\u00f1oz", 
			"Bongabon", "San Jose", "Lupao", "Umingan", "Tayug", "Santa Maria", "Rosales", "Villasis", "Urdaneta", "Sison",
			"Rosario", "San Manuel", "Moncada", "Tarlac", "Lubao"),
		longitude = c(120.9768, 121.0024, 121.0247, 120.9409, 121.0020, 120.9441, 120.8727, 120.9088, 121.2259, 120.9991, 120.9117, 
			120.7968, 120.7429, 120.6946, 120.6283, 120.5677, 120.5598, 120.5531, 120.4617, 120.5923, 120.5540, 120.6003, 120.5628),
		latitude = c(14.9834, 15.1816, 15.2899, 15.3417, 15.5095, 15.6133, 15.6186, 15.7340, 15.6542, 15.7796, 15.8511, 
			15.8821, 16.0150, 15.9548, 15.8704, 15.9016, 15.9807, 16.1670, 16.2671, 15.7938, 15.7430, 15.5004, 14.9238),
		geo_uncertainty = c(9686, 15385, 15391, 7733, 14070, 9810, 9384, 9342, 12754, 11759, 8290, 
			17556, 4553, 7101, 7657, 9261, 8025, 10566, 8235, 3936, 9540, 13487, 11104),
		geo_source = src
	)
	d <- merge(d, geo, by=c("adm1", "adm2"), all.x=TRUE)
	# region centroid, from the first version of this script
	i <- is.na(d$longitude)
	d$longitude[i] <- 121.0841
	d$latitude[i] <- 15.91459
	d$geo_uncertainty[i] <- 120000
	d$geo_source[i] <- "source not recorded"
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
	x5 <- d5[d5$class %in% types, c(keys, "DAP", "timing", "class", "product")]
	for (cl in types) {
		x5[[paste0(cl, "_product")]] <- ifelse(x5$class == cl, x5$product, NA)
	}
	x5$class <- x5$product <- NULL
	x6 <- d6[c(keys, "DAP", "timing", "fertilizer_type", v[1:5], "OM_type", "OM_amount")]
	dlong <- carobiner::bindr(x6, x5)
	id <- d[which(d$crop == "rice" & !is.na(d$plot_labour)), c(keys, "record_id")]
	dlong <- merge(dlong, id, by=keys)
	dlong[keys] <- NULL

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
