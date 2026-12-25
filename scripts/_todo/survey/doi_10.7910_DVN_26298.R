# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# lateral_position: position of the parcel along the irrigation lateral (upper, middle, lower)
# irrigation_scheme_position: position of the farm in the irrigation scheme (upper, middle, lower)
# direct_seeding_type: dry seeding (seeds sown in dry soil) or wet seeding (pre-germinated seeds sown in puddled soil)

## NEW VALUES
# fertilizer_type: NK (17-0-17)

carob_script <- function(path) {

"
The Effects of Pumping on Water Use and Profitability in dry season rice:  A case study in Upper Pampanga River Irrigation System (UPRIIS), Philippines

To compare economic performance of rice production and water management practices of farmers in different water delivery systems in UPRIIS.
"

	issues <- "
	The unit of irrigation depth is inch in the data, but a table by the authors has the same numbers in cm; cm was used.
	Irrigation depth of household 110 is twice as high in a copy of the sheet; the first sheet was used.
	Yields of households 106, 112 and 208 (10.6 to 13 t/ha) may include the harvest of other parcels.
	Rice prices of 13 to 23 PHP/kg (households 117, 119 and 120) are high; others are 7 to 10.5.
	The mass of a bag of fertilizer is not given; 50 kg was used, which fits the prices and rates.
	Active ingredients of Philippine pesticide brands were not checked with product labels.
	Porsnail and Snailkill are taken as metaldehyde, as in the data of doi:10.7910/DVN/26228 (IRRI); not confirmed with a product label.
"

	notes <- "
	One record per household, for the rice parcel that was surveyed. The coding guide lists other household numbers by location.
	Area is the size of the parcel (FARMCHAR). PARCPLOT mostly has the area of the whole farm, and was not used.
	Area is 0.5 ha for household 110 (the rest had onion and eggplant) and 2 ha for household 312 (two parcels).
	Production is summed over the lots with different prices; the price is the weighted mean.
	Shares of harvesters and threshers are from the production sheet; those in the harvest sheet are shifted by one row.
	Labour is persons x hours / 8 for all operations, including irrigation, hauling and drying.
	Labour without hours is not included, such as that of permanent workers who pulled seedlings.
	Planting cost is for contracts for pulling seedlings, transplanting and sowing.
	Harvest cost is the share of harvesters and threshers.
	Irrigation cost is for fuel, oil, pump rent and irrigation fees; NA if a fee is missing for water from the canal.
	Water source 2 (pumped from a canal or creek) is canal.
	Pesticide cost is NA if 10 kg or more was used, as the price is for a bag of unknown size.
	Fuel use is per ha of the whole parcel.
	The long table has irrigation events (date) and fertilizer applications (DAP; days after sowing if direct seeded).
	Fertilizer 17-017 is 17-0-17. Foliar products (Crop Giant, Agruel, Wocosim, 11-7-11 and MRG) are not in N, P and K.
	Households 318 and 320 have no village; the others in the middle of the system are in San Jose.
	Coordinates are the centroids of the barangays.
	Publication without DOI: Moya, Dawe and Valencia (2002), in Water-wise Rice Production, IRRI, p. 333-345.
	NOT PROCESSED
	Costs of land preparation, weeding, hauling, drying and machines; land rent (text).
	Timing of pesticides, rodenticides, and pests that were observed.
	Pump size and capacity, water problems and soil cracking.
	Other parcels, the wet season, other crops, income, and the spouse.
"

	uri <- "doi:10.7910/DVN/26298"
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
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6;Claude Opus 5.6",
		carob_completion = 75
	)

	# the files with "skip" have a varying number of rows with a title. FARMCHAR (2) has the parcel that was surveyed
	r1 <- carobiner::read.excel(ff[basename(ff) == "FARMCHAR.XLS"], sheet="FARMCHAR (2)", skip=5)
	r2 <- carobiner::read.excel(ff[basename(ff) == "DEMOG.xlsx"], skip=6)
	r3 <- carobiner::read.excel(ff[basename(ff) == "PRODN.XLS"], skip=7)
	r4 <- carobiner::read.excel(ff[basename(ff) == "LABORUSE.xls"], skip=7)
	r5 <- carobiner::read.excel(ff[basename(ff) == "CHEMFERT.XLS"], skip=6)
	r6 <- carobiner::read.excel(ff[basename(ff) == "HERB.XLS"], skip=6)
	r7 <- carobiner::read.excel(ff[basename(ff) == "INS.XLS"], skip=6)
	r8 <- carobiner::read.excel(ff[basename(ff) == "MOLL.XLS"], skip=6)
	r9 <- carobiner::read.excel(ff[basename(ff) == "RODENT.XLS"], skip=6)
	r10 <- carobiner::read.excel(ff[basename(ff) == "IRRIG.XLS"], skip=8)
	r11 <- carobiner::read.excel(ff[basename(ff) == "H2OSKED1.XLS"], skip=2)
	r12 <- carobiner::read.excel(ff[basename(ff) == "H2OSKED2.XLS"], skip=7)

	## parcel
	d <- r1[!is.na(r1$HHCODE), ]
	d <- data.frame(
		hhid = d$HHCODE,
		plot_id = as.character(d$PARNO),
		adm2 = gsub("Sto\\.", "Santo", d$VILLAGE),
		# "p" was replaced by "2" in this sheet
		location = c("Cali2ahan"="Calipahan", "Brgy A 2ascual"="A. Pascual", "Sn Mauricio"="San Mauricio", "Sn 2edro"="San Pedro")[d$SITIO],
		sitio = d$SITIO,
		irrigated_area = d$PAREA,
		# area with rice
		field_size = ifelse(d$HHCODE == 110, 0.5, ifelse(d$HHCODE == 312, 2, d$PAREA)),
		land_tenure = c("owned", "leasehold", "share tenant", NA, NA, "mortgaged in")[d$TENURE2],
		irrigation_scheme_position = tolower(d$LOCATION)
	)
	# parcels 1 and 2 together
	d$irrigated_area[d$hhid == 312] <- 2
	d$location <- ifelse(is.na(d$location), d$sitio, d$location)
	d$sitio <- NULL
	area <- d[c("hhid", "field_size", "irrigated_area")]

	## household head
	dh <- r2[!is.na(r2$HHCODE), ]
	d <- merge(d, data.frame(
		hhid = dh$HHCODE,
		is_head = TRUE,
		age = dh$HHAGE,
		education_years = dh[["...12"]],
		hh_size = as.integer(dh$HHSIZE),
		cropland = dh$TCULAREA
	), by="hhid", all.x=TRUE)

	## production (kg) and price (PHP/kg)
	dy <- data.frame(hhid=r3$HHCODE, production=r3$PRODN, value=r3$PRODN * r3$PRICE)
	dy <- stats::aggregate(dy[-1], dy["hhid"], sum, na.action=NULL)
	dy$crop_price <- dy$value / dy$production
	# shares (kg) of harvesters and threshers, and for the rent of the pump. These are on the first row of a household
	shares <- data.frame(hhid=r3$HHCODE, harvest=r3[["...21"]] + r3[["...23"]], pump_rent=r3[["...30"]])
	shares <- shares[!duplicated(shares$hhid), ]
	d <- merge(merge(d, dy, by="hhid", all.x=TRUE), shares, by="hhid", all.x=TRUE)
	d$yield <- d$production / d$field_size
	d$harvest_cost <- d$harvest * d$crop_price / d$field_size

	## crop establishment and harvest
	names(r4)[names(r4) == "HHCODE...4"] <- "HHCODE"
	seeded <- rowSums(r4[c("QSEEDDS", "QSEEDTP")], na.rm=TRUE)
	dc <- data.frame(
		hhid = r4$HHCODE,
		seed = ifelse(seeded == 0, NA, seeded),
		variety = gsub("PSBRc", "PSB Rc", gsub(", *", ";", gsub("PSBRc18 &28", "PSBRc18,PSBRc28", r4$VARIETY))),
		planting_method = ifelse(r4$METHOD == "TPR", "transplanting", ifelse(grepl("TPR", r4$METHOD), "direct seeding;transplanting", "direct seeding")),
		direct_seeding_type = ifelse(grepl("DDS", r4$METHOD), "dry seeding", ifelse(grepl("WDS", r4$METHOD), "wet seeding", NA)),
		transplanting_days = r4$SEEDAGE,
		harvest_date = as.character(as.Date(r4$HDATE, origin="1899-12-30"))
	)
	dc$variety[dc$variety == "C14;IR28"] <- "IR28;PSB Rc14"

	# contracts for pulling seedlings, transplanting and sowing. Unknown if there was hired labour but no payment
	contract <- r4[c("SPCNTCST", "TPCNTCST", "DSCNTCST")]
	hired <- r4[c("SPNOPHIR", "TPNOPHIR", "DSNOPHIR")]
	dc$planting_payment <- ifelse(rowSums(is.na(contract) & !is.na(hired)) > 0, NA, rowSums(contract, na.rm=TRUE))

	dc$weeding_done <- rowSums(!is.na(r4[c("HWNOPHIR", "HWNOPFAM", "HWNOPEXC", "HWNOPPL")])) > 0
	dc$weeding_days <- rowSums(r4[c("HWNOPHIR", "HWNOPFAM", "HWNOPEXC", "HWNOPPL")] * r4[c("HWHRSHIR", "HWHRSFAM", "HWHRSEXC", "HWHRSPL")], na.rm=TRUE) / 8
	d <- merge(d, dc, by="hhid", all.x=TRUE)
	d$seed_rate <- d$seed / d$field_size
	d$planting_cost <- d$planting_payment / d$field_size
	d$weeding_labour <- d$weeding_days / d$field_size

	## labour. Number of persons and hours by operation; permanent labour (PL) is hired
	# the columns with persons and hours are in the same order
	workdays <- function(r, type) {
		p <- grep(paste0("NOP", type, "($|\\.)"), names(r), value=TRUE)
		h <- grep(paste0("(HRS|HIR)", type, "($|\\.)"), names(r), value=TRUE)
		data.frame(hhid = r$HHCODE, days = rowSums(r[p] * r[h], na.rm=TRUE) / 8)
	}
	# irrigation events. The first row has units
	events <- r11[!is.na(r11$FNO), ]
	v <- c("DEPTH20", "DH20APL", "OILCOST", "HRPUSE", "FUELUSE", "TOTCOST", "FAMLAB", "EXCLAB", "HIRLAB", "PLLAB")
	events[v] <- lapply(events[v], as.numeric)
	for (type in c("FAM", "EXC", "HIR", "PL")) {
		x <- do.call(rbind, lapply(list(r4, r5, r6, r7, r8, r9), workdays, type=type))
		hours <- events[[c(FAM="FAMLAB", EXC="EXCLAB", HIR="HIRLAB", PL="PLLAB")[type]]]
		x <- rbind(x, data.frame(hhid=events$FNO, days=ifelse(is.na(hours), 0, hours) / 8))
		x <- stats::aggregate(x["days"], x["hhid"], sum)
		names(x)[2] <- type
		d <- merge(d, x, by="hhid", all.x=TRUE)
	}
	d$plot_labour_hh <- d$FAM
	d$plot_labour_exchange <- d$EXC
	d$plot_labour_hired <- d$HIR + d$PL
	d$plot_labour <- d$FAM + d$EXC + d$HIR + d$PL

	## fertilizer
	grades <- data.frame(
		BRAND = c("Urea", "46-0-0", "16-20", "14-14-14", "12-12-12", "18-46", "0-0-60", "0-17-0", "17-0-17", "17-017", "17-0-0", "20-0-0", "11-7-11", "CropGiant", "Agruel", "Wocosim"),
		fertilizer_type = c("urea", "urea", "NP", "NPK", "NPK", "DAP", "KCl", "SSP", "NK", "NK", "unknown", "unknown", "foliar", "foliar", "foliar", "foliar"),
		N = c(46, 46, 16, 14, 12, 18, 0, 0, 17, 17, 17, 20, 0, 0, 0, 0),
		P2O5 = c(0, 0, 20, 14, 12, 46, 0, 17, 0, 0, 0, 0, 0, 0, 0, 0),
		K2O = c(0, 0, 0, 14, 12, 0, 60, 0, 17, 17, 0, 0, 0, 0, 0, 0),
		S = c(0, 0, 0, 0, 0, 0, 0, 12, 0, 0, NA, NA, 0, 0, 0, 0)
	)
	df <- merge(r5[!is.na(r5$BRAND), c("HHCODE", "DATEAPP", "BRAND", "QTY", "PRICE")], grades, by="BRAND", all.x=TRUE)
	df <- merge(df, area, by.x="HHCODE", by.y="hhid")
	df$hhid <- df$HHCODE
	# 50 kg bags. Foliar fertilizer is in kg or liter, and is not included in the amount
	foliar <- df$fertilizer_type == "foliar"
	df$fertilizer_amount <- ifelse(foliar, 0, df$QTY * 50) / df$field_size
	df$N_fertilizer <- df$fertilizer_amount * df$N / 100
	df$P_fertilizer <- df$fertilizer_amount * df$P2O5 / 2.29 / 100
	df$K_fertilizer <- df$fertilizer_amount * df$K2O / 1.2051 / 100
	df$S_fertilizer <- df$fertilizer_amount * df$S / 100
	df$fertilizer_cost <- df$QTY * as.numeric(ifelse(df$PRICE == "free", 0, df$PRICE)) / df$field_size

	paste_unique <- function(x) paste(sort(unique(unlist(strsplit(x, ";")))), collapse=";")
	v <- c("fertilizer_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer", "S_fertilizer", "fertilizer_cost")
	d <- merge(d, stats::aggregate(df[v], df["hhid"], sum), by="hhid", all.x=TRUE)
	d <- merge(d, stats::aggregate(df["fertilizer_type"], df["hhid"], paste_unique), by="hhid", all.x=TRUE)
	times <- unique(df[!foliar & (df$N %in% 11:46), c("hhid", "DATEAPP")])
	d <- merge(d, stats::aggregate(cbind(N_splits=DATEAPP) ~ hhid, times, length), by="hhid", all.x=TRUE)
	d$fertilizer_used <- !is.na(d$fertilizer_type)
	d$fertilizer_type[!d$fertilizer_used] <- "none"
	d[!d$fertilizer_used, v] <- 0
	d$N_splits[!d$fertilizer_used] <- 0L

	## pesticides by active ingredient
	brands <- rbind(
		data.frame(BRAND="24D", class="herbicide", product="2,4-D"),
		data.frame(BRAND="Advance", class="herbicide", product="butachlor;propanil"),
		data.frame(BRAND="Cleanser", class="herbicide", product="cyhalofop-butyl"),
		data.frame(BRAND="Grassedge", class="herbicide", product="2,4-D;thiobencarb"),
		data.frame(BRAND="Machete", class="herbicide", product="butachlor"),
		data.frame(BRAND="Relof", class="herbicide", product="2,4-D;piperophos"),
		data.frame(BRAND="Sofit", class="herbicide", product="pretilachlor"),
		data.frame(BRAND=c("Direct", "Tornado", "Weeder"), class="herbicide", product="unknown"),
		data.frame(BRAND="Brodan", class="insecticide", product="chlorpyrifos;fenobucarb"),
		data.frame(BRAND=c("Cymbush", "Magnum", "Magnum 5"), class="insecticide", product="cypermethrin"),
		data.frame(BRAND="Decis R", class="insecticide", product="deltamethrin"),
		data.frame(BRAND=c("Diagran", "Digeran"), class="insecticide", product="diazinon"),
		data.frame(BRAND=c("Etrofolan", "Hytox"), class="insecticide", product="isoprocarb"),
		data.frame(BRAND="Furadan", class="insecticide", product="carbofuran"),
		data.frame(BRAND="Karate", class="insecticide", product="lambda-cyhalothrin"),
		data.frame(BRAND="Lorsban", class="insecticide", product="chlorpyrifos"),
		data.frame(BRAND="Trebon", class="insecticide", product="etofenprox"),
		data.frame(BRAND="Gusathion", class="insecticide", product="azinphos-ethyl"),
		data.frame(BRAND=c("Attack", "Cypro", "Flash", "Norel", "Phenom B", "Syfro", "Sypec", "Vindex"), class="insecticide", product="unknown"),
		data.frame(BRAND="Benlate", class="fungicide", product="benomyl"),
		data.frame(BRAND="Baylucide", class="molluscicide", product="niclosamide"),
		data.frame(BRAND=c("Porsnail", "Snailkill"), class="molluscicide", product="metaldehyde"),
		data.frame(BRAND=c("Metaflow", "Metavate"), class="molluscicide", product="unknown"),
		# liquid fertilizer
		data.frame(BRAND="MRG", class="foliar", product="foliar")
	)
	v <- c("HHCODE", "BRAND", "QTY", "UNIT", "PRICE")
	dp <- rbind(r6[v], r7[v], r8[v])
	dp <- merge(dp[!is.na(dp$BRAND), ], brands, by="BRAND", all.x=TRUE)
	dp <- merge(dp, area, by.x="HHCODE", by.y="hhid")
	dp$hhid <- dp$HHCODE
	# prices are per kg, liter, or package
	# but not if 10 to 45 kg was used of a granular product; these are the price of a bag
	dp$PRICE[(dp$UNIT %in% c("kg", "kgs")) & (dp$QTY >= 10) & (dp$PRICE > 100)] <- NA
	dp$cost <- ifelse(dp$UNIT == "ml", dp$QTY / 1000, dp$QTY) * dp$PRICE / dp$field_size
	for (cl in c("herbicide", "insecticide", "fungicide", "molluscicide")) {
		x <- dp[dp$class == cl, ]
		x <- merge(stats::aggregate(x["product"], x["hhid"], paste_unique), stats::aggregate(x["cost"], x["hhid"], sum, na.action=NULL), by="hhid")
		names(x)[2:3] <- paste0(cl, c("_product", "_cost"))
		d <- merge(d, x, by="hhid", all.x=TRUE)
		used <- !is.na(d[[paste0(cl, "_product")]])
		d[[paste0(cl, "_used")]] <- used
		d[[paste0(cl, "_product")]][!used] <- "none"
		d[[paste0(cl, "_cost")]][!used] <- 0
	}

	## irrigation events. The season started in November 1999
	di <- data.frame(
		hhid = events$FNO,
		date = sprintf("%d-%02d-%02d", ifelse(events$MONTH > 6, 1999L, 2000L), as.integer(events$MONTH), as.integer(events$DAY)),
		irrigation_amount = events$DEPTH20 * 10,
		irrigation_duration = events$DH20APL,
		canal = events$SORSH20 %in% 1:2,
		gravity = events$SORSH20 %in% 1,
		pumped = events$SORSH20 %in% 2:3,
		groundwater = events$SORSH20 %in% 3,
		hours = events$HRPUSE,
		fuel = events$FUELUSE,
		cost = events$TOTCOST + events$OILCOST,
		# fuel was used, but it has no price
		no_price = (events$FUELUSE > 0) & (events$TOTCOST == 0)
	)
	x <- stats::aggregate(di[c("irrigation_amount", "canal", "gravity", "pumped", "groundwater", "hours", "fuel", "cost", "no_price")], di["hhid"], sum, na.rm=TRUE)
	x <- merge(x, stats::aggregate(cbind(irrigation_number=irrigation_duration) ~ hhid, di, length, na.action=NULL), by="hhid")
	x <- merge(x, data.frame(hhid=r10$HHCODE, fee=r10$FEECASHDS, irrigation_source_distance=r10$DISTLAT, lateral_position=tolower(r10$POSITION)), by="hhid", all.x=TRUE)
	x <- merge(x, data.frame(
		hhid = r12$HHCODE,
		soil_texture = c("clay", "sand", "loam", "sandy loam", "clay loam")[r12$SOILTXT],
		groundwater_depth = r12$GWDEPTH,
		well_depth = r12$WELDEPTH,
		rented = r12$PUMPOWN %in% 3
	), by="hhid", all.x=TRUE)
	d <- merge(d, x, by="hhid", all.x=TRUE)

	d$irrigation_source <- ifelse(d$canal > 0, ifelse(d$groundwater > 0, "canal;groundwater", "canal"), "groundwater")
	d$irrigation_lifting <- ifelse(d$gravity > 0, ifelse(d$pumped > 0, "gravity;motorized pump", "gravity"), "motorized pump")
	d$pump_hours <- d$hours
	d$irrigation_fuel <- d$fuel / d$irrigated_area
	d$fuel_cost <- ifelse(d$no_price > 0, NA, d$cost / d$irrigated_area)
	# no fee is paid if there is only groundwater
	d$fee[is.na(d$fee) & (d$canal == 0)] <- 0
	d$pump_rent <- ifelse(d$rented & is.na(d$pump_rent), NA, ifelse(is.na(d$pump_rent), 0, d$pump_rent * d$crop_price / d$field_size))
	d$irrigation_cost <- d$fee + d$fuel_cost + d$pump_rent

	## location, with the centroid and radius (m) of the barangay
	d$adm2[d$hhid %in% c(318, 320)] <- "San Jose"
	d$location[is.na(d$location)] <- "unknown"
	geo <- data.frame(
		location = c("Sicsican Matanda", "Tabakaw", "Calipahan", "Lomboy", "Mabini", "Baloc", "Maligaya", "Tondod", "A. Pascual", "San Mauricio", "San Pedro", "unknown"),
		longitude = c(120.9198, 120.9318, 120.9232, 120.9186, 120.909, 120.8873, 120.8867, 120.9754, 120.9689, 120.9612, 121.0041, 121.0041),
		latitude = c(15.6307, 15.6486, 15.6045, 15.6182, 15.662, 15.6481, 15.6745, 15.721, 15.7009, 15.6894, 15.7744, 15.7744),
		geo_uncertainty = c(1624, 1878, 1107, 539, 1381, 3052, 1980, 1987, 1376, 1827, 11763, 11763),
		geo_source = "https://github.com/faeldon/philippines-json-maps"
	)
	d <- merge(d, geo, by="location", all.x=TRUE)
	d$location[d$location == "unknown"] <- NA

	d$country <- "Philippines"
	d$adm1 <- "Nueva Ecija"
	d$geo_from_source <- FALSE
	d$survey_year <- 2000L
	d$season <- "dry"
	d$crop <- "rice"
	d$irrigated <- TRUE
	d$irrigation_scheme <- "UPRIIS"
	d$trial_id <- paste(d$hhid, d$season, sep="_")
	d$record_id <- as.integer(1:nrow(d))
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_part <- "grain"
	d$yield_isfresh <- TRUE
	d$currency <- "PHP"

	## irrigation events and fertilizer applications
	# days after transplanting (DAT) or sowing (DAS, DAB); DBT is before transplanting
	days <- as.integer(gsub("[^0-9]", "", df$DATEAPP))
	df$DAP <- ifelse(grepl("DBT", df$DATEAPP), -days, days)
	df <- merge(df, d[c("hhid", "planting_method")], by="hhid")
	# days after sowing of transplanted rice
	df$DAP[grepl("DAS", df$DATEAPP) & (df$planting_method == "transplanting")] <- NA
	v <- c("hhid", "DAP", "fertilizer_type", "fertilizer_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer", "S_fertilizer")
	dlong <- carobiner::bindr(di[c("hhid", "date", "irrigation_amount", "irrigation_duration")], df[!is.na(df$DAP), v])
	dlong <- merge(d[c("hhid", "record_id")], dlong, by="hhid")
	dlong$hhid <- NULL

	drop <- c("irrigated_area", "production", "value", "harvest", "pump_rent", "seed", "planting_payment", "weeding_days", "FAM", "EXC", "HIR", "PL",
		"canal", "gravity", "pumped", "groundwater", "hours", "fuel", "cost", "no_price", "fee", "rented", "fuel_cost")
	d <- d[!(names(d) %in% drop)]
	d$hhid <- as.character(d$hhid)

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
