# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# farm_number: number of the farm, the same in the 1974 and 1976 surveys
# land_rent: rent paid for the land, in kind and in cash (currency/ha)
# crop_amount_seed: amount of the harvest kept or used as seed (kg)
# crop_amount_labour: amount of the harvest paid to the harvesters and threshers (kg)

## NEW VALUES
# insecticide_product: endrin

carob_script <- function(path) {

"
Terminal Survey - Anatomy of Peasant Economy

The project 'Anatomy of Peasant Economy' seeks to document the production, income-expenditure, and saving-investment activities of rural households .
"

	issues <- "
	The codes of fertilizers and pesticides are in an appendix that is not available; they were read as abbreviations of brands.
	Pesticide codes without a known active ingredient are unknown: ERAD, LUID, PARA, POSP, PROS, SENI and TUBB.
	The dry season is in 1976, but it is not said if this is before or after the wet season.
	The meaning of SBR and SBE in the tenure codes is not known; these tenures are missing.
	Household 512 has the same harvest, shares and price in both seasons.
	Very low harvests in the wet season were kept: household 241 (105 kg/ha), 312 (302), 449 (353) and 24 (403).
	The columns of the household sheet do not fit together; see the notes.
"

	notes <- "
	1976 survey of all households of Tubuan village; only the parcels with rice are used.
	It repeats the survey of 1974 (doi:10.7910/DVN/26316). Household codes changed; the farm numbers did not.
	The household codes are like those of 1995 and 1996 (doi:10.7910/DVN/26322 and 26323).
	Debts were recorded until December 1976; the dry season is assumed to be the one before that, harvested in 1976.
	Planting and harvest dates are the year of the season.
	1 cavan is 42 kg: the costs sheet has the harvest in kg and the inputs sheet has the seed in kg.
	Harvests are gross, before the shares of harvesters, threshers and land owners are paid.
	The seed rate is the amount of the harvest that was used as seed; it is the same as the seed in the inputs sheet.
	Inputs, labour and costs are for the wet season, by household; all parcels of a household have the same amount per ha.
	The inputs of households 91, 478 and 479 are for a larger area than that of the parcels with a harvest.
	COMP is 14-14-14, T162 is 16-20-0 and SULP is ammonium sulfate; the costs fit with the 1975 prices (doi:10.7910/DVN/26921).
	P and K are from the grades (P2O5 and K2O). Ammonium sulfate has 21% N and 24% S.
	Household 26 has a cost of fertilizer, but no product or amount.
	Costs of 0 are missing values if the input was used.
	Labour cost is for hired labour and includes the harvest share. It is missing if it is lower than the value of that share.
	Equipment cost is the hired capital of the costs sheet.
	Land rent is the share of the land owner times the price of rice.
	Missing prices for the wet season are from the costs sheet.
	Household 364 (wet) is only in the costs sheet; its harvest and rent are from that sheet.
	Household 101 is a copy of the 1974 data (household 102 in doi:10.7910/DVN/26316); it is not used.
	Urea of household 261 (3500 kg) is 350 kg and the fertilizer cost of household 236 (72.4) is 724, as the prices show.
	The dry season harvest of household 261, parcel 3, is 27.6 cavans and not 17.6, as the shares show.
	The irrigation cost of household 85 is for 2.25 ha; the part for its 0.25 ha of rice was used.
	Wet season seed of household 342 is 0.08 cavan and not 0.8, as the shares and the inputs show.
	Parcel numbers of households 71, 95, 261 and 517 were corrected.
	Variety C4-37 is C4-137, C4 green is C4-63G, and glutinous rice is Malagkit.
	Age of the household head: only up to household 241; after that the ages are in the wrong rows. This was checked with the ages in 1974.
	Sex and education: only if the two columns with the member numbers agree.
	NOT PROCESSED
	Records without harvest data: household 398 (wet) and 342 (dry).
	Crop duration; almost all households have the same number (121.8 days).
	Labour by operation, wages by operation, and rents of tractors and animals; labour by hectare in LabUse76.
	Amounts of pesticide, because the concentration is not known. Costs of fuel and fungicide.
	Damage reported as infected (household 480).
	Assets, land holdings, gama contracts, other income, debts and other household members.
"

	uri <- "doi:10.7910/DVN/26317"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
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

	f <- ff[basename(ff) == "Tubuan_1976.xls"]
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

	r1 <- read_sheet("ProdnWs76", 4)
	r2 <- read_sheet("ProdnDs76", 4)
	r3 <- read_sheet("CRetWs76", 4)
	# two header rows
	r4 <- carobiner::read.excel(f, sheet="CurrWs76", skip=6, col_names=FALSE, col_types="text", na=".")
	names(r4) <- c("hhid", "FNO", "YEAR", "SEASON", "FERTKD", "FERTKG", "INSTKD", "INSTML", "INSTKG", "HERBKD", "HERBML", "HERBKG", "SEEDKG", "GASL")
	r4 <- r4[!is.na(r4$hhid), ]
	r5 <- read_sheet("FamWs76", 4)
	r6 <- read_sheet("HiredWs76", 4)
	r7 <- read_sheet("ExchWs76", 4)
	r8 <- read_sheet("PowerWs76", 4)
	r9 <- read_sheet("HHold76", 3)

	# without a crop in the dry season
	r2 <- r2[r2$AREA != "no dry", ]
	# a copy of the data for 1974
	r1 <- r1[r1$hhid != "101", ]
	r2 <- r2[r2$hhid != "101", ]
	# second parcels with number 1
	r1$PAR[duplicated(r1[c("hhid", "PAR")])] <- "2"
	# numbers of the wet season
	i <- r2$hhid == "517"
	r2$PAR[i] <- unname(c("1"="2", "2"="1")[r2$PAR[i]])
	i <- r2$hhid == "261" & r2$PAR == "2"
	r2$PAR[i] <- "3"
	r2$PRODN[i] <- "27.6"
	r1$SEEDS[r1$hhid == "342"] <- "0.08"
	# seed that is only in the inputs sheet
	seed <- r4[!is.na(r4$SEEDKG), ]
	i <- which(is.na(r1$SEEDS) & r1$hhid %in% c("236", "379"))
	r1$SEEDS[i] <- as.character(as.numeric(seed$SEEDKG[match(r1$hhid[i], seed$hhid)]) / kg_cavan)
	r3$FERTC[r3$hhid == "236"] <- "724"
	# for 2.25 ha, but there is 0.25 ha with rice
	i <- r3$hhid == "85"
	r3$IRIG[i] <- as.character(as.numeric(r3$IRIG[i]) * 0.25 / 2.25)
	r4$FERTKG[r4$hhid == "261" & r4$FERTKD %in% "UREA"] <- "350"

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
			rent = as.numeric(r$LLORD) * kg_cavan,
			name = tolower(gsub("[ .-]", "", r[["VAR."]])),
			damage = tolower(r$DAMAGE),
			crop_price = as.numeric(r$PRICE) / kg_cavan
		)
	}
	# the text of the damage is in two columns
	i <- which(r1$DAMAGE == "due to")
	r1$DAMAGE[i] <- r1[[21]][i]
	d <- rbind(production(r1, "wet"), production(r2, "dry"))
	d <- d[!is.na(d$yield), ]

	# household that is only in the costs sheet (harvest and price in kg)
	x <- r3[r3$hhid == "364", ]
	x <- data.frame(hhid=x$hhid, farm_number=x$FNO, season="wet", field_id="1", field_size=as.numeric(x$AREA),
		yield=as.numeric(x$TOTPROD), rent=as.numeric(x$LANDRNT) / as.numeric(x$PRICE))
	d <- carobiner::bindr(d, x)

	## varieties
	varieties <- c(ir26="IR26", ir28="IR28", ir32="IR32", ir1514="IR1514", ir1516="IR1516", ir1561="IR1561", "ir26+32"="IR26;IR32",
		c4="C4", c437="C4-137", c4137="C4-137", c4green="C4-63G", binicol="Binicol", intan="Intan", malagkit="Malagkit", glrice="Malagkit")
	d$variety <- unname(varieties[d$name])

	## crop damage
	leafhopper <- grepl("leafhopper", d$damage)
	tungro <- grepl("tungro", d$damage)
	d$stress <- NA
	d$stress[leafhopper] <- "pests"
	d$stress[tungro] <- "disease"
	d$stress[leafhopper & tungro] <- "disease;pests"
	d$stress[grepl("flood", d$damage)] <- "flood"
	d$stress[grepl("rats", d$damage)] <- "rodents"
	d$pest_species <- ifelse(leafhopper, "jassid", NA)
	d$disease <- ifelse(tungro, "rice tungro", NA)

	## costs of the household (wet season)
	dh <- data.frame(
		hhid = r3$hhid,
		price = as.numeric(r3$PRICE),
		seed_cost = as.numeric(r3$SEEDC),
		fertilizer_cost = as.numeric(r3$FERTC),
		insecticide_cost = as.numeric(r3$INSTC),
		herbicide_cost = as.numeric(r3$HERBC),
		irrigation_cost = as.numeric(r3$IRIG),
		labour_cost = as.numeric(r3$LHIR),
		equipment_cost = as.numeric(r3$CHIR)
	)
	# the area of the parcels, or a larger area that is the same in the labour and costs sheets
	x <- d[d$season == "wet", ]
	dh <- merge(dh, stats::aggregate(x["field_size"], x["hhid"], sum), by="hhid")
	names(dh)[names(dh) == "field_size"] <- "input_area"
	area <- c("91"=8.5, "478"=1.5, "479"=3.9)
	dh$input_area[match(names(area), dh$hhid)] <- area
	# value of the share of the harvesters. Household 437 has a cost that is ten times too high
	x$share <- x$crop_amount_labour * x$crop_price
	x <- stats::aggregate(x["share"], x["hhid"], sum_na)
	x <- x$share[match(dh$hhid, x$hhid)]
	dh$labour_cost[which(dh$labour_cost < x | dh$hhid == "437")] <- NA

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
	dh$OM_used <- FALSE
	dh$OM_type <- "none"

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
	pest <- rbind(data.frame(hhid=r4$hhid, code=r4$INSTKD), data.frame(hhid=r4$hhid, code=r4$HERBKD))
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

	## labour (days)
	days <- function(r, suffix) {
		v <- paste0(c("SEED", "DIKE", "ROTA", "PLOW", "HARR", "TRANS", "FERT", "CHEM", "WEED", "HARV", "THRE", "HVTH", "IRRI", "HAUL", "DRY", "OTHE"), suffix)
		v <- c(v, "WDGAM", "GAMHV")
		x <- sapply(r[intersect(v, names(r))], as.numeric)
		weed <- colnames(x) %in% c(paste0("WEED", suffix), "WDGAM")
		data.frame(hhid=r$hhid, days=rowSums(x, na.rm=TRUE), weeding=rowSums(x[, weed, drop=FALSE], na.rm=TRUE))
	}
	x <- rbind(
		data.frame(type="plot_labour_hh", days(r5, "F")),
		data.frame(type="plot_labour_exchange", days(r7, "X")),
		data.frame(type="plot_labour_hired", days(r6, "H"))
	)
	for (type in unique(x$type)) {
		y <- x[x$type == type, ]
		dh[[type]] <- y$days[match(dh$hhid, y$hhid)]
	}
	dh$hired_labour <- dh$plot_labour_hired > 0
	x <- stats::aggregate(x[c("days", "weeding")], x["hhid"], sum)
	names(x) <- c("hhid", "labour", "weeding_labour")
	dh <- merge(dh, x, by="hhid", all.x=TRUE)

	# all tractors have the code of a big tractor, but the rents are for hand tractors
	tractor <- r8$hhid[which(as.numeric(r8$LANDTRAC) > 0)]
	animal <- r8$hhid[r8$CARA %in% "1"]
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

	## head of the household. MEMID and AGE were sorted in another way than ID, SEX and YRSCH
	x <- r9[r9$MEMID %in% "00", ]
	x <- data.frame(
		hhid = x$hhid,
		is_head = TRUE,
		sex = ifelse(x$ID %in% "00", unname(c(Fe="female", Ma="male")[x$SEX]), NA),
		age = as.numeric(x$AGE76),
		education_years = as.numeric(ifelse(x$ID %in% "00", x$YRSCH, NA)),
		hh_size = as.integer(table(r9$hhid)[x$hhid])
	)
	# the ages are in the wrong rows
	x[as.numeric(x$hhid) > 241, c("is_head", "sex", "age", "education_years")] <- NA
	d <- merge(d, x, by="hhid", all.x=TRUE)

	d$survey_year <- 1976L
	d$planting_date <- "1976"
	d$harvest_date <- "1976"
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
	d[c("input_area", "tenure", "rent", "price", "name", "damage")] <- NULL

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
