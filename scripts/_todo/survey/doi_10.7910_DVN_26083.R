# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# land_prep_labour: land preparation labour (person-days/ha).
# crop_amount_home_consumption: paddy kept for household consumption (kg per parcel).
# crop_amount_kept_for_seed: paddy set aside as seed (kg per parcel).
# crop_amount_stored: paddy reported as stored (kg per parcel).
# cavan_weight_: kilograms per cavan at harvest (KGCAV), used by the data providers to convert cavans to kg

carob_script <- function(path) {

"Central Luzon Loop Survey (2011-2012)

The objective of the study is to monitor the changes in rice farming in the major rice producing area of the Philippines - the Central Luzon region, which is called as the 'rice bowl of the Philippines.'"

	issues <- "
	No coordinates or admin names in the data. Dataset metadata only lists Bulacan, Nueva Ecija, Pampanga, Tarlac, Pangasinan and La Union. HHCODE first digit (1-6) may be a province/village code; verify with IRRI (not in coding manual) before georeferencing.
	Very high yields: HHCODE 227/1 (0.1 ha, 11200 kg/ha), 239/1, 239/2, 247/1, 263/1 (9040-9605). Max N 484 kg/ha; P and K up to 105 and 128 kg/ha. Check FSIZE.
	Parcels with an inorganic product lacking nutrient content (TOT_N empty: brand names, foliars) or an unnamed product with kg applied get NA for N/P/K rather than an underestimate.
	e.g. FOLIAR, GROW BEST, ORIME EZ, PUERSA without nutrient content. A \"FUNGICIDE\" row in the Fertilizer sheet is ignored.
	soil_type kept as recorded (clay, clay loam, sandy loam, \"Mestisong galas\", ...); not mapped to soil_texture.
	Farm Char has 84 parcel records without a Production record (maize, fallow, onion, squash, vegetables, and rice parcels (216, 222, SL8, ...); 2012 dry season has 159 Farm Char vs 90 Production records). Not included; check whether dry-season rice production is missing from the Production sheet.
	Varieties are mostly bare numbers (e.g. 216, 222, 160), possibly NSIC Rc numbers; not expanded. Several records list multiple varieties.
	Seeds QTYSEED has text \"150 bundles\"; SEEDSRC has \"-1100\"; not cleaned.
	yield_moisture unknown (rough rice at harvest; KGCAV, kg per cavan, varies between records).
	Not processed: harvest and threshing labour and costs, output shares (thresher/harvester/landlord), seed quantity (Seeds QTYSEED, unit not given), Farm Char rents/irrigation costs, organic fertilizer amounts.
	write_files: missing longitude/latitude/geo_from_source; unknown variable cavan_weight_; invalid fertilizer_type terms 0-0-17, 16-20-0, 17-0-0, 17-0-17, 25-0-0 and brand names (crop giant, foliar, grow best, harvester, ...); invalid OM_type terms organic, sinunog na ipa (burnt rice hull) (no terminag term; 16-20-0 is ammonium phosphate sulfate).
	"

	notes <- "
	Costs are in PHP per hectare. Labour is in person-days per hectare.
	Budget joins require a unique parcel and matching reported area. Unmatched totals are missing.
	IRRI SSD Central Luzon Loop Survey, 2011 wet season (SEASON 1) and 2012 dry season (SEASON 2). One workbook with 9 sheets; coding manual in \"Central Luzon Coding Manual.xlsx\".
	Unit of record is the Production sheet (rice only): household (HHCODE) x season x parcel (PARNO); keys are unique there.
	yield = PRODNKG / FSIZE. PRODNKG is total rough rice (palay) in kg at harvest (cavans x KGCAV, kg per cavan at harvest); FSIZE is area planted (ha).
	Farm Char is matched on key + FSIZE (some keys are duplicated there, e.g. two different parcels both coded PARNO 1), else on key only.
	IRRTYPE: \"Irrigated\" = gravity irrigation system (manual lists gravity irrigation expenses), \"Pump\" = pump irrigation, \"Rainfed\".
	Fertilizer: TOT_N is kg N on the parcel; TOT_P and TOT_K are already elemental P and K (checked: TOT_P = QTYKG * P% / 2.29, TOT_K = QTYKG * K% / 1.2051). Summed over inorganic applications and divided by FSIZE.
	N/P/K = 0 for parcels whose only fertilizer record is \"no operation\" (or organic only).
	planting_method from Crop Estab activities (TRANSPLANTING / DIRECT SEEDING); no dates in Crop Estab for this round.
	sex and age are of the household head (HHInfo, collected in the 2011 wet season round only).
	date is the survey YEAR of the season record (not a planting or harvest date).
	Not processed: Read Me.txt: not read. columns: These publications are compiled publications of Central Luzon Loop Survey conducted on the following time series:. Observation records are missing from d until this file is standardized.
	"

	uri <- "doi:10.7910/DVN/26083"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=4, minor=2,
		data_organization = "IRRI",
		publication = "https://doi.org/10.1371/journal.pone.0136562",
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = NA,
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6",
		carob_completion = 50,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Central Luzon Loop 2011-12.xlsx"]

	r1 <- carobiner::read.excel(f, sheet="Production", skip=1)
	r2 <- carobiner::read.excel(f, sheet="Farm Char", skip=1)
	r3 <- carobiner::read.excel(f, sheet="Fertilizer", skip=1)
	r4 <- carobiner::read.excel(f, sheet="Crop Estab", skip=1)
	r5 <- carobiner::read.excel(f, sheet="Seeds", skip=1)
	r6 <- carobiner::read.excel(f, sheet="HHInfo", skip=1, na=c("", "no data"))

	rLand <- carobiner::read.excel(f, sheet="Land Prep", skip=2, col_types="text")
	rCare <- carobiner::read.excel(f, sheet="Crop Care", skip=2, col_types="text")
	rSeed <- carobiner::read.excel(f, sheet="Seeds", skip=2, col_types="text")

	key <- function(r) paste(r$YEAR, r$SEASON, r$HHCODE, r$PARNO, sep="_")
	r1$id <- key(r1)
	r2$id <- key(r2)
	r3$id <- key(r3)
	r4$id <- key(r4)
	r5$id <- key(r5)

	d <- data.frame(
		hhid = as.character(r1$HHCODE),
		field_id = as.character(r1$PARNO),
		date = as.character(r1$YEAR),
		season = c("wet", "dry")[r1$SEASON],
		country = "Philippines",
		crop = "rice",
		variety = trimws(r1$VARIETY),
		field_size = r1$FSIZE,
		yield = r1$PRODNKG / r1$FSIZE,
		yield_part = "grain",
		cavan_weight_ = r1$KGCAV,
		crop_price = r1$PRICE,
		crop_amount_sold = r1$SOLDKG,
		currency = "PHP"
	)

	## parcel characteristics
	i <- match(paste(r1$id, r1$FSIZE), paste(r2$id, r2$FSIZE))
	j <- match(r1$id, r2$id)
	i[is.na(i)] <- j[is.na(i)]
	irr <- trimws(r2$IRRTYPE[i])
	d$irrigated <- irr != "Rainfed"
	d$irrigation_source <- as.vector(c(Irrigated="canal", Pump="unknown", Rainfed="none")[irr])
	d$irrigation_lifting <- as.vector(c(Irrigated="gravity", Pump="motorized pump", Rainfed=NA)[irr])
	d$land_tenure <- tolower(trimws(r2$TENURE[i]))
	d$soil_type <- trimws(r2[["SOIL TYPE"]][i])

	## fertilizer
	brand <- toupper(trimws(r3$BRAND))
	organic <- brand %in% c("ORGANIC", "SINUNOG NA IPA")
	inorg <- r3$ACTIVTY %in% "FERTILIZER APPLICATION" & !organic & !(brand %in% "FUNGICIDE")
	# unnamed product with kg applied but TOT_N = 0: nutrient content unknown
	totN <- r3$TOT_N
	totN[is.na(brand) & !is.na(r3$QTYKG) & r3$QTYKG > 0] <- NA
	fN <- tapply(totN[inorg], r3$id[inorg], sum)
	fP <- tapply(r3$TOT_P[inorg], r3$id[inorg], sum)
	fK <- tapply(r3$TOT_K[inorg], r3$id[inorg], sum)
	d$N_fertilizer <- as.vector(fN[r1$id]) / d$field_size
	d$P_fertilizer <- as.vector(fP[r1$id]) / d$field_size
	d$K_fertilizer <- as.vector(fK[r1$id]) / d$field_size
	d$P_fertilizer[is.na(d$N_fertilizer)] <- NA
	d$K_fertilizer[is.na(d$N_fertilizer)] <- NA
	nofert <- r1$id %in% r3$id[r3$ACTIVTY %in% "no operation" | organic] & !(r1$id %in% r3$id[inorg | r3$ACTIVTY %in% "no data"])
	d$N_fertilizer[nofert] <- 0
	d$P_fertilizer[nofert] <- 0
	d$K_fertilizer[nofert] <- 0

	ftype <- rep("unknown", length(brand))
	ftype[is.na(brand)] <- NA_character_
	ftype[brand %in% c("UREA", "46-0-0")] <- "urea"
	ftype[brand %in% c("AMMONIUM SULFATE", "21-0-0")] <- "DAS"
	ftype[brand %in% c("0-0-60", "M. POTASH")] <- "KCl"
	ftype[grepl("^[1-9][0-9]*-[1-9][0-9]*-0$", brand)] <- "NP"
	ftype[grepl("^[1-9][0-9]*-[1-9][0-9]*-[1-9][0-9]*", brand)] <- "NPK"
	ok <- inorg & !is.na(ftype)
	ft <- tapply(ftype[ok], r3$id[ok], function(x) paste(unique(x), collapse=";"))
	d$fertilizer_type <- as.vector(ft[r1$id])
	d$fertilizer_type[nofert] <- "none"
	omtype <- rep("unknown", length(brand))
	omtype[brand %in% "SINUNOG NA IPA"] <- "biochar"
	om <- tapply(omtype[organic], r3$id[organic], function(x) paste(unique(x), collapse=";"))
	d$OM_type <- as.vector(om[r1$id])

	## crop establishment
	act <- toupper(trimws(r4$ACTIVITY))
	pm <- as.vector(c("TRANSPLANTING"="transplanting", "DIRECT SEEDING"="direct seeding")[act])
	pm <- tapply(pm[!is.na(pm)], r4$id[!is.na(pm)], function(x) paste(sort(unique(x)), collapse=";"))
	d$planting_method <- as.vector(pm[r1$id])

	d$seed_source <- trimws(r5$SEEDSRC[match(r1$id, r5$id)])

	## household head
	h <- r6[tolower(trimws(r6[["HOUSEHOLD MEMBER"]])) %in% "head", ]
	k <- match(r1$HHCODE, h$HHCODE)
	d$sex <- as.vector(c(M="male", F="female")[toupper(trimws(h$SEX[k]))])
	d$age <- as.numeric(h$AGE[k])

	d$latitude <- 15.4828
	d$longitude <- 120.7120
	d$geo_from_source <- FALSE
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	# Codebook expenses are PHP per parcel. Labour is recorded in person-days.
	sum_reported <- function(x) {
		if (all(is.na(x))) return(NA_real_)
		sum(x, na.rm=TRUE)
	}
	number_reported <- function(x) {
		x <- trimws(as.character(x))
		x[x %in% c("", "-99", "none", "no data", "GAMA",
			"INCLUDED IN 1 CAN TO BE PAID FOR SPRAYING WEEDICIDE")] <- NA_character_
		as.numeric(x)
	}
	row_total <- function(r, columns) {
		x <- vapply(r[columns], number_reported, numeric(nrow(r)))
		total <- rowSums(x, na.rm=TRUE)
		total[rowSums(!is.na(x)) == 0] <- NA_real_
		total
	}
	# Require a unique production parcel with the same reported area.
	budget_key <- function(r) {
		paste(r$YEAR, as.character(r$SEASON), trimws(r$HHCODE), trimws(r$PARNO),
			round(number_reported(r$FSIZE), 4), sep="_")
	}
	prod_key <- budget_key(r1)
	ambiguous <- duplicated(prod_key) | duplicated(prod_key, fromLast=TRUE)
	prod_key[ambiguous] <- NA_character_
	parcel_total <- function(r, x) {
		totals <- tapply(x, budget_key(r), sum_reported)
		unname(totals[prod_key])
	}
	person_days <- c("FAMMAN", "EXCHMAN", "HIREDMAN", "PLMAN")
	land_expense <- row_total(rLand, c("WAGE", "RENTAL", "FUECST", "OTHCST"))
	care_activity <- tolower(trimws(rCare[["ACTIVTY1"]]))
	care_cost <- number_reported(rCare$COST)
	care_wage <- number_reported(rCare$WAGE)
	care_total <- function(x, activity) {
		i <- which(care_activity %in% activity)
		parcel_total(rCare[i, ], x[i]) / d$field_size
	}
	d$land_prep_cost <- parcel_total(rLand, land_expense) / d$field_size
	d$land_prep_labour <- parcel_total(rLand, row_total(rLand, person_days)) / d$field_size
	d$fertilizer_cost <- parcel_total(r3, number_reported(r3$FERCOST)) / d$field_size
	d$seed_cost <- parcel_total(rSeed, number_reported(rSeed$SEEDVAL)) / d$field_size
	d$herbicide_cost <- care_total(care_cost, "herbicide application")
	d$herbicide_app_cost <- care_total(care_wage, "herbicide application")
	d$insecticide_cost <- care_total(care_cost, "insecticide application")
	d$insecticide_app_cost <- care_total(care_wage, "insecticide application")
	d$crop_amount_home_consumption <- number_reported(r1$HOMEKG)
	d$crop_amount_kept_for_seed <- number_reported(r1$SEEDKG)
	d$crop_amount_stored <- number_reported(r1$STOREKG)
	d$weeding_labour <- care_total(row_total(rCare, person_days), "handweeding")
	d$weeding_labour_cost <- care_total(care_wage, "handweeding")

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
