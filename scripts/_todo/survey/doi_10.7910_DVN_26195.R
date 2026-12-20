# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# farming_experience: years of farming reported by the respondent.
# land_type_: land type of the plot as reported (Lowland, Medium, Upland)
# planting_month_, harvest_month_: reported month (year not given)

carob_script <- function(path) {

"
Green Super Rice for the Resource Poor of Asia and Africa (GSR) - Phase 2

1. Assessing the performance of GSR varieties;   2. Initial tracking of seed distribution among farmers of their first harvest;   3. Identify farmers' response and reaction to the performance of GSR varieties;   4. Similar approach will be implemented in Bangladesh as soon as the seeds are available and  5. Monitoring of GSR varieties performance across seasons.
"

	issues <- "
	The survey year of the seasons is not explicit (data collection \"2012\", interviews Jan-Mar 2013). Planting and harvest months are kept as planting_month_ and harvest_month_; planting_date and harvest_date are not set. Confirm the season years with IRRI before building dates.
	yield = prodloc * kgperunit / area (kg/ha of fresh paddy, moisture unknown). Records with unit \"999\" or kgperunit 0 or area 0 have NA yield; there are also 0 production records (kept as 0).
	Fertilizer: product grades taken as N-P2O5-K2O (Philippine labelling) and converted to elemental P and K. N, P, K are NA for farmer x variety x season with a non-kg unit or a product with unknown nutrient content (\"crop giant\", \"foliar\", \"yara\", \"plant care\"). 16-20-0 (ammonium phosphate sulfate) is not in the fertilizer_type vocabulary and is not listed in fertilizer_type (its nutrients are included).
	Variety names are as written by enumerators (e.g. \"RC-18\", \"rc-222\", \"222\", \"112A\", \"112a\"); not harmonized.
	Pesticides, herbicides, labour, power use, crop disposal, credit, household and income tables are not mapped.
	GPS columns in tbl00surveyinfo are empty; no coordinates.
	Very small reported areas give extreme per-ha values (yield up to 25000 kg/ha, N up to 650 kg/ha, e.g. farmer 3436 112A WS on 0.0173 ha); left as computed. Fertilizer for 191 of 687 records is NA (no match or non-kg/unknown product).
	Farmer 3428 plot A1 variety 134 has an exact duplicate record (kept).
	write_files remaining: missing coordinates and yield_moisture; NA yield; out of bounds N_fertilizer; high yield; duplicate record; unknown (new) variable.
	"

	notes <- "
	Household survey (IRRI Social Sciences Division) of 185 rice farmers in 5 municipalities of Laguna, Philippines
	(Famy, Mabitac, Majayjay, Siniloan, Santa Maria), interviewed January-March 2013, on the rice varieties
	grown (including Green Super Rice, GSR, varieties) in the dry (DS) and wet (WS) season.
	One record per farmer x season x parcel x plot x variety from tbl04aricevariety_x (area in ha, production in
	local units (cavan) with the farmer-reported kg per unit, planting/harvest month, price, maturity).
	Location (province, district, village) from tbl00surveyinfo.
	Fertilizer inputs (tbl06matinputs_x, kg per farmer x variety x season) are divided by the total area of that
	farmer x variety x season in tbl04aricevariety_x to get N, P, K in kg/ha.
	The same tables are also in \"GSR_Phase2_Phils data sets_Orlee Velarde.xlsx\" (plus sheet gsr_users, a subset
	of tbl04aricevariety_x for GSR users); the separate tbl*.xlsx files are used.
	Missing: Unreported: yield_moisture, irrigated.
	Not processed: BaselineVarList_GSR.xls: not read. sheet Variable labels: Variable labels for exported data from Access. Observation records are missing from d until this file is standardized.
	Not processed: Project details.xlsx: not read. sheet PROJECT: Title of the Study, ...2, Green Super Rice for the Resource Poor of Asia and Africa (GSR) - Phase 2. Observation records are missing from d until this file is standardized.
	Not processed: tbl01hhinfo_x.xlsx: not read. sheet tbl01hhinfo_x: farmerid, hhmember, relation, age, farmyrs, sex, educyear, primoccup, secoccup, comments. Observation records are missing from d until this file is standardized.
	Not processed: tbl02landholding_x.xlsx: not read. sheet tbl02landholding_x: farmerid, parcel, plot, villageloc, landtype, area, soiltype, salinity_aman, salinity_boro, tenure, irrigsource, areaws, .... Observation records are missing from d until this file is standardized.
	Not processed: tbl03landuse_x.xlsx: not read. sheet tbl03landuse_x: farmerid, parcel, plot, landtype, season, croptype, crop_id, crop, area, prod, prodloc, unit, .... Observation records are missing from d until this file is standardized.
	Not processed: tbl04bdesiredtraits.xlsx: not read. sheet tbl04bdesiredtraits: farmerid, desired01, desired02, desired03, undesired01, undesired02, undesired03, newvariety, newvarietywhy. Observation records are missing from d until this file is standardized.
	Not processed: tbl04breasonsgrowing_x.xlsx: not read. sheet tbl04breasonsgrowing_x: farmerid, variety, season, pos_yield, pos_lodge, pos_pest, pos_taste, pos_grain, pos_price, pos_oth, neg_yield, neg_lodge, .... Observation records are missing from d until this file is standardized.
	Not processed: tbl05cropdisposal_x.xlsx: not read. sheet tbl05cropdisposal_x: farmerid, season, variety, totalprod, sold, salevalue, seeds, feeds, payment, food, futureuse, otheruses, .... Observation records are missing from d until this file is standardized.
	Not processed: tbl06laborinput_x.xlsx: not read. sheet tbl06laborinput_x: farmerid, salineaffected, season, ricevar, laborinput, specify, gender, famlyno, famlyday, famlyhr, hiredno, hiredday, .... Observation records are missing from d until this file is standardized.
	Not processed: tbl06poweruse_x.xlsx: not read. sheet tbl06poweruse_x: farmerid, salineaffected, ricevar, poweruse, season, hireowned, unit, dayshour, pricerent, cost, cropshr, cropshrdenom, .... Observation records are missing from d until this file is standardized.
	Not processed: tbl07gsrvarieties_x.xlsx: not read. sheet tbl07gsrvarieties_x: farmerid, farmertype, farmer, village, gsrvar, amount, transaction, payment, xchgvar, xchgamt, area. Observation records are missing from d until this file is standardized.
	Not processed: tbl08afarmnonfarmlabor_x.xlsx: not read. sheet tbl08afarmnonfarmlabor_x: farmerid, season, activitytype, worktype, hhmembers, workplace, daysworked, kindpayment, cashpayment, comments. Observation records are missing from d until this file is standardized.
	Not processed: tbl08banimalsales_x.xlsx: not read. sheet tbl08banimalsales_x: farmerid, items, unit, quantity, price, salevalue, whosold, comments. Observation records are missing from d until this file is standardized.
	Not processed: tbl08cotherincome_x.xlsx: not read. sheet tbl08cotherincome_x: farmerid, incomesource, qty, price, male, female, both, comments. Observation records are missing from d until this file is standardized.
	Not processed: tbl08seedsource_x.xlsx: not read. sheet tbl08seedsource_x: farmerid, season, variety, quantity, unitperkg, source, cost, xchgdvar. Observation records are missing from d until this file is standardized.
	Not processed: tbl09asset.xlsx: not read. sheet tbl09asset: farmerid, asset_type, asset, qty, unit, presentvalue, yearacqrd. Observation records are missing from d until this file is standardized.
	Not processed: tbl09credit_x.xlsx: not read. sheet tbl09credit_x: farmerid, season, itemborrowed, source, loanterm, amountkind, unit, amountcash, paymentcash, paymentharvest, unitperkg. Observation records are missing from d until this file is standardized.
	Not processed: tbl10training_x.xlsx: not read. sheet tbl10training_x: farmerid, training, trainingmo, duration, whoprovided, whoattended. Observation records are missing from d until this file is standardized.
	Yield is farmer-reported production (fresh paddy) per reported area
	"

	uri <- "doi:10.7910/DVN/26195"
	group <- "survey"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "IRRI",
		publication = NA,
		project = "Green Super Rice (GSR)",
		design = "household survey; 185 farmers in Laguna",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6",
		carob_completion = 50,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "tbl00surveyinfo.xlsx"]
	f4 <- ff[basename(ff) == "tbl04aricevariety_x.xlsx"]
	f6 <- ff[basename(ff) == "tbl06matinputs_x.xlsx"]
	fHh <- ff[basename(ff) == "tbl01hhinfo_x.xlsx"]

	r1 <- carobiner::read.excel(f1)
	r <- carobiner::read.excel(f4)
	r2 <- carobiner::read.excel(f6)
	rHh <- carobiner::read.excel(fHh, col_types="text")

	area <- as.numeric(r$area)
	area[area == 0] <- NA
	kgu <- as.numeric(r$kgperunit)
	kgu[r$unit == "kg"] <- 1
	kgu[kgu == 0 | !(r$unit %in% c("cav", "kg"))] <- NA

	d <- data.frame(
		hhid = as.character(r$farmerid),
		field_id = paste(r$parcel, r$plot, sep="-"),
		season = ifelse(r$season == "DS", "dry", "wet"),
		land_type_ = r$landtype,
		variety = trimws(r$ricevar),
		variety_type = ifelse(r$mvtv == "MV", "improved", "landrace"),
		planting_method = ifelse(r$cem == "TPR", "transplanting", "direct seeding"),
		field_size = area,
		yield = as.numeric(r$prodloc) * kgu / area,
		planting_month_ = r$plantmonth,
		harvest_month_ = r$harvestmonth,
		maturity_days = as.numeric(r$maturity),
		crop_price = as.numeric(r$prodprice),
		currency = "PHP"
	)
	i <- match(d$hhid, as.character(r1$farmerid))
	d$country <- "Philippines"
	d$adm1 <- "Laguna"
	d$adm2 <- r1$district[i]
	d$location <- r1$village[i]

	## fertilizer, kg per farmer x variety x season, divided by the area of that combination
	f <- r2[r2$matinputs == "Fertilizer", ]
	f$specify <- tolower(trimws(f$specify))
	npk <- data.frame(
		specify = c("urea", "46-0-0", "14-14-14", "ammonium sulfate", "21-0-0", "16-20-0"),
		ftype = c("urea", "urea", "NPK", "DAS", "DAS", "NP"),
		N = c(46, 46, 14, 21, 21, 16), P = c(0, 0, 14, 0, 0, 20) * 0.4364, K = c(0, 0, 14, 0, 0, 0) * 0.8301,
		S = c(0, 0, 0, 24, 24, 0)
	)
	f <- merge(f, npk, by="specify", all.x=TRUE)
	q <- as.numeric(f$quantity)
	q[f$unit != "kg"] <- NA
	f$key <- paste(f$farmerid, trimws(f$ricevar), f$season)
	agg <- do.call(rbind, lapply(split(f, f$key), function(x) {
		qx <- as.numeric(x$quantity)
		qx[x$unit != "kg" | is.na(x$N)] <- NA
		ft <- unique(na.omit(x$ftype))
		data.frame(key = x$key[1],
			N = sum(qx * x$N / 100), P = sum(qx * x$P / 100), K = sum(qx * x$K / 100), S = sum(qx * x$S / 100),
			fertilizer_type = if (length(ft) > 0) paste(sort(ft), collapse="; ") else NA)
	}))
	d$key <- paste(d$hhid, d$variety, r$season)
	a <- tapply(d$field_size, d$key, sum, na.rm=TRUE)
	agg$area <- as.vector(a[agg$key])
	agg$area[agg$area == 0] <- NA
	j <- match(d$key, agg$key)
	d$N_fertilizer <- agg$N[j] / agg$area[j]
	d$P_fertilizer <- agg$P[j] / agg$area[j]
	d$K_fertilizer <- agg$K[j] / agg$area[j]
	d$S_fertilizer <- agg$S[j] / agg$area[j]
	d$fertilizer_type <- agg$fertilizer_type[j]
	d$key <- NULL

	d$trial_id <- paste(d$hhid, d$field_id, d$season, d$variety, sep="_")
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$crop <- "rice"
	d$yield_part <- "grain"
	d$yield_isfresh <- TRUE
	geo <- data.frame(
		adm2 = c("Famy", "Mabitac", "Majayjay", "Siniloan", "Santa Maria"),
		latitude = c(14.439, 14.427, 14.145, 14.420, 14.472),
		longitude = c(121.448, 121.427, 121.472, 121.446, 121.423)
	)
	d <- merge(d, geo, by="adm2", all.x=TRUE)
	d$geo_from_source <- FALSE
	d <- unique(d)

	rRespondent <- rHh[tolower(trimws(rHh$relation)) %in% "respondent", ]
	dHh <- unique(data.frame(
		hhid = as.character(rRespondent$farmerid),
		age = as.numeric(rRespondent$age),
		sex = tolower(trimws(rRespondent$sex)),
		education_years = as.numeric(rRespondent$educyear),
		farming_experience = as.numeric(rRespondent$farmyrs)
	))
	dHh <- dHh[!is.na(dHh$hhid), ]
	repeated <- duplicated(dHh$hhid) | duplicated(dHh$hhid, fromLast=TRUE)
	d <- merge(d, dHh[!repeated, ], by="hhid", all.x=TRUE, sort=FALSE)
	d$trial_id <- make.unique(d$trial_id)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
