# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# threshing_method: how the crop was threshed; manual, mechanized (checked: harvest_method)
# threshing_cost: cost of machine threshing, currency/ha (checked: harvest_cost)
# lodging_perc: part of the plot that had lodging, % (checked: stalk_lodging, root_lodging)
# residue_price: price of the straw, currency/kg (as in the STRASA surveys)

carob_script <- function(path) {

"
Data on identifying sustainable wheat productivity drivers in Nepal's Terai

The objective of this survey was to identify the major wheat productivity and profitability drivers in Nepal Terai. Nepal Terai is considered as the part of Indo-Gangetic Basin and its the major cereal production domain in Nepal. In year 2016, immediately following the wheat harvest, this survey was conducted. A total of 10 districts were purposively selected for the survey based on the highest wheat acreage. In each district, a total of five sub-districts were further selected purposively based on the highest wheat acreage. In each sub-districts (or village development committees: VDCs) a total of 10 wheat producing farms were selected randomly from the farmers name list provided by the village level administrative authorities. The overall sampling frame consists of 10 samples from each VDC x 5 sub-districts (VDCs) in each district x 10 districts in Nepal Terai = 500 samples. Moreover, in order to check the farmers self reported yield, 50% farmers largest plots were selected for the crop cuts and the crop cuts data are also available with this dataset. These crop cuts were conducted prior to the survey, during the time when farmers harvest their wheat crop. Farmers may have multiple plots and asking the data from each plot may reduce the data quality. Therefore, to increase the precision and collect the quality data, farmers inputs (e.g., seed, fertilizer, weed management practices, varieties, sowing time, harvesting time, and other crop management practices), and outputs were asked only for largest plot. Data were collected through a direct farm visit and paper-based survey was deployed. The details of the questions asked, codebook, their description, meta-data, and data can be found in this dataset.
"

issues <- "
	Tillage code 5 is both 'power tiller operator' and 'surface seeding' in the codebook; left NA (11 plots).
	The 'other' fertilizer (28 plots, 1 to 10 kg) is not named; fertilizer_type has 'unknown'.
	In some crop cuts the grain is more than 60% of the total biomass, which is not likely; kept as reported.
	The number of labourers per activity is assumed to be in person-days.
	39 households have longitude or latitude typing errors; corrected with the other households of the village committee.
"

notes <- "
	One record for each household, with the management of its largest wheat plot in 2015/16.
	yield is the harvest of the plot reported by the farmer. The long table has the crop cuts of 250 of these plots.
	This is as in the rice survey of 2016 (hdl:11529/10968) and later surveys (hdl:11529/10549035).
	Crop cuts have two quadrats (rep) of 10 m2, with the moisture of the grain and the total fresh biomass.
	Areas were in kattha (30 per ha, as in the data).
	Dates are in the Nepali calendar; converted with the first day of each month (1 Baisakh 2073 = 13 April 2016).
	Three harvest dates in month 1 of 2072 are in 2073, and one in month 2 of 2073 is in month 1 (see harvest day of year).
	The day-of-year columns in the data assume months of equal length and were not used.
	A household size of 67 was set to NA.
	Costs are for the plot, divided by its area. Tillage and irrigation costs are per pass and per irrigation.
	Variety 'Others' is NA. 'Local' has variety_type landrace.
	hh_income is the income from agriculture and other sources.
	NOT PROCESSED: gender of the decision makers, reasons for choices, availability of water, financial support, caste.
	NOT PROCESSED: marketing and use of all wheat and straw of the farm, daily wages.
	MISSING: the names of the farmers were removed by the authors; the crop cuts have no coordinates of their own.
"

	uri <- "hdl:11529/10548615"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		project = "CSISA",
		publication = NA,
		data_organization = "CIMMYT",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Robert Hijmans",
		carob_date = "2024-01-27",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 85
	)

	r1 <- carobiner::read.dta(ff[basename(ff) == "tbl01_hhidentification.dta"], FALSE)
	r2 <- carobiner::read.dta(ff[basename(ff) == "tbl02_hhinformation.dta"], FALSE)
	r3 <- carobiner::read.dta(ff[basename(ff) == "tbl03_landholdingnshare.dta"], FALSE)
	r4 <- carobiner::read.dta(ff[basename(ff) == "tbl04_soilntillage.dta"], FALSE)
	r5 <- carobiner::read.dta(ff[basename(ff) == "tbl05_seed.dta"], FALSE)
	r6 <- carobiner::read.dta(ff[basename(ff) == "tbl06_sowingnfertilizer.dta"], FALSE)
	r7 <- carobiner::read.dta(ff[basename(ff) == "tbl07_irrigation.dta"], FALSE)
	r8 <- carobiner::read.dta(ff[basename(ff) == "tbl08_weedinsectpest.dta"], FALSE)
	r9 <- carobiner::read.dta(ff[basename(ff) == "tbl09_harvest.dta"], FALSE)
	r11 <- carobiner::read.dta(ff[basename(ff) == "tbl11_labor.dta"], FALSE)
	r13 <- carobiner::read.dta(ff[basename(ff) == "tbl13_income.dta"], FALSE)
	r14 <- carobiner::read.dta(ff[basename(ff) == "tbl14_cropcut_data_2016.dta"], FALSE)

	r <- merge(r1, r2, by="q01_hhid")
	r <- merge(r, r3, by="q01_hhid")
	r <- merge(r, r4, by="q01_hhid")
	r <- merge(r, r5, by="q01_hhid")
	r <- merge(r, r6, by="q01_hhid")
	r <- merge(r, r7, by="q01_hhid")
	r <- merge(r, r8, by="q01_hhid")
	r <- merge(r, r9, by="q01_hhid")
	r <- merge(r, r11, by="q01_hhid")
	r <- merge(r, r13, by="q01_hhid")

	ha <- r$q211_plotarea / r$q132_landcr

	## Nepali dates (month/day/year); first days of the months 7/2072 to 1/2073
	month1 <- as.Date(c("7/2072"="2015-10-18", "8/2072"="2015-11-17", "9/2072"="2015-12-16", "10/2072"="2016-01-15",
		"11/2072"="2016-02-13", "12/2072"="2016-03-14", "1/2073"="2016-04-13"))
	nepali_date <- function(x) {
		x[x == ""] <- NA
		as.character(month1[gsub("/.*/", "/", x)] + as.integer(gsub("^[0-9]+/|/[0-9]+$", "", x)) - 1)
	}

	d <- data.frame(
		hhid = as.character(r$q01_hhid),
		trial_id = as.character(r$q01_hhid),
		country = "Nepal",
		adm1 = c("East", "Central", "West", "Mid-Western", "Far-Western")[r$q03_devreg],
		adm2 = c("Koshi", "Sagarmatha", "Janakpur", "Narayani", "Lumbini", "Lumbini", "Bheri", "Bheri", "Seti", "Mahakali")[r$q04_dist],
		adm3 = c("Sunsari", "Saptari", "Dhanusa", "Bara", "Nawalparasi", "Rupandehi", "Banke", "Bardiya", "Kailali", "Kanchanpur")[r$q04_dist],
		location = carobiner::fix_name(r$q112_vdc_mp, "title"),
		site = carobiner::fix_name(r$q114_tolvillname, "title"),
		latitude = r$q117_gpslat,
		longitude = r$q116_gpslong,
		geo_from_source = TRUE,
		is_survey = TRUE,
		on_farm = TRUE,
		interview_date = nepali_date(r$q02_dos),
		sex = c("male", "female")[r$q121_hhhsex],
		age = r$q122_hhhage,
		education_years = r$q123_hhhedu,
		occupation = c("farming", "other")[r$q124_hhhoccup],
		hh_size = ifelse(r$q125_familysize > 50, NA, r$q125_familysize),
		cooperative_member = c(TRUE, FALSE)[ifelse(r$q127_groupcoop == 0, NA, r$q127_groupcoop)],
		credit_access = r$q1212_creditacces == 1,
		market_distance = r$q1215_marketdist, # km
		hh_income = r$q62_incomeagriculture + r$q63_incomenonagri,
		currency = "NPR",
		farmland = r$q133_landholding / r$q132_landcr,
		cropland = r$q134_cultiland / r$q132_landcr,
		field_size = ha,
		soil_texture = c("coarse", "medium", "fine")[r$q212_soiltype],
		land_type = c("upland", "medium land", "lowland")[r$q213_landtype],
		land_form = c("sloped", "undulating", "level")[r$q2428_plotlevelled],
		previous_crop = "rice",
		season = "rabi",
		crop = "wheat",
		variety = trimws(r$q221_variety),
		seed_rate = r$q223_seedrate / ha,
		seed_price = r$q224_seedprice,
		seed_cost = r$q223_seedrate * r$q224_seedprice / ha,
		land_prep_method = c("1"="rotovating", "2"="conventional", "3"="conventional", "4"="none", "12"="conventional;rotovating",
			"13"="conventional;rotovating", "23"="conventional")[as.character(r$q215_tillmethod)],
		land_prep_implement = c("1"="rotovator", "2"="cultivator", "4"="none", "12"="rotovator;cultivator", "13"="rotovator",
			"23"="cultivator")[as.character(r$q215_tillmethod)],
		land_prep_traction = c("3"="animal", "4"="none", "13"="animal;tractor", "23"="animal;tractor")[as.character(r$q215_tillmethod)],
		land_prep_times = as.integer(ifelse(r$q215_tillmethod == 4, 0, r$q217_notillpass)),
		land_prep_cost = r$q217_notillpass * r$q218_tillagecosts / ha,
		planting_date = nepali_date(r$q231_sowingdate),
		harvest_date = r$q261_harvestdate,
		OM_used = r$q2328_fymbasal > 0,
		OM_type = ifelse(r$q2328_fymbasal > 0, "farmyard manure", "none"),
		OM_amount = r$q2328_fymbasal * 100 / ha, # from quintals
		irrigated = r$q241_irrigatewheat == 1,
		irrigation_number = as.integer(ifelse(r$q241_irrigatewheat == 1, r$q242_irrignotimes, 0)),
		irrigation_source = c("1"="groundwater", "2"="groundwater", "3"="canal", "4"="surface water", "12"="groundwater", "13"="groundwater;canal",
			"14"="groundwater;surface water")[as.character(r$q248_irrgsource)],
		irrigation_lifting = c("electric pump", "diesel pump")[match(r$q2412_energysource, 1:2)],
		pump_power = ifelse(r$q249_pumppower > 0, r$q249_pumppower * 0.746, NA), # from hp
		irrigation_cost = r$q242_irrignotimes * r$q2419_irrgmoneyamount / ha,
		waterlogging = c(TRUE, FALSE)[r$q2429_waterlogging],
		weed_severity = c("low", "medium", "high")[r$q251_weeddensity],
		weeding_done = r$q252_weedmgmt != 3,
		weeding_method = c("1"="manual", "2"="herbicide", "3"="none", "12"="manual;herbicide")[as.character(r$q252_weedmgmt)],
		herbicide_used = r$q252_weedmgmt %in% c(2, 12),
		fungicide_used = r$q2512_fungicideapply == 1,
		insecticide_used = r$q2515_applyinsecticide == 1,
		disease_severity = c("low", "medium", "high")[r$q257_plotdisesesseverity1],
		pest_severity = c("low", "medium", "high")[r$q2518_insectseverity1],
		lodging_perc = ifelse(r$q2523_lodginproblem == 2, 0, r$q2524_lodgingpercent),
		harvest_method = c("combine harvester", "reaper", "manual")[match(r$q262_harvestmethod, 1:3)],
		harvest_cost = r$q263_machineharvestcost / ha,
		threshing_method = c("manual", "mechanized")[match(r$q264_threshmethod, 1:2)],
		threshing_cost = r$q265_threshmachinecost / ha,
		plot_labour = rowSums(r[, names(r11)[-1]]),
		crop_price = ifelse(r$q64_grainprice > 0, r$q64_grainprice, NA),
		residue_price = r$q65_residueprice,
		yield = r$q266_production / ha,
		yield_part = "grain",
		yield_isfresh = TRUE,
		crop_cut = FALSE
	)
	d$site[d$site == ""] <- NA

	## typing errors in the coordinates (one digit)
	i <- d$adm3 == "Bara" & d$longitude < 84.5
	d$longitude[i] <- d$longitude[i] + 1
	i <- d$hhid %in% 1031506:1031510
	d$longitude[i] <- d$longitude[i] - 1
	i <- d$hhid == "1099103"
	d$longitude[i] <- d$longitude[i] - 2
	## other coordinates that are far from the village committee
	d$geo_source <- NA
	i <- d$hhid %in% c("1025106", "1078101", "1081304", "1081308", "1081501", "1081502", "1081503", "1084101",
		"1041505", "1078407", "1078408", "1091308", "1091402", "1091403", "1091404", "1091509", "1099202", "1099207", "1099404", "1099507", "1099509", "1099510")
	vdc <- paste(d$adm3, d$location)
	d$latitude[i] <- tapply(d$latitude[!i], vdc[!i], median)[vdc[i]]
	d$longitude[i] <- tapply(d$longitude[!i], vdc[!i], median)[vdc[i]]
	d$geo_from_source[i] <- FALSE
	d$geo_source[i] <- "median of the households in the village committee"
	d$geo_uncertainty <- ifelse(i, 5000, NA)
	d$irrigation_source[!d$irrigated] <- "none"
	d$insecticide_used[r$q2514_insectproblem == 2] <- FALSE
	d$land_prep_cost[d$land_prep_method %in% "none"] <- 0

	## the harvest is in month 12 of 2072 or month 1 of 2073
	h <- gsub("^1/([0-9]+)/2072$", "1/\\1/2073", gsub("^2/", "1/", d$harvest_date))
	d$harvest_date <- nepali_date(h)

	## different spellings of the same variety
	v <- toupper(gsub("[ -]", "", d$variety))
	v[v == "BHIRKUTI"] <- "BHRIKUTI"
	v[v == "AADITYA"] <- "ADITYA"
	v[v == "PW343"] <- "PBW343"
	v <- gsub("^(NL|PBW|PW|RR|INDIAN)([0-9]+)$", "\\1 \\2", v)
	i <- !grepl("^(NL|PBW|PW|RR) ", v)
	v[i] <- carobiner::fix_name(tolower(v[i]), "title")
	d$variety_type <- ifelse(v == "Local", "landrace", "improved")
	d$variety_type[v %in% c("Others", "Indian")] <- NA
	v[v %in% c("Others", "Indian")] <- NA
	v[v == "Local"] <- "local"
	d$variety <- v

	## codes with more than one option have two digits
	sources <- c("own production", "agrovet", "company", "cooperative", "neighbour", "DADO", "NARC", "other")
	d$seed_source <- sapply(strsplit(as.character(r$q226_seedsource), ""), function(i) paste(sources[as.integer(i)], collapse=";"))

	## fertilizer in kg for the plot; NA if it was not used
	kg <- data.frame(
		urea = rowSums(r[, c("q234_ureabasal", "q235_ureatopdress1", "q237_ureatopdress2")], na.rm=TRUE),
		DAP = rowSums(r[, c("q2310_dapabasal", "q2311_daptopdress1")], na.rm=TRUE),
		KCl = rowSums(r[, c("q2316_potashbasal", "q2317_potashtopdress1")], na.rm=TRUE),
		unknown = rowSums(r[, c("q2322_othrsbasal", "q2323_othrstopdress1")], na.rm=TRUE)
	)
	d$fertilizer_type <- apply(kg > 0, 1, function(i) paste(names(kg)[i], collapse=";"))
	d$fertilizer_used <- d$fertilizer_type != ""
	d$fertilizer_type[!d$fertilizer_used] <- "none"
	d$fertilizer_amount <- rowSums(kg) / ha
	d$N_fertilizer <- (kg$urea * 0.46 + kg$DAP * 0.18) / ha
	d$P_fertilizer <- kg$DAP * 0.201 / ha
	d$K_fertilizer <- kg$KCl * 0.498 / ha
	price <- r[, c("q239_ureaprice", "q2315_dapprice", "q2321_potashprice", "q2327_othrsprice")]
	price[kg == 0] <- 0
	d$fertilizer_cost <- rowSums(kg * price) / ha

	top <- cbind(r$q235_ureatopdress1, r$q237_ureatopdress2)
	top[is.na(top)] <- 0
	basal <- rowSums(r[, c("q234_ureabasal", "q2310_dapabasal", "q2316_potashbasal")], na.rm=TRUE) > 0
	dates <- cbind(ifelse(basal, d$planting_date, NA), nepali_date(r$q236_ureatopdrs1date), nepali_date(r$q238_ureatopdrs2date))
	dates[, 2:3][top == 0] <- NA
	d$fertilizer_date <- apply(dates, 1, function(i) paste(na.omit(i), collapse=";"))
	d$fertilizer_date[d$fertilizer_date == ""] <- NA
	nbasal <- rowSums(r[, c("q234_ureabasal", "q2310_dapabasal")], na.rm=TRUE) > 0
	d$N_splits <- as.integer(nbasal + rowSums(top > 0))

	## smut includes 'blackening and drying of the spike'
	x <- tolower(r$q256_plotdiseasesname1)
	d$disease <- ifelse(grepl("smut|blak", x), "smut", ifelse(grepl("leaf rust", x), "leaf rust", ifelse(grepl("rust", x), "rust", NA)))
	x <- tolower(r$q2517_insectname1)
	d$pest_species <- ifelse(grepl("borer", x), "stem borer", ifelse(x %in% c("aphid", "grasshopper", "leaf roller"), x, NA))

	## crop cuts, kg for 10 m2
	dlong <- data.frame(
		hhid = as.character(r14$q01_hhid),
		rep = rep(1:2, each=nrow(r14)),
		crop_cut = TRUE,
		plot_area = 10,
		yield = c(r14$q22_grainyldq1, r14$q25_grainyldq2) * 1000,
		yield_moisture = c(r14$q23_grainmoistq1, r14$q26_grainmoistq2),
		fwy_total = c(r14$q21_tagbq1, r14$q24_tagbq2) * 1000
	)

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
