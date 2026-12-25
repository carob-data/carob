# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# operator_share: share of the harvest that is kept by the farm operator (%); the remainder is payment for labour, land, etc.
# residue_use: use of the rice straw (also in other survey scripts)

## NEW VALUES
# land_prep_method: levelling


carob_script <- function(path) {

"
Rice biomass and by-product utilization in rainfed lowlands in Central Luzon

a) to determine the extent of the utilization of rice by-products and biomass and their importance as a source of livelihood; b) to identify farmers' problems, in the effective utilization of rice by-products; c) to identify engineering technologies for optimum utilization of biomass and increase the economic value of rice by-products.
"

	issues <- "
	MONTH codes 6 to 10 (dry season) are not in the coding scheme; planting date is only given for the wet season.
	Variety code 14 and tenure code 6 are not in the coding scheme (one record each).
	The year of the wet season is assumed to be 1992; the survey was in 1992-93.
	Moisture content of the yield is not reported.
"

	notes <- "
	One record per household, season and plot. All records are for rice.
	The village is Gabaldon in the municipality of Munoz (not the municipality of Gabaldon); coordinates from PhilAtlas.
	Months are ranges from planting to harvesting; the first and last months were used.
	Person characteristics are for the husband, or for the wife if there is no husband.
	Amounts sold are by household and season, and only used for households with one rice record in that season.
	NOT PROCESSED
	PROD.xls: straw (1 x yield) and hulls (20% of the milled amount) were computed, not measured.
	RIPROCES.xls, VOLTIME.xls, DIVERSE.xls: milling fee, labour for milling, and end use of rice.
	PERCEPT.xls and PROBLEM.xls: perceptions and problems with the use of by-products.
	UTILZN.xls: use of stubble, bran, hulls and 'brewer' (broken grain); sale of straw in ECOVAL.xls.
	Animal files (ANIOWN, ANIPOP) in the coding scheme are not in the dataset.
"

	uri <- "doi:10.7910/DVN/26231"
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
		carob_contributor = "Cedric Ngakou",
		carob_LLM = "Claude Opus 5.6",
		carob_date = "2024-10-11",
		carob_completion = 80,
		carob_effort = NA
	)

	r1 <- carobiner::read.excel(ff[basename(ff) == "CRPSYS.xls"])
	r2 <- carobiner::read.excel(ff[basename(ff) == "HHPROF.xls"], sheet="HHPROF")
	r3 <- carobiner::read.excel(ff[basename(ff) == "FPOWER.xls"], sheet="FPOWER")
	r4 <- carobiner::read.excel(ff[basename(ff) == "UTILZN.xls"], sheet="UTILZN")
	r5 <- carobiner::read.excel(ff[basename(ff) == "ECOVAL.xls"])

	paste_na <- function(x) paste(sort(unique(x)), collapse=";")

	## crops
	varieties <- c("IR64", "IR64;IR36", "IR64;IR42", "C3", "IR42", "IR36", "R4", "IR64;C2", "R10;IR64", "IR64;R4", 
			"IR64 malagkit", "R10", "Malagkit")
	planting <- c("1992-06", "1992-07", "1992-08", "1992-06", "1992-07")
	harvest <- c("1992-09", "1992-10", "1992-11", "1992-10", "1992-11")

	d1 <- data.frame(
		hhid = as.character(r1$HHNO),
		season = c("wet", "dry")[r1$SSON],
		plot_id = as.character(r1$PLOT),
		crop = "rice",
		variety = varieties[r1$VAR],
		planting_date = planting[r1$MONTH],
		harvest_date = harvest[r1$MONTH],
		irrigated = r1$WATER != 2,
		irrigation_lifting = c("motorized pump", NA, "motorized pump")[r1$WATER],
		land_tenure = c("owner", "amortizing owner", "leasehold tenant", "share tenant", "mortgaged")[r1$TENURE],
		cropland = r1$FAREA,
		field_size = r1$ARHV,
		yield = r1$GYCAV / r1$ARHV,
		crop_price = r1$PKG,
		operator_share = 100 * r1$OPSH / r1$GYCAV
	)
	i <- is.na(d1$planting_date)
	d1$planting_date[i] <- c(wet="1992", dry="1993")[d1$season[i]]

	## household
	adult <- r2$AGE >= 18
	size <- data.frame(
		hhid = as.character(r2$HHNO),
		hh_size = 1L,
		hh_adult_women = as.integer(adult & r2$SEX == 2),
		hh_adult_men = as.integer(adult & r2$SEX == 1),
		hh_child_18 = as.integer(!adult),
		hh_child_5 = as.integer(r2$AGE < 5),
		hh_elders = as.integer(r2$AGE > 65)
	)
	size <- stats::aggregate(size[-1], size["hhid"], sum)

	head <- r2[r2$FMEM %in% 1:2, ]
	head <- head[order(head$HHNO, head$FMEM), ]
	head <- head[!duplicated(head$HHNO), ]
	head <- data.frame(
		hhid = as.character(head$HHNO),
		sex = c("male", "female")[head$SEX],
		age = head$AGE,
		# 16 is vocational
		education_years = ifelse(head$YRSCH < 16, head$YRSCH, NA)
	)

	## power
	power <- data.frame(
		hhid = as.character(r3$HHNO),
		activity = r3$ACT,
		power = c("animal", "mechanized", "animal;mechanized")[r3$POWER]
	)
	prep <- power[power$activity %in% 1:3, ]
	prep <- stats::aggregate(list(land_prep_traction=prep$power), prep["hhid"], \(i) paste_na(unlist(strsplit(i, ";"))))
	prep$land_prep_traction <- gsub("mechanized", "tractor", prep$land_prep_traction)
	x <- power[power$activity %in% 1:3, ]
	x$activity <- c("ploughing", "harrowing", "levelling")[x$activity]
	prep <- merge(prep, stats::aggregate(list(land_prep_method=x$activity), x["hhid"], paste_na), by="hhid")

	## use of straw
	use <- c("fertilizer", "mulch", "feed", "fuel", "left at the mill", "mushroom production", "sale", "cleanser", "none")
	straw <- data.frame(hhid=as.character(r4$HHNO), residue_use=use[r4$UTIL])[r4$BIOMASS == 2, ]
	straw <- stats::aggregate(straw["residue_use"], straw["hhid"], paste_na)

	## paddy sold
	paddy <- r5[r5$BIOMASS == 7, ]
	sold <- data.frame(
		hhid = rep(as.character(paddy$HHNO), 2),
		season = rep(c("wet", "dry"), each=nrow(paddy)),
		crop_amount_sold = c(paddy$VWET, paddy$VDRY)
	)
	sold <- stats::aggregate(sold["crop_amount_sold"], sold[c("hhid", "season")], sum)

	d <- merge(d1, size, by="hhid", all.x=TRUE) |> merge(head, by="hhid", all.x=TRUE) |>
		merge(prep, by="hhid", all.x=TRUE) |> merge(straw, by="hhid", all.x=TRUE) |>
		merge(sold, by=c("hhid", "season"), all.x=TRUE)
	n <- stats::ave(d$yield, d$hhid, d$season, FUN=length)
	d$crop_amount_sold[n > 1] <- NA

	d$trial_id <- d$hhid
	d$country <- "Philippines"
	d$adm1 <- "Nueva Ecija"
	d$adm2 <- "Mu\u00f1oz"
	d$location <- "Gabaldon"
	d$longitude <- 120.8726
	d$latitude <- 15.7212
	d$elevation <- 59.2
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 2000
	d$geo_source <- "https://www.philatlas.com/luzon/r03/nueva-ecija/munoz/gabaldon.html"

	d$landscape_position <- "lowland"
	d$is_survey <- TRUE
	d$on_farm <- TRUE
	d$currency <- "PHP"
	d$yield_part <- "grain"
	d$yield_isfresh <- TRUE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
