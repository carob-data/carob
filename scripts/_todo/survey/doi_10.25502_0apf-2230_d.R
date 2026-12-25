# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# gps_from (character): place where the GPS coordinates were taken (household, field, other)

## NEW VALUES
# yield_part: fiber (jute)

carob_script <- function(path) {

"
BD North-Bangladesh Household processed survey 2023 CIMMYT

Dataset processed of a household level survey to describe the main farm characteritics, production and resources allocation in North (Dinajpur, Nilphamari, Rangpur), collected on December 2022 -June 2023.
"

	issues <- "
	All production is a multiple of 11 or 44 kg; if a 'maund' was 40 kg, all yields are 10% too high.
	Crop areas are rounded to 0.1 ha; field_size is not accurate for small fields.
	Organic matter use and irrigation are for the household and the season, not for a single crop.
"

	notes <- "
	656 households in Dinajpur, Nilphamari and Rangpur; December 2022 to June 2023.
	doi:10.25502/1k81-d724/d is the same survey for the west of the country, with other households.
	One record for each household, season and crop.
	Seasons: aman is kharif-II, boro is rabi, aus is kharif-I ('early wet'). Aman and boro are only used for rice.
	Yields: the annual yield (_yi), which is computed with the exact area, for crops grown in one season.
	For crops grown in more seasons it is production / area; NA if the area is 0 or 0.1 ha, because of rounding.
	The columns with yield by season (_yield) are wrong (about 1/20 of production / area).
	Impossible yields and production of zero are NA.
	crop_price is sales income / amount sold; NA if it is more than 3 times higher or lower than the median of the crop.
	irrigated is NA if only a part of the crops in the season was irrigated.
	variety_type is the dominant type for the crop.
	NOT PROCESSED: household income; there are very high values (up to 735,025,211 thousand BDT).
	NOT PROCESSED: labor; the unit is not clear.
	NOT PROCESSED: gourds (species not known), orchards, fodder, livestock, food security and climate perception.
	NOT PROCESSED: planting and harvest dates and amounts of fertilizer are not in the data.
"

	uri <- "doi:10.25502/0apf-2230/d"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;CIMMYT;IRRI",
		publication = "hdl:10568/138991",
		project = "Transforming Agrifood Systems in South Asia",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 85
	)

	f <- ff[basename(ff) == "bd-north-bangladesh-houshold-processed-survey-2023-cimmyt.csv"]

	r <- read.csv(f, na.strings = c("", "NA"))

	education <- c("16"="college", "9"="secondary", "6"="elementary", "3"="can read, no formal education", "1"="none")

	hh <- data.frame(
		hhid = r$ID_typ_orig,
		country = "Bangladesh",
		adm1 = "Rangpur",
		## 9 households have another district than the rest of their village, but the GPS fits the village
		adm2 = ifelse(r$union == "Aulia Pukur", "Dinajpur", ifelse(r$union == "Chhaola", "Rangpur", r$distric_cor)),
		adm4 = r$union,
		location = carobiner::fix_name(r$village, "title"),
		latitude = r$lat,
		longitude = r$long,
		geo_from_source = TRUE,
		geo_source = "GPS",
		gps_from = c(hh="household", field="field", other="other")[r$geoplace],
		survey_year = 2023L,
		is_head = TRUE,
		sex = ifelse(r$hh_h_gender == 1, "female", "male"),
		age = r$hh_h_age,
		education = education[as.character(r$hh_h_education)],
		civil_status = ifelse(r$hh_h_marital_st == 1, "married", "unmarried"),
		hh_size = r$fam_members_c,
		market_distance = r$nearest_market_distance_input_purchase,
		farmland = r$t_land,
		farmland_rentedin = r$leasedin,
		farmland_rentedout = r$leasedgout,
		cropland_fallow = r$fallow,
		TLU = r$tlu,
		OM_used = r$sys_manure == 1
	)

	## different spellings of the same village
	v <- hh$location
	v[grepl("ramnath|rapnath|rahamath", v, ignore.case=TRUE)] <- "Ramnathpur"
	v[grepl("^Sh?ah?.*pur|^Shaobajpur", v) & hh$adm4 != "Satnala"] <- "Shahbazpur"
	v[grepl("^Char ?g", v, ignore.case=TRUE)] <- "Char Gonai"
	v <- gsub("Hayet", "Hayat", v)
	v <- gsub("Sitla$", "Sitlai", v)
	v <- gsub("^Dharmopal", "Dharmapal", v)
	v <- gsub("^Kalynai", "Kalyani", v)
	v <- gsub("^Kham[ae]r.*", "Khamar Garagram", v)
	v <- gsub("^Kris.*", "Krishnapur", v)
	v <- gsub("^Shtnala", "Satnala", v)
	v <- gsub("^Shibdab", "Shibdeb", v)
	hh$location <- v

	## ages of 2, 3 and 5 years
	hh$age[hh$age < 12] <- NA
	## not possible; the household has 4.9 ha
	hh$farmland_rentedout[hh$farmland_rentedout > 100] <- NA
	## not possible; the household has 0.4 ha
	hh$cropland_fallow[hh$cropland_fallow > 15] <- NA
	## the area of potato (32.9 ha) or maize (13.6 ha) does not fit the production
	i <- r$potato_yi == 0.4 & r$boro_potato_ta > 30 | r$maize_yi == 0.1 & r$boro_maize_ta > 13
	hh$farmland[i] <- NA

	crops <- data.frame(
		name = c("rice", "maize", "jute", "wheat", "lentil", "mungbean", "tomato", "potato", "onion", "garlic", "tumeric", "ginger", "cabbage", "coriander", "chili", "mustard", "groundnut", "sweetpotato", "sunflower", "cumin"),
		crop = c("rice", "maize", "jute", "wheat", "lentil", "mung bean", "tomato", "potato", "onion", "garlic", "turmeric", "ginger", "cabbage", "coriander", "chili pepper", "mustard", "groundnut", "sweetpotato", "sunflower", "cumin"),
		yield_part = c("grain", "grain", "fiber", "grain", "seed", "seed", "fruit", "tubers", "bulbs", "bulbs", "rhizome", "rhizome", "leaves", "leaves", "fruit", "seed", "pod", "roots", "seed", "seed"),
		## higher yields are not possible
		max_yield = c(14000, 20000, 6000, 10000, 5000, 4000, 100000, 60000, 45000, 25000, 50000, 50000, 120000, 20000, 40000, 5000, 8500, 60000, 6000, 3000)
	)

	## different spellings of the same crop
	names(r) <- gsub("lentils", "lentil", names(r))
	names(r) <- gsub("tomaton|tomate", "tomato", names(r))
	names(r) <- gsub("sunfloer", "sunflower", names(r))
	names(r) <- gsub("^onio_", "onion_", names(r))

	seasons <- c("aman", "boro", "aus")
	d <- list()
	for (i in 1:nrow(crops)) {
		cr <- crops$name[i]
		for (s in seasons) {
			v <- paste0(s, "_", cr)
			main <- cr %in% c("rice", "maize", "jute", "wheat", "lentil", "mungbean")
			d[[v]] <- data.frame(
				hhid = r$ID_typ_orig,
				crops[i, ],
				season = s,
				variety_type = c("0.1"="traditional variety", "0.5"="modern variety", "1"="hybrid")[as.character(r[[paste0(v, "_variety_type")]])],
				field_size = r[[paste0(v, "_ta")]],
				production = r[[paste0(v, "_kg")]],
				annual_yield = r[[paste0(cr, "_yi")]] * 1000,
				crop_amount_sold = r[[paste0(v, "_sell")]],
				income = r[[paste0(v, "_income")]] * 1000,
				irrigated = r[[paste0(s, ifelse(main, "_maincrops_irri", "_veg_irri"))]],
				row.names = NULL
			)
		}
	}
	d <- do.call(rbind, d)
	d <- d[d$field_size > 0 | d$production > 0, ]

	## areas that do not fit the production (see farmland)
	i <- (d$crop == "potato" & d$field_size > 30) | (d$crop == "maize" & d$field_size > 13)
	d$field_size[i] <- d$annual_yield[i] <- NA

	nseasons <- ave(rep(1, nrow(d)), d$hhid, d$crop, FUN=sum)
	d$yield <- ifelse(nseasons == 1, d$annual_yield, d$production / d$field_size)
	i <- d$production == 0 | d$yield == 0 | (nseasons > 1 & d$field_size < 0.15) | d$yield > d$max_yield
	d$yield[i] <- NA
	d$yield_isfresh <- TRUE
	d$yield_moisture <- NA_real_

	d$crop_price <- d$income / d$crop_amount_sold
	d$crop_price[d$crop_amount_sold == 0 | d$income == 0] <- NA
	i <- d$crop_price / ave(d$crop_price, d$crop, FUN=\(x) median(x, na.rm=TRUE))
	d$crop_price[i > 3 | i < 1/3] <- NA
	d$currency <- "BDT"

	d$irrigated <- c("0"=FALSE, "100"=TRUE)[as.character(d$irrigated)]
	d$season <- ifelse(d$crop == "rice" | d$season == "aus", d$season, c(aman="kharif", boro="rabi")[d$season])
	d$season[d$season == "aus"] <- "early wet"

	## less than 0.05 ha
	d$field_size[d$field_size == 0] <- NA

	d$name <- d$max_yield <- d$production <- d$annual_yield <- d$income <- NULL

	d <- merge(d, hh, by="hhid")
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
