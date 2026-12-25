# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# crop_sold_share (numeric): percentage of the production that was sold

carob_script <- function(path) {

"
BD Nepal Household processed survey 2023 CIMMYT

Dataset processed of a household level survey to describe the main farm characteritics, production and resources allocation in Surkhet (Gurbhakot) and Khotang (Tuwachung) districts, collected between March -June 2023.
"

	issues <- "
	Three households in Khotang have coordinates just across the border, in Okhaldhunga.
	The codebook has sex as 1 (male) and 2 (female), but the data have 1 and 0; 0 is taken as female.
	The use of fertilizer and organic matter is for the household, not for a single crop.
	The species of 'millet' is not given; it is probably finger millet.
"

	notes <- "
	820 households in Khotang (407) and Surkhet (413); March to June 2023.
	doi:10.25502/xmy5-mx73/d has the same 413 households in Surkhet. It was rejected.
	One record for each household and crop.
	Yields are in t/ha in the data, and were computed with a more exact area than the reported area (0.01 ha).
	NA for yields that are zero, impossible or from less than 50 m2 (area 0).
	Yield is also NA if maize or potato was grown in two seasons; it may be the sum of two harvests.
	irrigated is NA if only a part of the crop was irrigated.
	sex, education and civil status are for the household head; age is for the respondent.
	variety_type is the dominant type for the crop. 'Masayang' is ricebean. 'Ashare' rice is rice of the monsoon season.
	Elevation of 0 m is NA (14 households).
	NOT PROCESSED: total inputs of the household (fertilizer, manure, seed, pesticides); they are not by crop.
	NOT PROCESSED: other crops (su_other); the crop is not known.
	NOT PROCESSED: homestead, fodder, livestock, machinery, labor, food security and climate perception.
	MISSING: planting and harvest dates, variety names.
"

	uri <- "doi:10.25502/m8bd-1x28/d"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;CIMMYT;IWMI",
		publication = "hdl:10568/139045;hdl:10568/139116",
		project = "Transforming Agrifood Systems in South Asia",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 80
	)

	f <- ff[basename(ff) == "bd-nepal-houshold-processed-survey-2023-cimmyt.csv"]

	r <- read.csv(f, na.strings = c("", " ", "NA"))
	## 390 empty rows
	r <- r[!is.na(r$hh_id2), ]
	names(r) <- gsub("^latitud$", "lat", gsub("^longitud$", "long", names(r)))

	education <- c("0"="none", "1"="can read, no formal education", "2"="elementary", "3"="secondary", "4"="college")
	civil <- c("0"="unmarried", "0.5"="divorced", "1"="widowed", "1.5"="married")

	hh <- data.frame(
		hhid = r$hh_id2,
		country = "Nepal",
		adm1 = c(Khotang="East", Surkhet="Mid-Western")[r$district],
		adm2 = c(Khotang="Sagarmatha", Surkhet="Bheri")[r$district],
		adm3 = r$district,
		## municipality and ward
		location = paste0(r$municipality, "-", r$ward),
		site = carobiner::fix_name(gsub("[.]$", "", trimws(r$tole_ham)), "title"),
		latitude = r$lat,
		longitude = r$long,
		elevation = ifelse(r$altitude <= 0, NA, r$altitude),
		geo_from_source = TRUE,
		geo_source = "GPS",
		survey_year = 2023L,
		sex = ifelse(r$HH_gender == 1, "male", "female"),
		age = r$farm_age,
		education = education[as.character(r$farm_edu)],
		civil_status = civil[as.character(r$HH_stat)],
		hh_size = r$HH_hab,
		market_distance = r$market_dist,
		farmland = r$surface,
		farmland_rentedin = r$rentedinland_gen,
		farmland_rentedout = r$rentedoutland_gen,
		cropland_fallow = r$fallow_gen,
		## 48 million is not possible
		hh_income = ifelse(r$income > 10000000, NA, r$income),
		currency = "NPR",
		TLU = r$tlu_all,
		OM_used = r$manure_sys == 1,
		fertilizer_used = r$chemfert_inp > 0
	)

	crops <- data.frame(
		name = c("banana", "lentil", "maize", "mango", "masayng", "millet", "potato", "rice_as", "wheat"),
		area = c("banana", "lentil", "maize", "mango", "masayang", "millet", "potato", "riceasha", "wheat"),
		crop = c("banana", "lentil", "maize", "mango", "ricebean", "millet", "potato", "rice", "wheat"),
		season = c(NA, "winter", NA, NA, "kharif", "kharif", NA, "kharif", "winter"),
		yield_part = c("fruit", "seed", "grain", "fruit", "seed", "grain", "tubers", "grain", "grain"),
		## higher yields are not possible
		max_yield = c(100000, 5000, 14000, 60000, 5000, 7500, 60000, 14000, 10000)
	)

	d <- list()
	for (i in 1:nrow(crops)) {
		cr <- crops$name[i]
		d[[i]] <- data.frame(
			hhid = r$hh_id2,
			crops[i, ],
			variety_type = c("0"="traditional variety", "0.5"="modern variety", "0.75"="modern variety;hybrid", "1"="hybrid")[as.character(r[[paste0("gen_", cr)]])],
			field_size = r[[paste0("su_", crops$area[i])]],
			yield = r[[paste0("yield_", cr)]] * 1000,
			irrigated = c("0"=FALSE, "100"=TRUE)[as.character(r[[paste0("irri_", cr)]])],
			crop_sold_share = r[[paste0("sell_", cr)]],
			row.names = NULL
		)
		if (cr == "maize") {
			d[[i]]$season[r$mon_maize > 0] <- "kharif"
			d[[i]]$season[r$mon_maize > 0 & r$sum_maize > 0] <- "kharif;summer"
		} else if (cr == "potato") {
			d[[i]]$season[r$win_potato > 0] <- "winter"
			d[[i]]$season[r$sum_potato > 0] <- "summer"
			d[[i]]$season[r$win_potato > 0 & r$sum_potato > 0] <- "winter;summer"
		}
	}
	d <- do.call(rbind, d)
	d <- d[d$field_size > 0 | d$yield > 0, ]

	i <- d$yield < 10 | d$yield > d$max_yield | d$field_size == 0 | grepl(";", d$season)
	d$yield[i] <- NA
	d$yield_isfresh <- TRUE
	d$yield_moisture <- NA_real_
	d$field_size[d$field_size == 0] <- NA
	d$name <- d$area <- d$max_yield <- NULL

	d <- merge(d, hh, by="hhid")
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
