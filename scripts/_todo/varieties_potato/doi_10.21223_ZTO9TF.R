# R script for "carob"
# license: GPL (>=3)

## NOTES
# Source column "country" holds Kenyan county names (mapped to adm1); gender "A" (joint M/F per dictionary) is set to NA in sex.
# Season mixes LR/SR codes and month ranges; planting_date and harvest_date are parsed where month ranges appear, and raw strings kept in season_code_.

## ISSUES
# County centroids from gazetteer (geo_from_source = FALSE); no variety, fertilizer, or irrigation reported, and 3 rows lack yield.

## NEW VARIABLES
# season_code_: original season/date-range label.

## NOT PROCESSED
# Price, sales, input-cost, gross-margin, and seed-quantity/retention columns.
# 16940_data_dictionary.xlsx: codebook.

carob_script <- function(path) {

"
Dataset for: Decentralised seed multiplier gross margin data

This study was conducted during the years of 2016, 2017 and 2018 in the countries of  Nandi, Uasin Gishu, Elgeyo Marakwet and Meru.   Here economic aspects of potato production were evaluated as the value of production by yield.
"

	uri <- "doi:10.21223/ZTO9TF"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		notes = NA,
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 45,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "16940_Decentralised_seed_multiplier_gross_margin_data.xlsx"]
	r <- carobiner::read.excel(f)
	sex_raw <- toupper(trimws(as.character(r$gender)))
	sex <- ifelse(sex_raw == "M", "male",
		ifelse(sex_raw == "F", "female", NA_character_))
	adm1 <- trimws(as.character(r$country))
	geo <- data.frame(
		adm1 = c("Elgeyo Marakwet", "Meru", "Nandi", "Uasin Gishu"),
		latitude = c(0.670, 0.047, 0.184, 0.514),
		longitude = c(35.508, 37.656, 35.127, 35.270)
	)
	gm <- match(adm1, geo$adm1)

	sraw <- trimws(as.character(r$season))
	season <- ifelse(grepl("^LR", sraw), "long rains",
		ifelse(grepl("^SR", sraw), "short rains", NA_character_))
	smap <- data.frame(
		code = c(
			"April 2016 - August 2016", "June 2016 - September 2016",
			"Sep 2016-Jan 2017", "Dec 16 - April 2017",
			"March 2017-June 2017", "March 2017 - June 2017",
			"May 2017 -Sep  2017", "July 2017 -Nov 2017",
			"July 2017 -November  2017", "Sep 2017-Jan 2018",
			"Sep 2017-March 2018",
			"LR2016", "SR2016", "LR2017", "SR2017", "LR2018"
		),
		pdate = c(
			"2016-04", "2016-06", "2016-09", "2016-12",
			"2017-03", "2017-03", "2017-05", "2017-07",
			"2017-07", "2017-09", "2017-09",
			"2016", "2016", "2017", "2017", "2018"
		),
		hdate = c(
			"2016-08", "2016-09", "2017-01", "2017-04",
			"2017-06", "2017-06", "2017-09", "2017-11",
			"2017-11", "2018-01", "2018-03",
			NA_character_, NA_character_, NA_character_, NA_character_, NA_character_
		)
	)
	sm <- match(sraw, smap$code)

	d <- data.frame(
		hhid = as.character(r$ID_name),
		season = season,
		season_code_ = sraw,
		planting_date = smap$pdate[sm],
		harvest_date = smap$hdate[sm],
		sex = sex,
		country = "Kenya",
		adm1 = adm1,
		location = trimws(as.character(r$ward)),
		latitude = geo$latitude[gm],
		longitude = geo$longitude[gm],
		field_size = as.numeric(r$up_ha_units_of_production),
		yield = as.numeric(r$total_yield_t_ha) * 1000,
		crop = "potato",
		yield_part = "tubers",
		yield_isfresh = TRUE,
		trial_id = sraw,
		on_farm = TRUE,
		is_survey = TRUE,
		geo_from_source = FALSE
	)

	carobiner::write_files(path, meta, d)
}
