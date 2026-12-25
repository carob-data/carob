# R script for "carob"
# license: GPL (>=3)

## REJECTED
# Field size was not measured. It was computed as the amount of seed divided by 2000 kg/ha, so there are no usable yields or costs per ha.
# Only the prices of ware and seed potatoes are left.

## NEW VARIABLES
# seed_sale_price: price received for the seed potatoes that were sold (currency/kg).

carob_script <- function(path) {

"Dataset for: Decentralised seed multiplier gross margin data

This study was conducted during the years of 2016, 2017 and 2018 in the countries of  Nandi, Uasin Gishu, Elgeyo Marakwet and Meru.
Here economic aspects of potato production were evaluated as the value of production by yield."

	issues <- "
	Field size was not measured. It was computed as the amount of seed divided by 2000 kg/ha. Field size and yield are NA.
	The varieties, inputs and exact locations are not reported.
	The seasons in Meru overlap. It is not clear if these are different fields.
	"

	notes <- "
	Each record is one farmer in one season. The column 'country' has the county.
	In 25 of the 45 records of SR2017, the seed, harvest, sales and price data are copies of LR2017 for the same farmer. The SR2017 copies were removed.
	Four records in Meru (Sep 2017-March 2018) in which nothing was planted were removed.
	Prices of zero were set to NA. Nothing was sold.
	Farmers with gender 'A' are a man and a woman farming together.
	NOT PROCESSED
	Field size, yield, and costs and gross margins per ha, because the field size was not measured.
	Seed planted, harvest, sales and seed retained in kg, value of sales, and total costs. There is no area to express these per ha.
	"

	uri <- "doi:10.21223/ZTO9TF"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = "Farm records of decentralised seed multipliers in four counties, 2016-2018",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "crop_price;seed_sale_price",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90,
		carob_effort = 3
	)

	f <- ff[basename(ff) == "16940_Decentralised_seed_multiplier_gross_margin_data.xlsx"]
	r <- carobiner::read.excel(f, guess_max=1000)

	# SR2017 records that are copies of LR2017
	v <- c("ID_name", "gender", "country", "total_seed_planted_kg", "tp_kg_total_production", "ware_harvested_kg", "seed_harvested_kg")
	key <- do.call(paste, r[, v])
	r <- r[!(r$season == "SR2017" & key %in% key[r$season == "LR2017"]), ]
	r <- r[!(r$total_seed_planted_kg == 0), ]

	seasons <- data.frame(
		season_name = c("LR2016", "SR2016", "LR2017", "SR2017", "LR2018", "April 2016 - August 2016", "June 2016 - September 2016", "Sep 2016-Jan 2017", "Dec 16 - April 2017", "March 2017-June 2017", "March 2017 - June 2017", "May 2017 -Sep  2017", "July 2017 -Nov 2017", "July 2017 -November  2017", "Sep 2017-Jan 2018", "Sep 2017-March 2018"),
		season = c("long rains", "short rains", "long rains", "short rains", "long rains", rep(NA, 11)),
		planting_date = c("2016", "2016", "2017", "2017", "2018", "2016-04", "2016-06", "2016-09", "2016-12", "2017-03", "2017-03", "2017-05", "2017-07", "2017-07", "2017-09", "2017-09"),
		harvest_date = c(rep(NA, 5), "2016-08", "2016-09", "2017-01", "2017-04", "2017-06", "2017-06", "2017-09", "2017-11", "2017-11", "2018-01", "2018-03")
	)

	d <- data.frame(
		season_name = r$season,
		trial_id = r$season,
		hhid = as.character(r$ID_name),
		country = "Kenya",
		adm1 = trimws(r$country),
		location = trimws(r$ward),
		crop = "potato",
		on_farm = TRUE,
		is_survey = TRUE,
		sex = c(M="male", F="female", A="both")[toupper(trimws(r$gender))],
		field_size = as.numeric(NA),
		yield = as.numeric(NA),
		yield_part = "tubers",
		yield_isfresh = TRUE,
		yield_moisture = as.numeric(NA),
		currency = "KES",
		crop_price = r$ware_selling_price_kg,
		seed_sale_price = r$seed_selling_price_kg,
		irrigated = NA,
		N_fertilizer = as.numeric(NA),
		P_fertilizer = as.numeric(NA),
		K_fertilizer = as.numeric(NA)
	)
	d$crop_price[d$crop_price == 0] <- NA
	d$seed_sale_price[d$seed_sale_price == 0] <- NA

	d <- merge(d, seasons, by="season_name", all.x=TRUE)
	d$season_name <- NULL

	# county centroids
	geo <- data.frame(
		adm1 = c("Elgeyo Marakwet", "Meru", "Nandi", "Uasin Gishu"),
		latitude = c(0.7491, 0.2290, 0.2320, 0.4822),
		longitude = c(35.5610, 37.7762, 35.1214, 35.3038),
		geo_uncertainty = c(67900, 79900, 50300, 58400),
		geo_from_source = FALSE,
		geo_source = "GADM 4.1"
	)
	d <- merge(d, geo, by="adm1", all.x=TRUE)
	d$adm1[d$adm1 == "Elgeyo Marakwet"] <- "Elgeyo-Marakwet"

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
