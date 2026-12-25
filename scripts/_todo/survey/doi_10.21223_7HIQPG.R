# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Dataset for: Adoption and Effects of Orange-Fleshed Sweetpotato in Malawi (market)

International Potato Center (CIP) and partners collaborated to develop orange-fleshed sweetpotato varieties, such as Chipika, Ana-Kwanire, Kadyaubwerere, Mathuthu, Kaphulira and Zondeni . These varieties were formally released in Malawi between 2009 and 2011 and they were heavily promoted by different development organizations in the country. Its success was attributed to its health related attributes, high yield, high seed quality, and good taste. A market survey to Malawian sweetpotato sellers was conducted from May to July 2019. The sample size includes 41 markets located in 34 EPA in 27 Districts.  Information was gathered on number of sweetpotato sellers, both OFSP and non-OFSP in the respective markets; quantity sold and price of sweetpotato varieties (Kenya, OFSP, non-OFSP local varieties, mixed local varieties); main sweetpotato substitute and its price. To obtain prices for standard volumes, piles of sweetpotato and cassava roots were weighed using a standard scale
"

issues <- "
	Prices in Thomas market (441 MWK/kg) and two supermarkets (790 and 1844) are much higher than elsewhere (median 146).
"

notes <- "
	One record per market and product on sale: sweetpotato of the variety Kenya, unmixed local varieties, orange-fleshed varieties (OFSP), a mix of varieties, and cassava.
	crop_price is the price of the unit on sale (mostly a heap) divided by its weight, which was measured with a scale.
	Kampini market has latitude 14.3188 instead of -14.3188.
	The price of the Kenya variety in the market with 30 roots of 30 kg for 200 MWK is NA; the weight is an error.
	NOT PROCESSED
	Numbers of women and men who sell sweetpotato, number of roots in the unit on sale, the day of the market, and substitute crops.
"

	uri <- "doi:10.21223/7HIQPG"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "crop_price",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 75
	)

	f <- ff[basename(ff) == "Market Survey.xlsx"]
	r <- carobiner::read.excel(f, sheet="market")

	d1 <- data.frame(
		record = r$"Questionnaire ID",
		country = "Malawi",
		# the survey has two districts for Lilongwe, and Mzimba South
		adm1 = carobiner::replace_values(gsub(" (East|West|South)$", "", trimws(r$"2. District")), "Nkhatabay", "Nkhata Bay"),
		location = carobiner::fix_name(trimws(r$"9. Name of Market"), "title"),
		latitude = as.numeric(r$"GPS Latitude"),
		longitude = as.numeric(r$"GPS Longitude"),
		elevation = as.numeric(r$"GPS Altitude"),
		date = as.character(as.Date(r$"5a. Interview date (DD-MM-YYYY)", "%d-%m-%Y"))
	)
	# one latitude has no minus sign
	d1$latitude <- -abs(d1$latitude)

	# weight, price and gender of the seller, by product
	d2 <- rbind(
		data.frame(record = d1$record, crop = "sweetpotato", variety = "Kenya", variety_type = "non-OFSP",
			kg = r$"15. KENYA: Weigh the roots in kilograms to TWO decimal places",
			price = r$"16a. KENYA: Price for the product weighed in Malawi Kwacha (MK)",
			sex = r$"16b. KENYA: Gender of the respondent"),
		data.frame(record = d1$record, crop = "sweetpotato", variety = "local", variety_type = "non-OFSP",
			kg = r$"18. LOCAL- UNMIXED: Weigh the roots in kilograms to TWO decimal places",
			price = r$"19a. LOCAL- UNMIXED: Price for the product weighed in Malawi Kwacha (MK)",
			sex = r$"19b. LOCAL- UNMIXED: Gender of the respondent"),
		data.frame(record = d1$record, crop = "sweetpotato", variety = NA, variety_type = "OFSP",
			kg = r$"21. OFSP: Weigh the roots in kilograms to TWO decimal places",
			price = r$"22a. OFSP: Price for the product weighed in Malawi Kwacha (MK)",
			sex = r$"22b. OFSP: Gender of the respondent"),
		data.frame(record = d1$record, crop = "sweetpotato", variety = "mixture", variety_type = NA,
			kg = r$"24. MIXED ROOTS: Weigh the roots in kilograms to TWO decimal places",
			price = r$"25a. MIXED ROOTS: Price for the product weighed in Malawi Kwacha (MK)",
			sex = r$"25b. MIXED ROOTS: Gender of the respondent"),
		# fresh roots in all markets
		data.frame(record = d1$record, crop = "cassava", variety = NA, variety_type = NA,
			kg = r$"27. Weigh the [main form cassava is sold] in kilograms to TWO decimal places",
			price = r$"28. Price of cassava weighed in MK",
			sex = NA)
	)
	# missing values
	d2$kg[d2$kg %in% c(0, 9999)] <- NA
	d2$price[d2$price %in% c(9999, 99999)] <- NA
	d2$crop_price <- d2$price / d2$kg
	d2$crop_price[which(d2$crop_price < 10)] <- NA
	d2$sex <- tolower(d2$sex)
	d2$kg <- d2$price <- NULL
	d2 <- d2[!is.na(d2$crop_price), ]

	d <- merge(d1, d2, by="record")
	d$record <- NULL
	d$currency <- "MWK"
	d$trial_id <- "market_survey_2019"
	d$geo_from_source <- TRUE
	d$geo_source <- "GPS"
	d$geo_uncertainty <- 100
	d$on_farm <- FALSE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
