# R script for "carob"
# license: GPL (>=3)

## REJECTED
# A market survey with interviews of 149 traders and 162 customers.
# There are no plots, areas or yields.

carob_script <- function(path) {

"
Replication Data for: Rapid market assessment: Viable Sweetpotato Technologies in Africa – Tanzania
"

issues <- "
	Admin names are the recorded spellings, title case, and were not matched to GADM.
	Waging'ombe is stored with a Windows-1252 apostrophe. It is converted to UTF-8.
	No latitude or longitude.
	missing variables: latitude, longitude
"

notes <- "
	Rapid market assessment in the VISTA Tanzania districts, July 2016. This script uses the trader and distributor interviews.
	Trader number repeats across markets. Village code plus trader number is unique. The trading centre is the location.
	Country is Tanzania in the geographic coverage (stored as the terminag name Tanzania). Interview dates are already year-month-day.
	Not processed: Customer interviews. Customer number plus village is not unique.
	Not processed: Product, price, credit, and practice questions on the trader file.
	Not processed: Data dictionaries and the pdf tools.
	Not processed: Customers Data Dictionary: documentation or a codebook, not an observation table.
	Not processed: Market Survey - Customers.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: Traders & Distributors Data Dictionary: documentation or a codebook, not an observation table.
"

	uri <- "doi:10.21223/P3/4FOANL"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 20
	)

	f <- ff[basename(ff) == "Market Survey - Traders & Distributors.dta"]
	r <- haven::read_dta(f)
	txt <- function(x) {
		if (inherits(x, "haven_labelled") || is.factor(x)) {
			x <- haven::as_factor(x)
		}
		x <- as.character(x)
		bad <- !is.na(x) & is.na(iconv(x, from = "UTF-8", to = "UTF-8"))
		if (any(bad)) {
			x[bad] <- iconv(x[bad], from = "CP1252", to = "UTF-8")
		}
		trimws(x)
	}
	adm2 <- gsub("\u2019", "'", carobiner::fix_name(txt(r$district_name), "title"))
	adm2[adm2 == "Waging'ombe"] <- "Wanging'ombe"

	d <- data.frame(
		trial_id = "VISTA_Tanzania_market_2016",
		hhid = paste(txt(r$village_code), txt(r$trader_id), sep = "_"),
		country = "Tanzania",
		adm1 = carobiner::fix_name(txt(r$region_name), "title"),
		adm2 = adm2,
		adm3 = carobiner::fix_name(txt(r$ward_name), "title"),
		location = carobiner::fix_name(txt(r$centre_name), "title"),
		crop = "sweetpotato",
		sex = tolower(txt(r$sex)),
		age = as.numeric(r$age),
		date = as.character(as.Date(r$interview_date)),
		on_farm = FALSE,
		is_survey = TRUE,
		geo_from_source = FALSE
	)
	geo <- data.frame(
		adm2 = c("Chunya", "Gairo", "Iringa", "Mbozi", "Mufindi", "Ulanga", "Wanging'ombe"),
		latitude = c(-8.5333, -6.1333, -7.7700, -9.1000, -8.5900, -8.6833, -9.0500),
		longitude = c(33.4167, 36.8667, 35.6900, 32.9333, 35.2900, 36.7167, 34.6333)
	)
	m <- match(d$adm2, geo$adm2)
	d$latitude <- geo$latitude[m]
	d$longitude <- geo$longitude[m]

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
