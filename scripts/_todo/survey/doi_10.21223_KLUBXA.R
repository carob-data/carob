# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Health crisis and quarantine measures in Peru: Effects on livelihoods of potato farmers: Potato producers survey

International Potato Center (CIP) and partners collaborated to develop strategies to improve welfare and nutrition of Andean potato producers in La Libertad, Juinin and Huancavelica. COVID-19 pandemic affected those interventions and there was a need to understand the project implication of COVID-19 measurements in production, consumption and commercialization of potatoes in those settings. A representative household survey  to Andean potato producers was conducted from June to July 2020. The sample size includes 214 households located in Andean communities from 8 provinces and 3 Departments.  The survey covered the four major domains: food security, labor availability, farm system resilience, and agricultural systems connectivity.
"

issues <- "
	Prices are recalled by farmers in a telephone interview, and often the same for all farmers in a village.
	Nine respondents have 'No' for consent, but did answer all questions; kept.
"

notes <- "
	A record in d is the most important crop of a household. long has its price last year (2019) and at the interview (2020).
	There is a price for 156 of the 214 households: 87 for 2019 and 144 for 2020. There are no areas or harvests.
	Prices are in soles per kg (dictionary); the authors converted arrobas and sacks.
	hhid is the survey code; the last of two equal codes (9 pairs, different villages or answers) got a suffix. ID is not unique.
	Two interview dates in September and one in March are typing errors; only the month (June 2020, as in that part of the file) is kept.
	Coordinates are centroids of the districts.
	market_type is where the crop was sold in the months before the interview.
	NOT PROCESSED
	Harvest, days worked and hired labour: only as more, less or the same as last year.
	Other crops, planned crops, seed and inputs; distance to the health centre.
	COVID-19 information and aid, technical assistance, food, migration, and concerns.
"

	uri <- "doi:10.21223/KLUBXA"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "crop_price",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_completion = 60
	)

	f <- ff[basename(ff) == "Encuesta Productores - La Libertad - Junin - Huancavelica - COVID-19.xlsx"]
	r <- carobiner::read.excel(f)

	# day-month-year, with different separators and typing errors (e.g. "13 - 06 - 2020", "09/O6/2020", "09/06/20202")
	date <- gsub("O", "0", gsub(" *[-/ ] *", "-", trimws(r$P_01)))
	date <- gsub("20202", "2020", date)
	date <- paste(substr(date, nchar(date)-3, nchar(date)), gsub("-", "", substr(date, nchar(date)-6, nchar(date)-5)), sprintf("%02d", as.integer(gsub("-.*", "", date))), sep="-")
	date[date %in% c("2020-03-15", "2020-09-08")] <- "2020-06"

	markets <- c("Acopiador en chacra"="trader at the farm", "Acopiador fuera del centro poblado"="trader outside the village",
		"Asociación/cooperativa"="cooperative", "Mercado local"="local market", "Mercado Huancayo"="Huancayo market", "Feria dominical"="weekly fair",
		"Comerciante en Feria"="weekly fair", "En casa"="home")
	market <- cbind(markets[r$P_30a], markets[r$P_30b], markets[r$P_30c])
	market <- apply(market, 1, \(i) paste(unique(i[!is.na(i)]), collapse=";"))
	market[market == ""] <- NA

	d <- data.frame(
		record_id = 1:nrow(r),
		hhid = make.unique(r$P_05, sep="_"),
		country = "Peru",
		adm1 = r$P_06a,
		adm2 = carobiner::fix_name(r$P_06b, "title"),
		adm3 = r$P_06c,
		location = carobiner::fix_name(r$P_06d, "title"),
		interview_date = date,
		survey_year = 2020L,
		sex = c(Masculino="male", Femenino="female")[r$P_03],
		crop = c(Papa="potato", Cebada="barley", Quinua="quinoa", Haba="faba bean", Linaza="linseed", "Maíz"="maize")[r$P_09],
		market_type = market,
		on_farm = TRUE,
		is_survey = TRUE
	)
	d$adm2[d$adm2 == "Sanchez Carrión"] <- "Sánchez Carrión"
	# a trial is a village
	d$trial_id <- paste(d$adm3, d$location, sep="-")

	# district centroids and radius
	geo <- data.frame(
		adm3 = c("Chugay", "Curgos", "Julcán", "Pataz", "Pias", "Paucara", "Rosario", "Acostambo", "Cochas", "Comas", "Heroínas Toledo", "Ingenio", "Pucara", "Sapallanga", "Apata"),
		longitude = c(-77.8022, -77.9551, -78.4615, -77.5892, -77.4868, -74.7267, -74.6, -75.0108, -75.1463, -75.0521, -75.2781, -75.2229, -75.1015, -75.1389, -75.2739),
		latitude = c(-7.8205, -7.845, -8.0713, -7.7361, -7.8933, -12.7198, -12.7423, -12.4118, -11.6087, -11.6674, -11.8399, -11.8543, -12.1822, -12.1135, -11.6839),
		geo_uncertainty = c(11300, 5600, 8400, 11400, 9900, 8400, 5600, 7300, 5100, 17800, 2300, 4000, 6000, 6200, 11600),
		geo_from_source = FALSE,
		geo_source = "https://github.com/juaneladio/peru-geojson"
	)
	d <- merge(d, geo, by="adm3", all.x=TRUE)
	d <- d[order(d$record_id), ]

	last <- data.frame(record_id = 1:nrow(r), date = "2019", crop_price = as.numeric(r$P_25b))
	now <- data.frame(record_id = 1:nrow(r), date = date, crop_price = as.numeric(r$P_25c))
	long <- rbind(last, now)
	long <- long[!is.na(long$crop_price), ]
	long$currency <- "PEN"

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
