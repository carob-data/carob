# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# crop_area: area planted with the crop by the household in the 2020-2021 season (ha)
# main_crop: is this the most important crop of the household?

## NEW VALUES
# crop: oca; Oxalis tuberosa
# crop: ulluco; Ullucus tuberosus (olluco)
# crop: mashua; Tropaeolum tuberosum

carob_script <- function(path) {

"
Impacto Productivo y Social del Covid-19 en Productores de papa de la Sierra Norte del Perú en 2021

During 2020, the challenges created by the COVID-19 health crisis were critical and household livelihood were affected and created challenges for everybody. In order to understand the extent of the crisis, challenges and measures taken to overcome the crisis, we conducted a mid-term survey to understand how COVID-19 has affected rural families. The survey corresponds to the following sections: (1) General information, (2) Informed consent, (3) Crop production, (4) COVID-19 knowledge, (5) mitigation measures, (6) migration and health services, (7) General comments, (8) Farewell.
"

issues <- "
	Prices are recalled by farmers and often the same for all farmers in a village.
	The price of household 4 is 18 (last season) and 12 (now) soles in the text, but 12 and 18 in the columns; the latter are used.
	Question 31 is about new crops, but 32 farmers gave the area of their main crop; it may not be complete.
"

notes <- "
	A record in d is a crop of a household: its most important crop (main_crop is TRUE), or a crop with an area in question 31.
	long has the price of the main crop in the 2019-2020 (date 2020) and 2020-2021 season (interview date).
	There is a price for 73 of the 74 households. There are no harvests, so there is no yield.
	Prices were in soles per arroba; the authors converted these to kg with 11.34 kg (25 pounds).
	Areas were in m2 or parts of a hectare, converted to m2 by the authors.
	hhid is the ID, because one survey code (AC-20) is used for two households. The codes are not those of the survey in 2020 (KLUBXA).
	The date of household 63 was read as 9 November by Excel; it is 11 September.
	Coordinates are centroids of the districts.
	hired_labour is about the harvest of 2020-2021.
	NOT PROCESSED
	Crops and areas planned for the next season (question 32), and other important crops (question 11; names only).
	Harvest, seed and hired labour: only as more, less or the same as last year.
	COVID-19 information and aid, technical assistance, food, migration, and concerns.
"

	uri <- "doi:10.21223/PREYUF"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		data_organization = "CIP; PATAZ",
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

	f <- ff[basename(ff) == "01_DataSet_COVID-19_La Libertad_2021.xlsx"]
	r <- carobiner::read.excel(f)

	date <- gsub("/", "-", r$P01)
	# an Excel serial number for 2021-11-09, with day and month swapped
	date[date == "44509"] <- "11-09-2021"
	date <- as.character(as.Date(date, "%d-%m-%Y"))

	d1 <- data.frame(
		hhid = as.character(r$ID),
		country = "Peru",
		adm1 = r$P06a,
		adm2 = r$P06b,
		adm3 = r$P06c,
		location = r$P06d,
		interview_date = date,
		survey_year = 2021L,
		sex = c(M="male", F="female")[r$P03],
		on_farm = TRUE,
		is_survey = TRUE
	)
	# a trial is a village
	d1$trial_id <- paste(d1$adm3, d1$location, sep="-")

	# district centroids and radius
	geo <- data.frame(
		adm3 = c("Chugay", "Curgos", "Julcán", "Pataz", "Pias"),
		longitude = c(-77.8022, -77.9551, -78.4615, -77.5892, -77.4868),
		latitude = c(-7.8205, -7.845, -8.0713, -7.7361, -7.8933),
		geo_uncertainty = c(11300, 5600, 8400, 11400, 9900),
		geo_from_source = FALSE,
		geo_source = "https://github.com/juaneladio/peru-geojson"
	)
	d1 <- merge(d1, geo, by="adm3", all.x=TRUE)

	crops <- c("papa"="potato", "maíz"="maize", "maiz"="maize", "trigo"="wheat", "arveja"="pea", "habas"="faba bean", "chocho"="tarwi", "oca"="oca",
		"olluco"="ulluco", "mashua"="mashua", "quinua"="quinoa", "cebada"="barley", "lenteja"="lentil", "avena"="oats", "tomate"="tomato", "verdura"="vegetable")

	d2 <- data.frame(
		hhid = as.character(r$ID),
		crop = crops[r$P09],
		main_crop = TRUE,
		market_type = c("Acopiador en chacra;"="trader at the farm", "Mercado local/ Asociación/cooperativa;"="local market;cooperative")[trimws(r$P25)],
		hired_labour = r$P15 != "No se aplica /No suelo contratar jornales"
	)
	d3 <- rbind(
		data.frame(hhid = as.character(r$ID), crop = crops[r$P31Acul], crop_area = as.numeric(r$P31Aarem2) / 10000),
		data.frame(hhid = as.character(r$ID), crop = crops[r$P31Bcul], crop_area = as.numeric(r$P31Barem2) / 10000),
		data.frame(hhid = as.character(r$ID), crop = crops[r$P31Ccul], crop_area = as.numeric(r$P31Carem2) / 10000)
	)
	d3 <- d3[!is.na(d3$crop), ]
	d2 <- merge(d2, d3, by=c("hhid", "crop"), all=TRUE)
	d2$main_crop[is.na(d2$main_crop)] <- FALSE

	d <- merge(d1, d2, by="hhid")
	d <- d[order(as.integer(d$hhid), !d$main_crop), ]
	d$record_id <- 1:nrow(d)

	last <- data.frame(hhid = as.character(r$ID), date = "2020", crop_price = as.numeric(r$P22.PrecioAntesSoles))
	now <- data.frame(hhid = as.character(r$ID), date = date, crop_price = as.numeric(r$P22.PrecioActualSoles))
	long <- rbind(last, now)
	long <- long[!is.na(long$crop_price), ]
	long$currency <- "PEN"
	long <- merge(d[d$main_crop, c("hhid", "record_id")], long, by="hhid")
	long$hhid <- NULL

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
