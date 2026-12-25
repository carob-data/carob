# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Evaluation of different varieties of wheat, barley and triticale in Valle Altos (PV 2017)

Evaluation of different varieties of barley, triticale and wheat in Valles Altos region during agricultural cycle spring-summer 2017
"

issues <- "
	The metadata say June to December 2016, but the title and the data say spring-summer 2017.
	It is not clear which town 'Carranza HGO' (2281 m) is; its coordinates are uncertain.
	Fertilizer use and irrigation are not reported.
"

notes <- "
	One yield per variety and site.
	The year of the planting dates is changed from 2022 to 2017; the data were published in April 2022.
	Days to harvest are the same for all varieties of a site; used for the harvest date only.
	Observations are translated in variety_traits.
	NOT PROCESSED: 'Resumen de datos' has variety means; the other sheets are charts.
"

	uri <- "hdl:11529/10548675"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;flowering_days",
		carob_contributor = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 60
	)

	f1 <- ff[basename(ff) == "Resultados validación PV2017 VA.xlsx"]
	r1 <- carobiner::read.excel(f1, sheet="Datos", col_names=FALSE)

	x <- r1[-1, ]
	variety <- trimws(as.character(x[[2]]))
	keep <- !is.na(variety) & nzchar(variety)
	x <- x[keep, ]
	variety <- variety[keep]

	crop_raw <- trimws(as.character(x[[1]]))
	crop <- rep(NA_character_, length(crop_raw))
	crop[crop_raw == "Triticale"] <- "triticale"
	crop[crop_raw == "Cebada"] <- "barley"
	crop[crop_raw == "Trigo"] <- "wheat"

	place <- trimws(as.character(x[[3]]))
	state <- rep(NA_character_, length(place))
	state[grepl("MEX$", place)] <- "México"
	state[grepl("HGO$", place)] <- "Hidalgo"
	state[grepl("TLX$", place)] <- "Tlaxcala"
	loc <- sub(" (MEX|HGO|TLX)$", "", place)
	loc <- carobiner::fix_name(loc, "title")

	plant <- as.character(as.Date(as.numeric(x[[5]]), origin="1899-12-30"))
	plant <- sub("^2022", "2017", plant)
	days <- as.numeric(x[[7]])
	harv <- rep("2017", length(plant))
	ok <- !is.na(plant) & !is.na(days)
	harv[ok] <- as.character(as.Date(plant[ok]) + days[ok])

	obs <- trimws(as.character(x[[9]]))
	obs[obs %in% c("", "NA")] <- NA_character_
	traits <- rep(NA_character_, length(obs))
	traits[!is.na(obs) & grepl("^Precoz$", obs)] <- "early"
	traits[!is.na(obs) & grepl("Precoz pero con incidencia de roya", obs)] <- "early;rust incidence"
	traits[!is.na(obs) & grepl("Libre de roya\\. Cultivo vigoroso", obs)] <- "rust free;vigorous"
	traits[!is.na(obs) & grepl("Libre de roya\\. Buena cobertura", obs)] <- "rust free;good row cover"
	traits[!is.na(obs) & grepl("Libre de roya\\. Siembra en cobertuta", obs)] <- "rust free;full cover sowing"
	traits[!is.na(obs) & grepl("Poca cobertura en sistema de surcos", obs)] <- "poor furrow cover"
	traits[!is.na(obs) & grepl("Poca presencia de roya", obs)] <- "low rust;no grain damage"
	traits[!is.na(obs) & grepl("Buen amacollamiento", obs)] <- "good tillering;slow early growth;fast grain filling"
	traits[!is.na(obs) & grepl("Susceptible a la roya", obs)] <- "rust susceptible"

	checks <- c("Doña Josefa", "Esmeralda", "Maravilla", "Capuchona", "Bicentenario", "Norman")
	# Named checks / commercial references vs RSM breeding lines.
	i <- variety %in% checks | grepl("Norman", variety)
	traits[i] <- ifelse(is.na(traits[i]), "check", paste0("check;", traits[i]))

	d1 <- data.frame(
		country = "Mexico",
		adm1 = state,
		location = loc,
		trial_id = paste(loc, crop),
		crop = crop,
		variety = variety,
		treatment = variety,
		variety_traits = traits,
		elevation = as.numeric(x[[4]]),
		planting_date = plant,
		harvest_date = harv,
		flowering_days = as.numeric(x[[6]]),
		yield = as.numeric(x[[8]]) * 1000,
		yield_part = "grain",
		is_survey = FALSE,
		geo_from_source = FALSE
	)

	geo <- data.frame(
		location = c("Ajoloapan", "Apan", "Carranza", "Coatepec", "Juchitepec", "Lerma", "Nanacamilpa"),
		latitude = c(19.969, 19.711, 19.920, 19.376, 19.092, 19.286, 19.493),
		longitude = c(-99.048, -98.452, -98.960, -98.854, -98.878, -99.512, -98.535),
		geo_uncertainty = c(5000, 5000, 20000, 5000, 5000, 5000, 5000),
		geo_source = "LLM memory"
	)
	d <- merge(d1, geo, by="location", all.x=TRUE, sort=FALSE)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
