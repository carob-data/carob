# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Evaluation of different varieties of wheat, barley and triticale in Valle Altos (PV 2017)

Evaluation of different varieties of barley, triticale and wheat in Valles Altos region during agricultural cycle spring-summer 2017
"

	issues <- "
	Excel planting serials fall in 2022 while the title says PV 2017; dates kept as recorded.
	on_farm, irrigated, and fertilizer are not stated.
	"

	notes <- "
	Variety means of triticale, barley, and wheat from the Datos sheet. Yield is t/ha, stored as kg/ha.
	Place names carry state abbreviations MEX, HGO, TLX.
	Planting dates are Excel serials. Days to harvest are maturity_days; harvest_date is planting plus those days when present.
	Observation notes are translated into variety_traits.
	Site coordinates are approximate town centroids (geo_from_source = FALSE).
	Missing: yield_moisture, N_fertilizer, P_fertilizer, K_fertilizer.
	Not processed: Resumen de datos: repeats variety means.
	Not processed: Trigo, Cebada, and Triticale sheets: not readable as tables (corrupt workbook refs).
	Not processed: Observaciones qualitative notes are mapped into variety_traits when present.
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
		response_vars = "yield;flowering_days;maturity_days",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 60,
		carob_effort = 0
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
	days <- as.numeric(x[[7]])
	harv <- rep(NA_character_, length(plant))
	ok <- !is.na(plant) & !is.na(days)
	harv[ok] <- as.character(as.Date(plant[ok]) + days[ok])

	obs <- trimws(as.character(x[[9]]))
	obs[obs %in% c("", "NA")] <- NA_character_
	traits <- rep(NA_character_, length(obs))
	traits[!is.na(obs) & grepl("^Precoz$", obs)] <- "early"
	traits[!is.na(obs) & grepl("Precoz pero con incidencia de roya", obs)] <- "early; rust incidence"
	traits[!is.na(obs) & grepl("Libre de roya\\. Cultivo vigoroso", obs)] <- "rust free; vigorous"
	traits[!is.na(obs) & grepl("Libre de roya\\. Buena cobertura", obs)] <- "rust free; good row cover"
	traits[!is.na(obs) & grepl("Libre de roya\\. Siembra en cobertuta", obs)] <- "rust free; full cover sowing"
	traits[!is.na(obs) & grepl("Poca cobertura en sistema de surcos", obs)] <- "poor furrow cover"
	traits[!is.na(obs) & grepl("Poca presencia de roya", obs)] <- "low rust; no grain damage"
	traits[!is.na(obs) & grepl("Buen amacollamiento", obs)] <- "good tillering; slow early growth, fast fill"
	traits[!is.na(obs) & grepl("Susceptible a la roya", obs)] <- "rust susceptible"

	checks <- c("Doña Josefa", "Esmeralda", "Maravilla", "Capuchona", "Bicentenario", "Norman")
	# Named checks / commercial references vs RSM breeding lines.
	variety_type <- ifelse(variety %in% checks | grepl("Norman", variety), "check", NA_character_)

	d1 <- data.frame(
		country = "Mexico",
		adm1 = state,
		location = loc,
		trial_id = paste(loc, crop),
		crop = crop,
		variety = variety,
		treatment = variety,
		variety_type = variety_type,
		variety_traits = traits,
		elevation = as.numeric(x[[4]]),
		planting_date = plant,
		harvest_date = harv,
		flowering_days = as.numeric(x[[6]]),
		maturity_days = days,
		yield = as.numeric(x[[8]]) * 1000,
		yield_part = "grain",
		on_farm = NA,
		is_survey = FALSE,
		irrigated = NA,
		geo_from_source = FALSE
	)

	geo <- data.frame(
		location = c("Ajoloapan", "Apan", "Carranza", "Coatepec", "Juchitepec", "Lerma", "Nanacamilpa"),
		latitude = c(19.969, 19.711, 19.920, 19.376, 19.092, 19.286, 19.493),
		longitude = c(-99.048, -98.452, -98.960, -98.854, -98.878, -99.512, -98.535),
		geo_uncertainty = rep(5000, 7),
		geo_source = "approximate town centroid"
	)
	d <- merge(d1, geo, by="location", all.x=TRUE, sort=FALSE)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
