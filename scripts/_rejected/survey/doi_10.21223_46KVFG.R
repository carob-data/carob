# R script for "carob"
# license: GPL (>=3)

## REJECTED
# This is a survey of 44 authorities and other stakeholders (government, agriculture, health) about the effects of COVID-19.
# There are no farms, crop areas, harvests or yields; the answers are opinions in text.

carob_script <- function(path) {

"
Dataset for: Health crisis and quarantine measures in Peru: Effects on livelihoods of potato farmers: Stakeholders survey

International Potato Center (CIP) and partners collaborated to develop strategies to improve welfare and nutrition of Andean potato producers in La Libertad, Juinin and Huancavelica. COVID-19 pandemic affected those interventions and there was a need to understand the project implication of COVID-19 measurements in production, consumption and commercialization of potatoes in those settings. A stakeholder survey from Andean potato producing areas was conducted from June to July 2020. The sample size includes 44 stakeholders located in Andean communities from 8 provinces and 3 Departments. The survey covered the four major domains: food security, labor availability, farm system resilience, and agricultural systems connectivity.
"

issues <- "
	No plot coordinates, yield, or crop measurements.
	The description spells the department Juinin. The region column is kept as recorded.
	write_files: missing carob_contributor, latitude, longitude.
"

notes <- "
	Stakeholder interviews, June to July 2020. The rows are authorities, not potato plots. Country Peru is in the title. Region, province, district, and populated center are P07a to P07d.
	Interview dates are day-month-year. 26-6-2020 and 06-07-2020 both occur. Day-month-year fits the June to July window in the description.
	Names and telephone numbers are not copied.
	Not processed: P02 Nombre de la autoridad and P05 Número de teléfono: personal identifiers.
	Not processed: P03 Cargo, P03a Genero, P03b Sector, P04 Institución, P06 Código de la Encuesta: respondent and form fields.
	Not processed: P08 through P16: open answers on consent, COVID effects on crops and sales, mobility, migration, aid, health, and food supply. They are not standardized measurements.
	Not processed: Diccionario_Encuesta_Autoridades.xlsx and the PDF questionnaire repeat the dictionary in the workbook.
"

	uri <- "doi:10.21223/46KVFG"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 35
	)

	f <- ff[basename(ff) == "Encuesta Autoridades - La Libertad - Junin - Huancavelica - COVID-19.xlsx"]
	r <- carobiner::read.excel(f, sheet="Autoridades")

	parse_dmy <- function(x) {
		x <- gsub("/", "-", trimws(as.character(x)), fixed=TRUE)
		out <- rep(NA_character_, length(x))
		for (i in seq_along(x)) {
			if (is.na(x[i]) || !nzchar(x[i])) next
			p <- strsplit(x[i], "-", fixed=TRUE)[[1]]
			if (length(p) != 3) stop("unparsed interview date: ", x[i])
			day <- as.integer(p[1])
			month <- as.integer(p[2])
			year <- as.integer(p[3])
			if (any(is.na(c(day, month, year))) || month > 12 || day > 31 || day < 1) {
				stop("unparsed interview date: ", x[i])
			}
			out[i] <- sprintf("%04d-%02d-%02d", year, month, day)
		}
		out
	}

	d <- data.frame(
		hhid = as.character(r$ID),
		date = parse_dmy(r$P01),
		country = "Peru",
		adm1 = trimws(as.character(r$P07a)),
		adm2 = trimws(as.character(r$P07b)),
		adm3 = trimws(as.character(r$P07c)),
		location = trimws(as.character(r$P07d)),
		geo_from_source = FALSE,
		is_survey = TRUE,
		on_farm = NA,
		trial_id = "stakeholders_Peru_2020"
	)
	d$location[!nzchar(d$location)] <- NA_character_
	d$adm2[!nzchar(d$adm2)] <- NA_character_
	d$adm3[!nzchar(d$adm3)] <- NA_character_
	geo <- data.frame(
		adm2 = c("Acobamba", "Castro Virreyna", "Huancavelica", "Huancayo", "Julcán", "Pataz", "Sanchez Carrión", "Tayacaja"),
		latitude = c(-12.842, -13.283, -12.786, -12.065, -8.046, -7.737, -7.813, -12.400),
		longitude = c(-74.572, -75.317, -74.976, -75.205, -78.487, -77.603, -78.048, -74.867)
	)
	d <- merge(d, geo, by = "adm2", all.x = TRUE)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
