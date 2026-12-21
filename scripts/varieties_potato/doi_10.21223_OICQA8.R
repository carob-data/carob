# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Dataset for: National Performance Trials and Durability, Uniformity and Stability data

National performance trials and durability data.
"

issues <- "
	No planting/harvest dates, fertilizer rates, irrigation, yield moisture, or replicate-level rows.
	Coordinates for the six Kenyan NPT sites are from gazetteer (geo_from_source = FALSE).
	The MEAN column is the mean of Embu, Kianjai, Mabanga and Maragua only; Kabete and Mois Bridge are not included, and the reason is not given.
	Five site yields are 0 (4 at Maragua, 1 at Mabanga); they are kept because MEAN includes them.
	The year of the trials is not given.
"

notes <- "
	Site columns in 01_Yield-data.xlsx are fresh tuber yields in t/ha (per 03_2YR COMBINED MEANS.xlsx header \"TOTAL TUBER WGT T_HA\"); empty \".\" cells are omitted.
	Not processed: 01_Yield-data.xlsx: TYPE (TABLE/PROCESSING), NPT YRS, DUS YRS, and MEAN (across-site mean).
	Not processed: 02_COMBINED_MEANS.xlsx, 03_2YR COMBINED MEANS.xlsx, 04_Stability.xlsx: across-site combined means, disease scores, and stability statistics.
"

	uri <- "doi:10.21223/OICQA8"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield",
		carob_contributor = "Maryam Yahya",
		carob_date = "2026-12-21",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90,
		carob_effort = 1
	)

	f <- ff[basename(ff) == "01_Yield-data.xlsx"]
	r <- carobiner::read.excel(f, sheet="Yield-data", na=c("", "NA", "."))
	sites <- c("EMBU", "KABETE", "KIANJAI", "MABANGA", "MARAGUA", "MOIS BRIDGE")
	parts <- lapply(sites, function(s) {
		data.frame(
			variety = r$EXP_NAME,
			location = tools::toTitleCase(tolower(s)),
			yield = as.numeric(r[[s]]) * 1000
		)
	})
	d <- do.call(rbind, parts)
	d <- d[!is.na(d$yield), ]

	# Gazetteer coordinates for Kenyan KALRO/NPT sites
	geo <- data.frame(
		location = c("Embu", "Kabete", "Kianjai", "Mabanga", "Maragua", "Mois Bridge"),
		adm1 = c("Embu", "Kiambu", "Meru", "Bungoma", "Murang'a", "Uasin Gishu"),
		latitude = c(-0.538, -1.251, 0.133, 0.625, -0.793, 0.878),
		longitude = c(37.458, 36.744, 37.767, 34.617, 37.131, 35.121),
		geo_uncertainty = 5000,
		geo_source = "gazetteer",
		geo_from_source = FALSE
	)
	d <- merge(d, geo, by="location", all.x=TRUE)
	d$country <- "Kenya"
	d$crop <- "potato"
	d$variety_code <- ifelse(grepl("^CIP", d$variety), d$variety, NA)
	chk <- c(SHANGI = "Shangi", "DUTCH ROBYJIN" = "Dutch Robjyn", TIGONI = "Tigoni", ASANTE = "Asante")
	i <- d$variety %in% names(chk)
	d$variety[i] <- chk[d$variety[i]]
	d$treatment <- d$variety
	d$yield_part <- "tubers"
	d$yield_isfresh <- TRUE
	d$trial_id <- paste(d$location, "NPT", sep="_")
	d$on_farm <- NA
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
