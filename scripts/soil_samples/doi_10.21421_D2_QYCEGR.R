# R script for "carob"
# license: GPL (>=3)

## NOTES
# Bhoochetana project: farmer-field soil health data from Karnataka, India.
# About 92,900 soil samples were collected from farmers' fields in 30 districts
#   of Karnataka by stratified random sampling, and analysed
#   for OC, available P, K, Zn, B, S, pH and EC to make taluk-level fertilizer recommendations.
# OC is organic carbon in % -> soil_SOC. EC in dS/m (= mS/cm) -> soil_EC.
# Available P, K, S, Zn, B, Fe, Cu and Mn are taken as mg/kg.

# Entry 56024 is an error in the data and is removed.

## ISSUES
# No coordinates in the data; latitude and longitude are missing.
#  sampling depth are not given in the dataset.

carob_script <- function(path) {

"
Karnataka soil health data, Bhoochetana project.

The study conducted by the International Crops Research Institute for the Semi-Arid Tropics (ICRISAT)
in Karnataka included data from 3776 crop-cutting studies on various crops such as cereals, pulses and
oilseeds, covering different taluks of Karnataka. This dataset has plot-level soil health data from
farmers' fields in Karnataka, collected under the Bhoochetana project.
"

	uri <- "doi:10.21421/D2/QYCEGR"
	group <- "soil_samples"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=5,
		data_organization = "ICRISAT",
		publication = "doi:10.1016/j.worlddev.2016.12.012",
		project = "Bhoochetana",
		design = "stratified random sampling of farmers' fields",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		notes = NA,
		carob_date = "2026-12-23",
		carob_contributor = "Ajith S",
		carob_completion = 80,
		carob_effort = 0.5
	)

	f <- ff[basename(ff) == "Karnataka soil profile.tab"]
	x <- readLines(f, warn=FALSE)
	# entry 56024  is broken over two lines by a quote in the farmer name; removed it
	x <- x[!grepl('"\\"', x, fixed=TRUE)]
	r <- read.delim(text=x, quote="", na.strings=c("", "NA", "-", "(blank)"), check.names=FALSE)
	r[] <- lapply(r, function(v) {
		v <- trimws(gsub('"', "", v))
		v[v %in% c("", "NA", "-", "(blank)")] <- NA
		v
	})
	names(r) <- tolower(trimws(names(r)))

	d <- data.frame(
		country = "India",
		adm1 = "Karnataka",
		adm2 = trimws(r$district),
		adm3 = trimws(r$taluk),
		location = trimws(r$village),
		geo_from_source = FALSE,
		hhid = trimws(as.character(r$farmer_number)),
		soil_type = trimws(r$soil_type),
		soil_pH = as.numeric(r$ph),
		soil_EC = as.numeric(r$ec),
		soil_SOC = as.numeric(r$oc),
		soil_P = as.numeric(r$av_p),
		soil_K = as.numeric(r$av_k),
		soil_S = as.numeric(r$av_s),
		soil_Zn = as.numeric(r$av_zn),
		soil_B = as.numeric(r$av_b),
		soil_Fe = as.numeric(r$av_fe),
		soil_Cu = as.numeric(r$av_cu),
		soil_Mn = as.numeric(r$av_mn),
		on_farm = TRUE,
		is_survey = TRUE
	)

	carobiner::write_files(path, meta, d)
}
