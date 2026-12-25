# R script for "carob"
# license: GPL (>=3)

## REJECTED
# Duplicate of hdl:11529/2188664, which is kept. 280 of the 281 samples are also in hdl:11529/2188664. That dataset has the farm codes that are needed to merge the soil
# samples with the crop cuts (hdl:11529/10548143). The one sample that is only here (and that is lost) is from Kilimamzinga (Tanga).
# hdl:11529/10548307 (TAMASA Tanzania compilation) also has the same soil data

## NOTES
# TAMASA Tanzania baseline yield survey soil samples (2015); Revised_Data sheet is used (Raw_Data is empty).
# Variables sheet: total C and total N are %, pH is in water, and Mehlich-3 nutrients (Al, Ca, S, Mn, P, Zn, K, Mg, Na, Fe, B) are mg/kg.
# EC.S is labelled dS/m in the Variables sheet, but values (33.5-240.5, median 69.8) are uS/cm (consistent with AfSIS/TAMASA EC.S); converted to mS/cm (/ 1000).
# Total N (%) -> soil_N_total (mg/kg, * 10000); GPS_Precision is m; Depth strings (en dash, 0-20 and 20-50 cm) are parsed into depth_top and depth_bottom.
# Abstract mentions Northern zone, but Revised_Data contains Eastern and Southern Highlands zones only.

## ISSUES
# Soil Ca exceeds terminag valid_max on calcareous samples (up to 29959 mg/kg); kept as reported.


## NOT PROCESSED
# Fname: farmer personal name (PII).
# LabID: laboratory ID missing on several rows (sample_id uses SSID + depth).
# Metadata, Variables, Raw_Data (empty), Data_History sheets.

carob_script <- function(path) {

"
TAMASA Tanzania Baseline Yield Survey Soil data for 2015

This dataset consists of soil data from Baseline Yield Survey conducted in Southern Highlands, Northern and Eastern Zones in Tanznaia. These data are associated, by location, with the yield data collected under the same baseline survey for the same areas and time period.
"

	uri <- "hdl:11529/10548219"
	group <- "soil_samples"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = "TAMASA",
		design = NA,
		data_type = "survey",
		carob_contributor = "Robert Hijmans",
		carob_date = "2026-12-13",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 85,
		carob_effort = 0.1
	)

	f <- ff[basename(ff) == "TAMASA_BYS_2015_Soil_Data.xlsx"]
	r <- carobiner::read.excel(f, sheet="Revised_Data", fix_names=TRUE)

	parts <- strsplit(as.character(r$Depth), "[^0-9.]+")
	top <- as.numeric(vapply(parts, function(z) z[1], ""))
	bot <- as.numeric(vapply(parts, function(z) z[2], ""))
	when <- carobiner::parse_dates(r$Date, order="dmy")

	id <- paste(trimws(as.character(r$SSID)), top, bot, sep="_")
	seqn <- ave(seq_along(id), id, FUN=seq_along)
	dup <- duplicated(id) | duplicated(id, fromLast=TRUE)
	id[dup] <- paste(id[dup], seqn[dup], sep="_")

	d <- data.frame(
		sample_id = id,
		country = carobiner::fix_name(trimws(r$Country), "title"),
		region = carobiner::fix_name(trimws(r$Zone), "title"),
		adm1 = carobiner::fix_name(trimws(r$Region), "title"),
		adm2 = carobiner::fix_name(gsub("_", " ", trimws(r$District), fixed=TRUE), "title"),
		adm3 = carobiner::fix_name(gsub("_", " ", trimws(r$Ward), fixed=TRUE), "title"),
		location = carobiner::fix_name(gsub("_", " ", trimws(r$Village), fixed=TRUE), "title"),
		latitude = r$Latitude,
		longitude = r$Longitude,
		elevation = r$Altitude,
		geo_uncertainty = r$GPS_Precision,
		depth_top = top,
		depth_bottom = bot,
		date = when,
		soil_sample_date = when,
		soil_C_total = r$C,
		soil_pH = r$pH,
		soil_Al = r$Al,
		soil_Ca = r$Ca,
		# EC.S values (33.5-240.5) are uS/cm despite "dS/m" label in Variables sheet; / 1000 -> mS/cm
		soil_EC = r$EC.S / 1000,
		soil_S = r$S,
		soil_Mn = r$Mn,
		soil_P = r$P,
		soil_Zn = r$Zn,
		soil_K = r$K,
		soil_Mg = r$Mg,
		soil_Na = r$Na,
		soil_Fe = r$Fe,
		soil_B = r$B,
		# Variables sheet: total N is % by weight -> mg/kg
		soil_N_total = r$N * 10000,
		on_farm = TRUE,
		is_survey = TRUE,
		geo_from_source = TRUE
	)

	soilmeta <- data.frame(
		variable = "soil_P",
		method = "Mehlich3"
	)

	carobiner::write_files(path, meta, d, var_meta=soilmeta)
}
