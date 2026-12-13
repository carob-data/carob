# R script for "carob"
# license: GPL (>=3)

## NOTES
# Soil inorganic N after mineral N and Gliricidia treatments on maize at Yala, Kenya (Siaya) and Tumbi, Tanzania (Tabora) (Tully et al., 2016, doi:10.1890/15-1518.1).
# Exact site coordinates come from Tully et al. (2016): Yala (0°09'39.9" N, 34°40'18.1" E) and Tumbi (5°04'34.1" S, 32°41'33.8" E), geo_uncertainty = 1000 m.
# ConcNO3 and ConcNH4 (ug/g = mg/kg) -> soil_NO3 and soil_NH4; kgNperha -> soil_N_min_total (kg/ha).
# WeeklyKCl files are 0-15 cm topsoil with KCl-extractable pH (soil_pH_KCl); deep-profile files (0-400 cm) report pH without extractant (soil_pH).
# GLIR / Glir plots at Tumbi received Gliricidia sepium leaves (OM_used = TRUE, OM_type = "Gliricidia sepium leaves"); numeric treatments are mineral N rates (kg N/ha).

## ISSUES
# Deep-profile depths (up to 400 cm) exceed terminag valid_max (200 cm); kept as reported.
# One topsoil nitrate reading is slightly negative (-0.004 mg/kg, blank correction); kept as reported.
# Mineral N rate on GLIR/Glir plots (if any) is not stated in the CSVs; N_fertilizer left NA on those rows.

## NOT PROCESSED
# 2014_CIAT_DP.csv: lacks site and plot identifiers.
# PlantRow / Plant/Row (sampling position relative to maize row), Collection, DepthMid, DepthCat, DepthDist, Yr1NO3, Yr1NH4.

carob_script <- function(path) {

"
Data from: Effects of fertilizer on inorganic soil N in East Africa maize systems: vertical distributions and temporal dynamics

Fertilizer trials were established on a clayey soil in Yala, Kenya, and on a sandy soil in Tumbi, Tanzania, with application rates of 0-200 kg N/ha/yr. Soil profiles were collected (0-400 cm) annually. Topsoils (0-15 cm) were collected every 3-6 weeks.
"

	uri <- "doi:10.5061/dryad.5qr62"
	group <- "soil_samples"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=NA,
		data_organization = "UMD",
		publication = "doi:10.1890/15-1518.1",
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "treatment; N_fertilizer; OM_used; OM_type",
		response_vars = "soil_NO3; soil_NH4; soil_N_min_total",
		carob_contributor = NA,
		carob_date = "2026-12-13",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 75,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "WeeklyKCl_KE.csv"]
	f2 <- ff[basename(ff) == "WeeklyKCl_TZ.csv"]
	f3 <- ff[basename(ff) == "Initial_DP_KETZ_zeroN.csv"]
	f4 <- ff[basename(ff) == "Yr2_DP_KETZ_zero200.csv"]
	f5 <- ff[basename(ff) == "Yr2_DP_TZ_Glir75.csv"]

	r1 <- read.csv(f1, check.names=FALSE)
	r2 <- read.csv(f2, check.names=FALSE)
	r3 <- read.csv(f3, check.names=FALSE)
	r4 <- read.csv(f4, check.names=FALSE)
	r5 <- read.csv(f5, check.names=FALSE)

	# Helper to standardize one topsoil or deep-profile table into Carob columns
	fmt_tbl <- function(r, loc_code=NULL, topsoil=FALSE) {
		code <- if (is.null(loc_code)) toupper(trimws(as.character(r$Location))) else rep(loc_code, nrow(r))
		if (topsoil) {
			top <- rep(0, nrow(r))
			bot <- rep(15, nrow(r))
		} else {
			ds <- gsub("[[:space:]]", "", gsub("to", "-", as.character(r$Depth)))
			sp <- strsplit(ds, "-", fixed=TRUE)
			top <- as.numeric(vapply(sp, function(z) z[1], ""))
			bot <- as.numeric(vapply(sp, function(z) z[2], ""))
		}
		trt <- trimws(as.character(r$Treatment))
		is_glir <- tolower(trt) %in% c("glir", "gliricidia")
		nstr <- sub(" N$", "", trt)
		nstr[is_glir | !nzchar(nstr)] <- NA_character_
		dt <- if ("Date" %in% names(r)) as.character(as.Date(trimws(as.character(r$Date)), "%d-%b-%y")) else rep(NA_character_, nrow(r))
		yr <- if ("Year" %in% names(r)) as.character(r$Year) else substr(dt, 1, 4)
		locname <- unname(c(KE = "Yala", TZ = "Tumbi")[code])
		data.frame(
			country = unname(c(KE = "Kenya", TZ = "Tanzania")[code]),
			adm1 = unname(c(KE = "Siaya", TZ = "Tabora")[code]),
			location = locname,
			# Study site coordinates from Tully et al. (2016), doi:10.1890/15-1518.1
			latitude = unname(c(KE = 0.1611, TZ = -5.0761)[code]),
			longitude = unname(c(KE = 34.6717, TZ = 32.6927)[code]),
			geo_uncertainty = 1000,
			trial_id = ifelse(is.na(yr), locname, paste(locname, yr, sep="_")),
			plot_id = paste(r$Plot, r$Block, sep="-"),
			sample_id = if ("ID" %in% names(r)) as.character(r$ID) else paste(code, yr, r$Plot, r$Block, r$Depth, sep="_"),
			crop = "maize",
			treatment = trt,
			N_fertilizer = as.numeric(nstr),
			OM_used = is_glir,
			OM_type = ifelse(is_glir, "Gliricidia sepium leaves", "none"),
			date = dt,
			soil_sample_date = dt,
			depth_top = top,
			depth_bottom = bot,
			soil_NO3 = as.numeric(r$ConcNO3),
			soil_NH4 = as.numeric(r$ConcNH4),
			soil_bd = if ("BulkD" %in% names(r)) as.numeric(r$BulkD) else rep(NA_real_, nrow(r)),
			soil_pH_KCl = if (topsoil) as.numeric(r$pH) else rep(NA_real_, nrow(r)),
			soil_pH = if (topsoil) rep(NA_real_, nrow(r)) else as.numeric(r$pH),
			soil_N_min_total = if ("kgNperha" %in% names(r)) as.numeric(r$kgNperha) else rep(NA_real_, nrow(r)),
			geo_from_source = TRUE,
			is_survey = FALSE,
			on_farm = FALSE
		)
	}

	d1 <- fmt_tbl(r1, "KE", topsoil=TRUE)
	d2 <- fmt_tbl(r2, "TZ", topsoil=TRUE)
	d3 <- fmt_tbl(r3, NULL, topsoil=FALSE)
	d4 <- fmt_tbl(r4, NULL, topsoil=FALSE)
	d5 <- fmt_tbl(r5, NULL, topsoil=FALSE)

	d <- rbind(d1, d2, d3, d4, d5)
	d <- d[!is.na(d$country), ]

	carobiner::write_files(path, meta, d)
}
