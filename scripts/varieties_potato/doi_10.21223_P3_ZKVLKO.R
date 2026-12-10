# R script for "carob"
# license: GPL (>=3)

## NOTES
# AUDPC (%-days) is divided by 100 to match terminag fraction-days; LB1-LB7 lack dates so the long table uses order 1..7.

## ISSUES
# No yield, fertilizer or irrigation information.
# Planting dates are the start of each "time period covered" in the Dataverse metadata; LB1-LB7 have no dates, so the long table uses order 1..7.

## NOT PROCESSED
# 04_BLUEs_by_env.csv. Those are model estimates, not the plot measurements.
# Material-list genus, species, and ploidy. The species column is incomplete.
# 05_Material_list.csv: not read. columns: INSTN, genus, species, subtaxa, acronym, ploidy, pop, notes.
# 06_Variables.csv: not read. columns: Abrev, Variable.
# NTP and NPE (tubers planted, plants emerged): no plot size, so they cannot be expressed per ha.

carob_script <- function(path) {

"
Dataset for: Raw and analyzed late blight resistance data from three field trials in potato germplasm in Oxapampa, Peru (2018–2020)
"

	uri <- "doi:10.21223/P3/ZKVLKO"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = "RCBD (2018); resolvable row-column (2019, 2020)",	
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "rAUDPC;AUDPC;disease_severity",
		notes = NA,
		carob_contributor = "Maryam Yahya",
		carob_date = "2026-12-08",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.5",
		carob_completion = 80,
		carob_effort = 2
	)
	
	pdate <- c("2018"="2018-10-30", "2019"="2019-10-21", "2020"="2020-10-22")
	one <- function(f, year) {
		r <- read.csv(f)
		checks <- c(CIP384866.5="Amarilis", CIP387164.4="LBR-40", CIP720072="Tomasa", CIP377744.1="Kory", CIP720201="Yungay")
		code <- trimws(r$INSTN)
		variety <- ifelse(code %in% names(checks), checks[code], code)
		d <- data.frame(
			trial_id = paste0("OXA", year),
			crop = "potato",
			variety = variety,
			variety_code = code,
			treatment = variety,
			rep = as.integer(r$REP),
			plot_id = paste(r$REP, r$ROW, r$COL, sep="-"),
			plot_row = as.integer(r$ROW),
			plot_columns = as.integer(r$COL),
			rAUDPC = as.numeric(r$rAUDPC),
			AUDPC = as.numeric(r$AUDPC) / 100,
			pathogen = "Phytophthora infestans",
			country = "Peru",
			adm1 = "Pasco",
			location = "Oxapampa",
			elevation = 1827,
			latitude = -10.604103,
			longitude = -75.415376,
			planting_date = pdate[[year]],
			stress = "disease",
			on_farm = FALSE,
			is_survey = FALSE,
			geo_from_source = TRUE,
			harvest_date = as.character(NA),
			irrigated = NA,
			N_fertilizer = as.numeric(NA),
			P_fertilizer = as.numeric(NA),
			K_fertilizer = as.numeric(NA),
			yield_part = "tubers",
			yield = NA, 
			yield_moisture = NA,
			yield_isfresh = NA
			)
		lbs <- grep("^LB[0-9]+$", names(r), value=TRUE)
		long <- lapply(lbs, function(nm) {
			sev <- as.numeric(r[[nm]])
			keep <- !is.na(sev)
			data.frame(
				trial_id = d$trial_id[keep],
				plot_id = d$plot_id[keep],
				rep = d$rep[keep],
				variety = d$variety[keep],
				order = as.integer(sub("^LB", "", nm)),
				disease = "potato late blight",
				disease_severity = as.character(sev[keep]),
				severity_scale = "0-100"
			)
		})
		long <- do.call(rbind, long)
		list(d=d, long=long)
	}

	files <- c("2018" = "01_Rawdata_OXA2018.csv", "2019" = "02_Rawdata_OXA2019.csv", "2020" = "03_Rawdata_OXA2020.csv")
	parts <- lapply(names(files), function(year) one(ff[basename(ff) == files[[year]]], year))
	d <- do.call(rbind, lapply(parts, function(z) z$d))
	long <- do.call(rbind, lapply(parts, function(z) z$long))
	rownames(d) <- NULL
	rownames(long) <- NULL
	d$record_id <- seq_len(nrow(d))
	key <- paste(d$trial_id, d$plot_id, d$rep, d$variety, sep="|")
	long$record_id <- d$record_id[match(paste(long$trial_id, long$plot_id, long$rep, long$variety, sep="|"), key)]
	long$trial_id <- NULL
	long$plot_id <- NULL
	long$rep <- NULL
	long$variety <- NULL

	carobiner::write_files(path, meta, d, long=long)
}
