# R script for "carob"
# license: GPL (>=3)

## NOTES
# Uses sheet "Summary 3 sites 2015" (79 clones x 3 sites: Kinigi, Rwerere, Sigira) rather than the across-site mean on sheet 1.
# TTWPL is recorded in g/plant per 4030_DataDictionary_ElementDescription.xlsx; kept in ttwpl_ because plot area/plant density are absent.

## ISSUES
# No yield in kg/ha, fertilizer, irrigation, or exact planting/harvest dates (year 2015 only).
# Coordinates for Kinigi, Rwerere, and Sigira RAB stations are from gazetteer (geo_from_source = FALSE).
# One clone has yield_moisture = 90.32% (DM = 9.68%); kept as recorded.

## NEW
# ttwpl_: total tuber weight per plant (g/plant).

## NOT PROCESSED
# 4030_Data.xlsx (Summary table 2015): 3-site mean redundant with per-site values; NMTP: marketable tuber count per plot (no plot area).
# 4030_Kinigi_2016_.xlsx and 4030_Sigira_2016.xlsx: 2016 planting lists with no measurement columns.
# 4030_DataDictionary_ElementDescription.xlsx and 4030_DataDictionary_UniqueIdentifier.xlsx: codebooks.


carob_script <- function(path) {

"
Dataset for: 100 promising diploid clones from biofortification cycle III selected and assessed in Rwanda

Summary of mineral content for Iron, Zinc and yield parameters over 3 sites in Rwanda, 2015.
"

	uri <- "doi:10.21223/MBBV5A"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "tuber_Fe;tuber_Zn;yield_moisture;ttwpl_",
		notes = NA,
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 65,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "4030_Data.xlsx"]
	r <- as.data.frame(carobiner::read.excel(f, sheet="Summary 3 sites 2015", col_names=FALSE))
	# Rows below header with a non-NA Orden (col 1) are the 79 clones (Mean row and scratch rows below have col 1 = NA)
	i <- which(trimws(as.character(r[[2]])) == "Accession_Number")[1]
	y <- r[(i + 1):nrow(r), ]
	y <- y[!is.na(y[[1]]) & !is.na(y[[2]]), ]
	num <- function(v) as.numeric(trimws(as.character(v)))

	# Site columns: Kinigi (3:7), Rwerere (8:12), Sigira (13:17) -> TTWPL, NMTP, DM, FeDW, ZnDW
	sites <- data.frame(
		location = c("Kinigi", "Rwerere", "Sigira"),
		adm1 = c("Northern Province", "Northern Province", "Southern Province"),
		adm2 = c("Musanze", "Burera", "Nyamagabe"),
		# RAB research station coordinates (gazetteer)
		latitude = c(-1.4466, -1.5089, -2.5150),
		longitude = c(29.5875, 29.8697, 29.3956),
		c0 = c(3L, 8L, 13L)
	)
	parts <- lapply(seq_len(nrow(sites)), function(j) {
		k <- sites$c0[j]
		ttwpl <- num(y[[k]])
		dm <- num(y[[k + 2L]])
		fe <- num(y[[k + 3L]]) / 1000
		zn <- num(y[[k + 4L]]) / 1000
		keep <- !(is.na(ttwpl) & is.na(dm) & is.na(fe) & is.na(zn))
		data.frame(
			crop = "potato",
			variety = trimws(as.character(y[[2]][keep])),
			tuber_Fe = fe[keep],
			tuber_Zn = zn[keep],
			yield_moisture = 100 - dm[keep],
			ttwpl_ = ttwpl[keep],
			country = "Rwanda",
			adm1 = sites$adm1[j],
			adm2 = sites$adm2[j],
			location = sites$location[j],
			latitude = sites$latitude[j],
			longitude = sites$longitude[j],
			geo_from_source = FALSE,
			planting_date = "2015",
			trial_id = paste0(sites$location[j], "_2015"),
			on_farm = FALSE,
			is_survey = FALSE
		)
	})
	d <- do.call(rbind, parts)
	d$treatment <- d$variety
	rownames(d) <- NULL

	carobiner::write_files(path, meta, d)
}
