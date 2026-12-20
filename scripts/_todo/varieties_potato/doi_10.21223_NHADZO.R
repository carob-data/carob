# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# dehaulming_date_: date of dehaulming (YYYY-MM-DD).
# survival_rate_: proportion of cuttings surviving to harvest (0-1).

carob_script <- function(path) {

"
Dataset for: Data production of seed from cuttings 2019

Data production of seed from cuttings 2019.  This estudy was evaluated  in 9 districts of Uganda (Bugizardi, Kabale, Kanungu, Kapchorwa, Kazardi, Kisoro, Kween, Mbale and Rubanda ) in two varieties (Kachpot1  and Victoria).
"

	issues <- "
	33 villages share 7 district centroids (causing duplicate coordinates: fewer coordinates than locations); village-level geocoding is needed.
	Source sheet does not name the crop explicitly (inferred as potato from tubers of Kachpot 1 and Victoria).
	No fertilizer, irrigation, or bed area information (bed area implied by weight / Tons/ha varies 0.2-17.8 m2).
	"

	notes <- "
	KaZARDI and BugiZARDI appear in the source District column; they are mapped to location (\"Kachwekano ZARDI\" in Kabale, \"Buginyanya ZARDI\" in Bulambuli).
	Sex \"Research\" is set to NA; Individual seed businesses are on-farm, Government plots are off-farm.
	Not processed: Sheet1..Sheet4 and Sheet8: pivot summaries of RAC 2019A.
	Not processed: RAC 2019A: per-bed cutting counts (# cuttings planted/harvested) and per-bed size-class tuber counts/weights (no bed area column to normalize to per-ha); average per-plant counts/weights, Off Type, rows in a bed, and supplier.
	"

	uri <- "doi:10.21223/NHADZO"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;survival_rate_",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 80,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Data_production_of_seed_out_of_cuttings_2019_A1.xlsx"]
	r <- carobiner::read.excel(f, sheet="RAC 2019A", na=c("", "NA"))
	names(r) <- trimws(names(r))

	sex <- trimws(as.character(r[["Gender (M, F, Research)"]]))
	sex[sex == "M"] <- "male"
	sex[sex == "F"] <- "female"
	sex[sex == "Research"] <- NA_character_
	biz <- trimws(as.character(r[["Seed business type (individual, group, government)"]]))
	variety <- trimws(as.character(r[["Variety planted"]]))
	dist_raw <- trimws(as.character(r$District))
	adm1 <- dist_raw
	adm1[dist_raw == "KaZARDI"] <- "Kabale"
	adm1[dist_raw == "BugiZARDI"] <- "Bulambuli"
	loc <- trimws(as.character(r$Village))
	loc[dist_raw == "KaZARDI"] <- "Kachwekano ZARDI"
	loc[dist_raw == "BugiZARDI"] <- "Buginyanya ZARDI"

	iso <- function(x) {
		x <- as.Date(x)
		out <- rep(NA_character_, length(x))
		ok <- !is.na(x)
		out[ok] <- as.character(x[ok])
		out
	}

	d <- data.frame(
		trial_id = paste0(dist_raw, "_2019A"),
		country = "Uganda",
		adm1 = adm1,
		adm3 = trimws(as.character(r[["Sub-county"]])),
		location = loc,
		season = "first",
		crop = "potato",
		variety = variety,
		treatment = variety,
		plot_id = paste(r[["Plot No"]], r[["Bed No"]], sep="_"),
		planting_date = iso(r[["Date of planting"]]),
		harvest_date = iso(r[["Date of harvesting"]]),
		dehaulming_date_ = iso(r[["Date of dehaulming"]]),
		sex = sex,
		on_farm = biz == "Individual",
		is_survey = FALSE,
		yield_part = "tubers",
		yield_isfresh = TRUE,
		yield = as.numeric(r[["Tons/ha"]]) * 1000,
		survival_rate_ = as.numeric(r[["Survival rate"]]),
		geo_key = dist_raw
	)

	# ZARDI station coordinates (2 km uncertainty) and district centroids (15 km uncertainty) from gazetteer
	geo <- data.frame(
		geo_key = c("BugiZARDI", "Kabale", "Kanungu", "Kapchorwa", "KaZARDI", "Kisoro", "Kween", "Mbale", "Rubanda"),
		latitude = c(1.230, -1.249, -0.958, 1.401, -1.254, -1.285, 1.420, 1.082, -1.190),
		longitude = c(34.400, 29.989, 29.790, 34.450, 29.942, 29.685, 34.530, 34.175, 29.850),
		geo_uncertainty = c(2000, 15000, 15000, 15000, 2000, 15000, 15000, 15000, 15000),
		geo_source = "gazetteer",
		geo_from_source = FALSE
	)
	d <- merge(d, geo, by="geo_key", all.x=TRUE)
	d$geo_key <- NULL

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
