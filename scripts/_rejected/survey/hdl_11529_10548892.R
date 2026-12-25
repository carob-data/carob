# R script for "carob"
# license: GPL (>=3)

## REJECTED
# A survey of maize storage in Zambia: percent of the harvest lost in storage, and ratings of storage pests.
# There is no yield, area or variety.

## NEW VARIABLES
# storage_loss_cob: farmer-estimated % storage loss of maize stored on cobs (checked terminag storage/loss).
# storage_loss_grain: farmer-estimated % storage loss of maize stored as grain (checked terminag storage/loss).
# shelled_maize: whether the household shelled maize cobs for storage (logical; checked terminag shelling_percentage).
# storage_form: stored maize form ("cob", "grain") in long table (checked terminag storage/yield_part).
# pest_species: "larger grain borer" (Prostephanus truncatus) is missing from values_pest.csv.

carob_script <- function(path) {

"
Harvestplus household survey, Zambia 2011, section on storage and climate

In this data base, representative georeferenced farmer survey data from Zambia from 2011 are combined with climate data to estimate storage losses, analyze their relationship with climate, and estimate the effect of climate change on storage losses. The storage loss data include importance of different pests (maize weevils and larger grain borer), and farmers' estimates of storage loss due to both pests, in grain and cobs. The climate data include temperature (from WorldClim) and relative humidity (from CHIRTS) over the storage season in 2011.
"

issues <- "
	54 duplicate raw hhid values belong to distinct households; disambiguated with make.unique().
	Eight GPS elevations below 300 m (12-136 m vs DEM 1072-1347 m) were set to NA.
"

notes <- "
	HarvestPlus household survey in Zambia (June-September 2011) on 2010-2011 maize storage losses.
	GPS coordinates are blurred to 0.01 degrees for privacy (geo_uncertainty = 800 m).
	District spelling errors fixed and Chinsali/Mpika updated from Northern to Muchinga for GADM 4.1.
	Pest problem ratings (1-5: no to very serious) from questionnaire DB4 are stored in long format.
	63 rows with no storage loss, pest rating, or shelling data were dropped.
	Not processed: WorldClim/CHIRTS secondary climate grids (avtemp, mintemp, maxtemp, rainfall_1, Relhum_*, LGP1, elevation1).
	Not processed: Sampling cluster codes (SEA, NewSEA_ID, p_d_sea, p_ds_sea), AEZ flags, marketacc (unitless index), and shell_apr10/shell_may10.
	Not processed: Zambia storage analysis v4.sps (analysis syntax only, no additional data) and SM1 questionnaire PDF.
"

	uri <- "hdl:11529/10548892"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = "HarvestPlus",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "storage_loss_cob;storage_loss_grain",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "Zambia_storage loss  2011 survey v4_curated.sav"]

	# SPSS household storage loss and climate survey dataset
	r <- haven::read_sav(f)

	d <- data.frame(
		country = "Zambia",
		adm1 = carobiner::fix_name(as.character(haven::as_factor(r$prov)), "title"),
		adm2 = carobiner::fix_name(as.character(haven::as_factor(r$Dist_cd)), "title"),
		location = carobiner::fix_name(trimws(as.character(r$vill)), "title"),
		hhid = make.unique(as.character(as.numeric(haven::zap_labels(r$hhid)))),
		crop = "maize",
		interview_date = as.character(as.Date(r$date)),
		latitude = as.numeric(haven::zap_labels(r$Lat_DD)),
		longitude = as.numeric(haven::zap_labels(r$Lon_DD)),
		elevation = as.numeric(haven::zap_labels(r$elevation)),
		geo_from_source = TRUE,
		geo_uncertainty = 800,
		geo_source = "survey GPS rounded to 0.01 degrees",
		storage_loss_cob = as.numeric(haven::zap_labels(r$Pr_lo_cob)) * 100,
		storage_loss_grain = as.numeric(haven::zap_labels(r$Pr_lo_gr)) * 100,
		shelled_maize = as.numeric(haven::zap_labels(r$shellmz)) == 1,
		on_farm = TRUE,
		is_survey = TRUE
	)
	d$trial_id <- d$hhid
	d$location[d$location == ""] <- NA_character_

	# Reconcile district spelling variants and post-2011 Muchinga province to GADM 4.1
	d$adm2[d$adm2 == "Chichombo"] <- "Chibombo"
	d$adm2[d$adm2 == "Itezhi-Tezhi"] <- "Itezhi-tezhi"
	d$adm2[d$adm2 == "Kapiri-Mposhi"] <- "Kapiri Mposhi"
	d$adm2[d$adm2 == "Mporokos"] <- "Mporokoso"
	d$adm2[d$adm2 == "Patauke"] <- "Petauke"
	d$adm1[d$adm2 %in% c("Chinsali", "Mpika")] <- "Muchinga"

	# Corrupt GPS altitudes (<300 m; Zambia's lowest point is 329 m)
	d$elevation[!is.na(d$elevation) & d$elevation < 300] <- NA_real_

	# Storage pest importance ratings (1=no, 2=minor, 3=medium, 4=serious, 5=very serious)
	dl1 <- data.frame(
		hhid = d$hhid,
		storage_form = "cob",
		pest_species = "larger grain borer",
		pest_severity = as.character(as.numeric(haven::zap_labels(r$lgb_cob))),
		severity_scale = "1-5 (1=no, 2=minor, 3=medium, 4=serious, 5=very serious)"
	)
	dl2 <- data.frame(
		hhid = d$hhid,
		storage_form = "cob",
		pest_species = "maize weevil",
		pest_severity = as.character(as.numeric(haven::zap_labels(r$weevil_cob))),
		severity_scale = "1-5 (1=no, 2=minor, 3=medium, 4=serious, 5=very serious)"
	)
	dl3 <- data.frame(
		hhid = d$hhid,
		storage_form = "grain",
		pest_species = "larger grain borer",
		pest_severity = as.character(as.numeric(haven::zap_labels(r$lgb_grn))),
		severity_scale = "1-5 (1=no, 2=minor, 3=medium, 4=serious, 5=very serious)"
	)
	dl4 <- data.frame(
		hhid = d$hhid,
		storage_form = "grain",
		pest_species = "maize weevil",
		pest_severity = as.character(as.numeric(haven::zap_labels(r$weevil_grn))),
		severity_scale = "1-5 (1=no, 2=minor, 3=medium, 4=serious, 5=very serious)"
	)
	dlong <- rbind(dl1, dl2, dl3, dl4)
	dlong <- dlong[!is.na(dlong$pest_severity), ]

	# Drop rows with no storage loss, shelling, or pest severity measurements
	has_data <- !is.na(d$storage_loss_cob) | !is.na(d$storage_loss_grain) |
		!is.na(d$shelled_maize) | d$hhid %in% dlong$hhid
	d <- d[has_data, ]

	carobiner::write_files(path, meta, d, long=dlong, issues = issues, notes = notes)
}
