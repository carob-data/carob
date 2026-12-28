# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# weed_family: botanical family of the weed species

carob_script <- function(path) {

"Weed survey in food crops in Adbijan disctrict, Côte d'Ivoire (2015)

Weed survey of food crop (cassava, maize, okra) in the peri-urban area of the Abidjan District, Cote d'Ivoire from 2015 to 2016. Rating in abundance index 1-5 transformed into scale 1-9. This dataset covers 200 plant surveys for 324 weed species."

	issues <- "
	All surveys have 2015 as the year, but the survey was done in 2015 and 2016.
	The locations of the fields are not given. The coordinates are those of the Abidjan district.
	Scores were on a 1 to 5 scale. The 1 to 9 scale and the cover percentages were derived from that by the authors.
	That gives covers near the top of the original classes, e.g. 50% for a cover between 1/4 and 1/2.
	The species code HXESC is not in the species list, so that its name is not known.
	The score 11 of Eleusine indica in one field must be an error (probably for 1) and was set to NA.
	"

	notes <- "
	Weed species cover is the percentage that the authors give for each score on the 1 to 9 scale.
	Fields with two crops (maize and cassava, or cassava and tomato) have one record for each crop.
	Growth stage is the stage of the crop cycle: early, mid, or late. Some fields have two stages.
	NOT PROCESSED
	Climate and crop type (tuber or food crop).
	"

	uri <- "doi:10.18167/DVN1/VCLIB5"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=0,
		data_organization = "UFHB; CIRAD; UGA",
		publication = NA,
		project = "Amatrop",
		design = "Weed survey in 200 fields",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "weed_cover;weed_species;weed_species_cover",
		carob_contributor = "Stella Muthoni",
		carob_date = "2026-07-23",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 100,
		carob_effort = 6
	)

	f <- ff[basename(ff) == "CDI-SAB-2015-VIV-AD.xlsx"]

	r1 <- carobiner::read.excel(f, sheet="Facteurs")
	r2 <- carobiner::read.excel(f, sheet="Floristique")
	r3 <- carobiner::read.excel(f, sheet="Données origine", col_names=FALSE)

	# the fields are in columns
	get_row <- function(label) unname(unlist(r1[r1[[1]] == label, -1]))

	# combine the classes that are marked, with 1 (or an x), for each field
	get_class <- function(labels) {
		x <- sapply(names(labels), function(i) ifelse(is.na(get_row(i)), NA, labels[i]))
		x <- apply(x, 1, function(i) paste(na.omit(i), collapse=";"))
		ifelse(x == "", NA, x)
	}

	crops <- c(manioc="cassava", mais="maize", "mais/manioc"="maize", "manioc/tomate"="cassava", gombo="okra")
	intercrops <- c("mais/manioc"="cassava", "manioc/tomate"="tomato")

	d <- data.frame(
		trial_id = names(r1)[-1],
		date = "2015",
		country = "Côte d'Ivoire",
		location = "Abidjan",
		longitude = -4.065,
		latitude = 5.4203,
		geo_uncertainty = 41047,
		geo_source = "GADM 4.1, adm2",
		geo_from_source = FALSE,
		crop = unname(crops[get_row("Culture_origine")]),
		intercrops = unname(intercrops[get_row("Culture_origine")]),
		soil_type = get_class(c(SABLEU="sandy", SABLAR="sandy clay", ARGILE="clayey", HYDRO="hydromorphic", GRAVIL="gravelly")),
		landscape_position = get_class(c(PLATEA="plateau", HAUPEN="upper slope", VERSAN="hillside", BASPEN="lower slope")),
		growth_stage = get_class(c(DEBCLE="early", MILCLE="mid", FINCLE="late")),
		weed_cover = as.numeric(get_row("RECOUVR")),
		stress = "weeds",
		irrigated = FALSE,
		irrigation_method = "none",
		is_survey = TRUE,
		on_farm = TRUE
	)
	d$intercropped <- !is.na(d$intercrops)

	# one record for each crop
	d2 <- d[d$intercropped, ]
	d2[, c("crop", "intercrops")] <- d2[, c("intercrops", "crop")]
	d <- rbind(d, d2)
	d <- d[order(d$trial_id), ]

	# species names
	i <- which(r3[[4]] == "CODE")
	species <- data.frame(
		code = r3[[4]],
		weed_species = trimws(r3[[2]]),
		weed_family = trimws(gsub("\\(.*", "", r3[[3]]))
	)[-(1:i), ]

	score <- as.matrix(r2[, -1])
	i <- which(!is.na(score), arr.ind=TRUE)
	# cover for scores 1 to 9
	cover <- c(1, 7, 15, 30, 50, 70, 85, 93, 100)
	long <- data.frame(
		trial_id = colnames(score)[i[, "col"]],
		code = r2[[1]][i[, "row"]],
		weed_species_cover = cover[as.integer(score[i])]
	)
	long <- merge(long, species, by="code", all.x=TRUE)
	long$weed_species[long$code == "HXESC"] <- "unknown"
	# some names have double or non-breaking spaces
	long$weed_species <- gsub("[ \u00a0]+", " ", long$weed_species)
	# remove the authors of the names, correct the spelling and use the accepted names
	i <- !(long$weed_species %in% c("Clerodendrum splendidum Wall. ex Griff."))
	long$weed_species[i] <- sub("^(\\S+ \\S+( (var\\.|subsp\\.) \\S+)?).*$", "\\1", long$weed_species[i])
	long$weed_species <- carobiner::replace_values(long$weed_species, c(
		"Arachis sp1" = "Arachis sp.", "Cassia hirsutaL." = "Cassia hirsuta", "Leptochloa caerulescens" = "Leptochloa coerulescens",
		"Rhynchelytrum repens" = "Rhynchelythrum repens", "Schwenkia americana" = "Schwenckia americana"
	))
	long$code <- NULL
	long <- long[order(long$trial_id, long$weed_species), ]

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
