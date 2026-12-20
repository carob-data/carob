# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plant_number: individual plant number within plot (1-5).
# stratum: bottom, middle, top or apex for insect counts and leaf size.
# obs_day: ObsDay (1-7), not a calendar date.
# leaf_length, leaf_width: leaf size by stratum (cm assumed).

## NEW VALUES
# insect_species: syrphid; ladybird beetle; parasitoid; aphid mummy; Pheidole; Camponotus species 1; Camponotus species 2; Myrmicaria; small red ant.

carob_script <- function(path) {

"
Okra performance and effect of agroecology on resistance of various germplasms to aphids

IPM of aphid pests of vegetables
"

	issues <- "
	Aphid columns are labeled counts but only reach 0-6; may be a score.
	Leaf length/width unit not stated (values about 0-48); treated as cm.
	on_farm, fertilizer and irrigation are not stated; left NA.
	Some ObsDate values fall before the April sowing window; kept as recorded.
	"

	notes <- "
	Okra germplasm scored for aphids and other insects at four Cameroon sites.
	Rows are plant x observation day; pests and leaf size by stratum are in long.
	Season 1/2 mapped to first/second. ObsDate is DMY. Country from dictionary.
	Planting dates taken from companion doi:10.25502/4faf-mr44/d.
	Crop pests in pest_species; natural enemies and ants in insect_species.
	Metadata also lists CORAF/WECARD; data_organization kept as IITA.
	Not processed: Num, Dam, Num.1, Dam.1: unlabeled number and damage columns.
	Not processed: ID: row number. data_dictionary_*.csv: codebook only.
	Missing: yield, yield_moisture, harvest_date, N_fertilizer, P_fertilizer, K_fertilizer, irrigated
	"

	uri <- "doi:10.25502/9qkm-qf24/d"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA; CORAF",
		publication = NA,
		project = "IPM of aphid pests of vegetables",
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "pest_incidence;pest_severity;insect_abundance;leaf_length;leaf_width",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 70,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "okra_performance_and_effect_of_agroecology.csv"]
	r <- read.csv(f, na.strings=c("", "NA"), check.names=TRUE)

	# Sowing dates from companion trial doi:10.25502/4faf-mr44/d (same sites/seasons)
	season <- c("Season 1"="first", "Season 2"="second")[r$Season]
	plant <- c(
		"Foumbot|first"="2014-04-05", "Buea|first"="2014-04-05", "Evodoula|first"="2014-03-27",
		"Foumbot|second"="2014-08-29", "Buea|second"="2014-09-26", "Evodoula|second"="2014-09-09",
		"Maroua|second"="2014-09-20"
	)

	d <- data.frame(
		country = "Cameroon",
		location = r$Loc,
		trial_id = paste(r$Loc, r$Season, sep="_"),
		season = season,
		planting_date = unname(plant[paste(r$Loc, season, sep="|")]),
		date = as.character(as.Date(r$ObsDate, "%d/%m/%Y")),
		obs_day = as.integer(r$ObsDay),
		rep = as.integer(r$Rep),
		plot_id = as.character(r$Plot_No),
		plant_number = as.integer(r$Plant_Number),
		variety = r$Accession,
		treatment = r$Accession,
		variety_type = ifelse(r$Accession == "Local", "local", NA_character_),
		crop = "okra",
		yield_part = "fruit",
		stress = "pests",
		on_farm = as.logical(NA),
		is_survey = FALSE,
		geo_from_source = FALSE,
		record_id = as.integer(seq_len(nrow(r)))
	)

	add_pest <- function(value, species, stratum=NA_character_, severity=NULL, tag=1L) {
		keep <- !is.na(value)
		if (!is.null(severity)) keep <- keep | !is.na(severity)
		n <- sum(keep)
		data.frame(
			record_id = d$record_id[keep],
			pest_species = rep(species, n),
			insect_species = rep(NA_character_, n),
			stratum = rep(stratum, n),
			pest_incidence = as.integer(round(value[keep])),
			insect_abundance = rep(NA_character_, n),
			pest_severity = if (is.null(severity)) {
				rep(NA_character_, n)
			} else {
				as.character(severity[keep])
			},
			leaf_length = rep(as.numeric(NA), n),
			leaf_width = rep(as.numeric(NA), n),
			order = rep(as.integer(tag), n)
		)
	}

	add_insect <- function(value, species, tag=1L) {
		keep <- !is.na(value)
		n <- sum(keep)
		data.frame(
			record_id = d$record_id[keep],
			pest_species = rep(NA_character_, n),
			insect_species = rep(species, n),
			stratum = rep(NA_character_, n),
			pest_incidence = rep(NA_integer_, n),
			insect_abundance = as.character(value[keep]),
			pest_severity = rep(NA_character_, n),
			leaf_length = rep(as.numeric(NA), n),
			leaf_width = rep(as.numeric(NA), n),
			order = rep(as.integer(tag), n)
		)
	}

	add_leaf <- function(len, wid, stratum) {
		keep <- !is.na(len) | !is.na(wid)
		n <- sum(keep)
		data.frame(
			record_id = d$record_id[keep],
			pest_species = rep(NA_character_, n),
			insect_species = rep(NA_character_, n),
			stratum = rep(stratum, n),
			pest_incidence = rep(NA_integer_, n),
			insect_abundance = rep(NA_character_, n),
			pest_severity = rep(NA_character_, n),
			leaf_length = as.numeric(len[keep]),
			leaf_width = as.numeric(wid[keep]),
			order = rep(1L, n)
		)
	}

	# Aphid damage is one score per plant, not per stratum.
	long <- rbind(
		add_pest(r$AphidCountAtBot, "aphid", "bottom"),
		add_pest(r$AphidCountAtMid, "aphid", "middle"),
		add_pest(r$AphidCountAtTop, "aphid", "top"),
		add_pest(r$AphidCountAtApex, "aphid", "apex"),
		add_pest(rep(NA_real_, nrow(r)), "aphid", severity=r$AphidDamSev),
		add_pest(r$WhiteflyAtBot, "whitefly", "bottom"),
		add_pest(r$WhiteflyAtMid, "whitefly", "middle"),
		add_pest(r$WhiteflyAtTop, "whitefly", "top"),
		add_pest(r$LeafBeetleNum, "leaf beetle", severity=r$LeafBeetleDam),
		add_pest(r$Mil, "mealybug"),
		add_insect(r$Syrph, "syrphid"),
		add_insect(r$Lbb, "ladybird beetle"),
		add_insect(r$Par, "parasitoid"),
		add_insect(r$Mum, "aphid mummy"),
		add_insect(r$Ph, "Pheidole"),
		add_insect(r$Camp1, "Camponotus species 1", tag=1L),
		add_insect(r$Camp2, "Camponotus species 2", tag=2L),
		add_insect(r$Myr, "Myrmicaria"),
		add_insect(r$SmallRed, "small red ant"),
		add_leaf(r$BotLength, r$BotWidth, "bottom"),
		add_leaf(r$MidLength, r$MidWidth, "middle"),
		add_leaf(r$TopLength, r$TopWidth, "top")
	)
	long$date <- d$date[match(long$record_id, d$record_id)]

	geo <- data.frame(
		location = c("Buea", "Evodoula", "Foumbot", "Maroua"),
		latitude = c(4.156, 4.083, 5.508, 10.591),
		longitude = c(9.232, 11.200, 10.632, 14.316),
		geo_uncertainty = c(5000, 5000, 5000, 5000),
		geo_source = "Google Maps"
	)
	d <- merge(d, geo, by="location", all.x=TRUE)
	d$date <- NULL

	carobiner::write_files(path, meta, d, long=long, issues = issues, notes = notes)
}
