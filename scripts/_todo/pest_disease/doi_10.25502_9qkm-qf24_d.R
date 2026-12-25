# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plant_id: plant number within the plot (1-5)
# stratum: part of the plant that was observed (bottom, middle, top, or apex)
# leaf_length: leaf length (cm)
# leaf_width: leaf width (cm)

## NEW VALUES
# insect_species: aphid; syrphid; ladybird beetle; parasitoid; aphid mummy; Pheidole; Camponotus species 1; Camponotus species 2; Myrmicaria; small red ant

carob_script <- function(path) {

"
Okra performance and effect of agroecology on resistance of various germplasms to aphids

IPM of aphid pests of vegetables
"

issues <- "
	The scale of aphid damage (0-5) is not explained.
	Maroua: thesis has 10 deg 53.800 min N, 14 deg 24.572 min E, about 40 km from Meskine; read as decimal degrees.
"

notes <- "
	Insects on okra in 252 plots (12 entries, 3 reps) at Buea, Evodoula, Foumbot (two seasons) and Maroua (second season), Cameroon, 2014.
	The records are plots; the observations of 5 plants per plot, about every two weeks, are in long.
	Design, coordinates, elevation, scales and local variety names are from section II of the thesis of Abang (2018).
	The aphid counts in the codebook are classes: 0 = none, 1 = 1-10, 2 = 11-100, 3 = 101-500, 4 = more than 500 per leaf.
	insect_abundance has these numbers of aphids per leaf; one value of 6 at the apex was set to NA.
	Leaf beetle damage: 1 = none, 2 = 1-25%, 3 = 26-50%, 4 = 51-75%, 5 = more than 75%.
	ObsDate has day/month and month/day dates; the order of ObsDay and the sowing date show which is which.
	Local varieties: Gombo paysan (Buea), Bangourain (Foumbot), Kirikou (Evodoula; Kiriko in the data), Bosco Djo (Maroua; Local in the data).
	Plants without any observation (about 40% of the rows) were removed.
	Merge with the plant and pod measurements of doi:10.25502/4faf-mr44/d by trial_id, rep, and variety.
	MISSING: yield, irrigated, on_farm, harvest_date, N_fertilizer, P_fertilizer, K_fertilizer.
	NOT PROCESSED: Num, Dam, Num.1, Dam.1: numbers and damage of unnamed insects.
"

	uri <- "doi:10.25502/9qkm-qf24/d"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;CORAF",
		publication = "hdl:20.500.12177/7890",
		project = "IPM of aphid pests of vegetables",
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "pest_incidence;pest_severity;insect_abundance;leaf_length;leaf_width",
		related_to = "agronomy:doi_10.25502_4faf-mr44_d",
		carob_contributor = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "okra_performance_and_effect_of_agroecology.csv"]
	r <- read.csv(f, na.strings=c("", "NA"), check.names=TRUE)

	r$season <- c("Season 1"="first", "Season 2"="second")[r$Season]
	r$trial_id <- paste(r$Loc, "2014", r$season, sep="_")
	r$variety <- r$Accession
	r$variety[r$variety == "Kiriko"] <- "Kirikou"
	r$variety[r$variety == "Local"] <- "Bosco Djo"

	d <- unique(r[c("Loc", "trial_id", "season", "Rep", "Plot_No", "variety")])
	names(d) <- c("location", "trial_id", "season", "rep", "plot_id", "variety")
	stopifnot(nrow(d) == 252, !anyDuplicated(d[c("trial_id", "rep", "variety")]), !anyDuplicated(d[c("trial_id", "rep", "plot_id")]))
	d$rep <- as.integer(d$rep)
	d$plot_id <- as.character(d$plot_id)
	d$record_id <- seq_len(nrow(d))
	d$treatment <- d$variety
	d$variety_type <- "local variety"
	d$variety_type[grepl("^VI0", d$variety)] <- "genebank accession"
	d$variety_type[d$variety == "Gombo cafeier"] <- "commercial variety"
	d$variety_traits <- ifelse(d$variety_type == "genebank accession", NA, "check")
	d$country <- "Cameroon"
	d$crop <- "okra"
	d$yield_part <- "fruit"
	d$is_survey <- FALSE

	# sowing dates from doi:10.25502/4faf-mr44/d
	sown <- c(
		Foumbot_2014_first="2014-04-05", Buea_2014_first="2014-04-05", Evodoula_2014_first="2014-03-27",
		Foumbot_2014_second="2014-08-29", Buea_2014_second="2014-09-26", Evodoula_2014_second="2014-09-09",
		Maroua_2014_second="2014-09-20"
	)
	d$planting_date <- unname(sown[d$trial_id])

	# coordinates and elevation from the thesis (section II.1.5)
	geo <- data.frame(
		location = c("Buea", "Evodoula", "Foumbot", "Maroua"),
		adm1 = c("Sud-Ouest", "Centre", "Ouest", "Extr\u00eame-Nord"),
		adm2 = c("Fako", "Leki\u00e9", "Noun", "Diamar\u00e9"),
		site = c(NA, NA, NA, "Meskine"),
		latitude = c(4.18755, 4.11132, 5.48172, 10.538),
		longitude = c(9.31415, 11.18713, 10.59232, 14.24572),
		elevation = c(480, 572, 1022, 459),
		geo_uncertainty = c(500, 500, 500, 2000),
		geo_from_source = TRUE
	)
	d <- merge(d, geo, by="location", all.x=TRUE)

	key <- function(x, rep) paste(x$trial_id, x[[rep]], x$variety)
	r$record_id <- d$record_id[match(key(r, "Rep"), key(d, "rep"))]

	# trials and observation days for which ObsDate is month/day/year
	mdy <- c("Buea_2014_first 1", "Evodoula_2014_first 2", "Foumbot_2014_first 1", "Foumbot_2014_first 3",
		"Buea_2014_second 2", "Evodoula_2014_second 2", "Foumbot_2014_second 2", "Foumbot_2014_second 4",
		"Maroua_2014_second 1", "Maroua_2014_second 3")
	is_mdy <- paste(r$trial_id, r$ObsDay) %in% mdy
	date <- as.Date(r$ObsDate, "%d/%m/%Y")
	date[is_mdy] <- as.Date(r$ObsDate[is_mdy], "%m/%d/%Y")
	r$date <- as.character(date)

	# no leaf
	leaf <- c("BotLength", "BotWidth", "MidLength", "MidWidth", "TopLength", "TopWidth")
	r[leaf][r[leaf] == 0] <- NA

	getobs <- function(..., stratum=NA) {
		x <- data.frame(r[c("record_id", "date", "Plant_Number")], stratum=stratum, ...)
		names(x)[3] <- "plant_id"
		v <- x[!(names(x) %in% c("record_id", "date", "plant_id", "stratum", "pest_species", "insect_species", "severity_scale"))]
		x[rowSums(!is.na(v)) > 0, ]
	}

	aphids <- function(x, stratum) {
		n <- c("0", "1-10", "11-100", "101-500", ">500")[match(x, 0:4)]
		getobs(pest_species="aphid", insect_species="aphid", insect_abundance=n, stratum=stratum)
	}

	insects <- function(x, species) {
		getobs(insect_species=species, insect_abundance=as.character(x))
	}

	long <- carobiner::bindr(
		aphids(r$AphidCountAtBot, "bottom"),
		aphids(r$AphidCountAtMid, "middle"),
		aphids(r$AphidCountAtTop, "top"),
		aphids(r$AphidCountAtApex, "apex"),
		# one damage score per plant
		getobs(pest_species="aphid", pest_severity=as.character(r$AphidDamSev), severity_scale="0-5"),
		getobs(pest_species="whitefly", pest_incidence=r$WhiteflyAtBot, stratum="bottom"),
		getobs(pest_species="whitefly", pest_incidence=r$WhiteflyAtMid, stratum="middle"),
		getobs(pest_species="whitefly", pest_incidence=r$WhiteflyAtTop, stratum="top"),
		getobs(pest_species="leaf beetle", pest_incidence=r$LeafBeetleNum, pest_severity=as.character(r$LeafBeetleDam), severity_scale="1-5"),
		getobs(pest_species="mealybug", pest_incidence=r$Mil),
		insects(r$Syrph, "syrphid"),
		insects(r$Lbb, "ladybird beetle"),
		insects(r$Par, "parasitoid"),
		insects(r$Mum, "aphid mummy"),
		insects(r$Ph, "Pheidole"),
		insects(r$Camp1, "Camponotus species 1"),
		insects(r$Camp2, "Camponotus species 2"),
		insects(r$Myr, "Myrmicaria"),
		insects(r$SmallRed, "small red ant"),
		getobs(leaf_length=r$BotLength, leaf_width=r$BotWidth, stratum="bottom"),
		getobs(leaf_length=r$MidLength, leaf_width=r$MidWidth, stratum="middle"),
		getobs(leaf_length=r$TopLength, leaf_width=r$TopWidth, stratum="top")
	)
	stopifnot(!anyNA(long$record_id), !anyNA(long$date), !anyNA(long$plant_id))

	carobiner::write_files(path, meta, d, long=long, issues = issues, notes = notes)
}
