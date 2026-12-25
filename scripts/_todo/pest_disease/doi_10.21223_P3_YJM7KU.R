# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# pest_count: number of individuals of pest_species counted per sampling unit (not an integer:
#             the files store means over the plants that were sampled; the number of plants is not reported)

carob_script <- function(path) {

"
Dataset for: Pest Dynamics in Conservation Agriculture-Based Zero Tillage Potato Systems: A Three-Season Study in Bihar, India (2022-2025)

As part of the GIZ–PZTM project, the trial was established in 2021, while the pest dynamics study was conducted over three consecutive potato-growing seasons (2022–23, 2023–24, and 2024–25) at the ICAR–Central Potato Research Institute, Regional Station, Patna, Bihar, India, along with complementary farmer-field trials in Patna and Nalanda districts.

The region has a humid subtropical climate with variable seasonal rainfall and temperatures. The experiment was laid out in a randomized complete block design (RCBD) with four treatments combining different tillage, crop establishment, and residue mulch practices, each replicated four times. The potato variety Kufri Pukhraj was used across treatments, with maize included in one treatment. Standard agronomic and meteorological data were recorded throughout the study period.

Location of the Experiments:
The trial was established in 2021; however, the pest dynamics study started one year later and was conducted over three consecutive potato-growing seasons—2022–23, 2023–24, and 2024–25—at the ICAR–Central Potato Research Institute, Regional Station, Patna, Bihar, India.

Complementary farmer-field trials were carried out in six villages of Patna district (Kurkuri, Faridpur, Korji, Maner, Danapur, Phulelpur) and two villages of Nalanda district (Kari, Meyar). The region has a humid subtropical climate (Köppen Cwa) and belongs to the Indo-Gangetic Plains agro-ecological zone of eastern India.
"

issues <- "
	The abstract says the four station treatments combine tillage, crop establishment and residue mulch, but the files only give the tillage codes CT, ZT, MT and PBs; the mulch rate, and which treatment included maize, are not stated, so mulch is only recorded for the on-farm ZT fields.
	The abstract says four replicates for the station trial, but the station sheets have three replicate columns (R1-R3 / Rep 1-3).
	The sampling unit of the arthropod counts is not reported; the values are not integers, so they are means over the plants sampled in a plot.
	The station insect sheet calls one group \"Spider mite population\" and the derived sheet of the same file calls it \"Spider population\"; it is taken as the pest spider mite.
	In the farmer-field insect sheet the Kari and Meyar rows are repeated inside the 3-year summary block; 84 of their 864 non-missing values disagree with the complete rows above, which are the ones used.
	Village coordinates are not in the source and come from the processor's memory; those of Kurkuri, Faridpur, Korji and Phulelpur are the least certain.
	No yield, planting date, fertilizer or irrigation data are in this dataset.
"

notes <- "
	Missing: yield, yield_part, yield_moisture, irrigated, N_fertilizer, P_fertilizer, K_fertilizer
	Three rabi potato seasons (2022-23 to 2024-25) in Bihar: 40 on-farm fields (CT vs ZT in 6 villages of Patna and, in 2024-25 only, 2 of Nalanda) and 36 station plots (4 treatments x 3 replicates x 3 seasons) at ICAR-CPRI RS Patna.
	The on-farm records have no replicate: there is one field per village, treatment and season.
	All four raw sheets end in a \"Pooled (3 years)\" block of 3-year means; a few rows inside it carry a year label instead. These were checked (the station \"2024-25\" rows for MT and PBs at the reproductive stage are the mean of the three years, and the farmer-field \"2024-25\" rows for Kari and Meyar repeat rows that are already above), so everything from the first pooled row down is dropped.
	The station replicate data (R1-R3 per disease, Rep 1-3 per arthropod) are only in the two \"Analysis_average\" workbooks, together with derived sheets; the replicate columns are raw observations, the Average and S Error columns next to them are derived and were not processed.
	Disease severity (%) and arthropod counts are in long: for the on-farm fields with order 1-10 (the ten evaluations of the data dictionary), for the station with rep (in d) and growth_stage. The on-farm insect counts also have growth_stage.
	Natural enemies (lady beetle, spider, ant) are in insect_species and insect_abundance, pests in pest_species and pest_count. On the farmer fields lady beetle, pentatomid bug and spider were only counted in 2024-25 (480 of 1200 values each); at the station ants were only counted in 2024-25 (36 values), and the potato tuber moth was not counted at all.
	The on-farm ZT fields are the PZTM practice (potato zero tillage with rice straw mulch, after the project name and the keyword \"Rice straw mulch\"), so mulch_type is \"straw\" for those.
	The variety is only reported for the station trial (Kufri Pukhraj).
	Not processed: the Average and S Error columns of all four sheets, and the derived sheets \"disease average data\", \"Average Agronomic trial_CPRS.\", \"Insect average data\" and \"Agronomic trial CPRS-Average\".
	Not processed: the \"Cut worm (Damaged Tubers 100/plot)\" and \"Tuber moth (Damaged tubers 100/plot)\" columns of \"Agronomic trial CPRS-Average\", which are empty.
"

	uri <- "doi:10.21223/P3/YJM7KU"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP;CPRI;BISA",
		publication = NA,
		project = "GIZ-PZTM",
		design = "on-station: RCBD with 3 replicates; on-farm: paired CT and ZT fields, one per village",
		data_type = "experiment",
		treatment_vars = "land_prep_method",
		response_vars = "disease_severity;pest_count;insect_abundance",
		carob_contributor = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "01_PZTM_Disease_Dynamics_2025.xlsx"]
	f2 <- ff[basename(ff) == "02_PZTM_Disease_Dynamics_2026.xlsx"]
	f3 <- ff[basename(ff) == "02_Analysis_average_PZTM_Disease_Dynamics_2025.xlsx"]
	f4 <- ff[basename(ff) == "04_Analysis_and_average_PZTM_Insect-Pest_2026.xlsx"]

	r1 <- carobiner::read.excel(f1, sheet="Disease field data_raw")
	r2 <- carobiner::read.excel(f2, sheet="Insect farmers field data_raw")
	r3 <- carobiner::read.excel(f3, sheet="Agronomic trial_CPRS")
	# in this sheet the arthropod group is in row 1 (the names of r4) and "Rep 1/2/3",
	# "Average" and "S Error" are in row 2 (the first row of r4)
	r4 <- carobiner::read.excel(f4, sheet="Agronomic trial_CPRS")

	# everything from the first "Pooled (3 years)" row down is a block of 3-year means
	x1 <- r1[1:(match("Pooled (3 years)", r1$years) - 1), ]
	x2 <- r2[1:(match("Pooled (3 years)", r2$years) - 1), ]
	x3 <- r3[1:(match("Pooled (3 years)", r3$years) - 1), ]

	grp <- names(r4)
	grp[startsWith(grp, "...")] <- NA
	grp <- grp[!is.na(grp)][cumsum(!is.na(grp))]
	sub <- trimws(as.character(unlist(r4[1, ])))
	# the three "Rep" labels of the ant block are empty in the sheet
	sub[which(grp == "Ant population")[1:3]] <- c("Rep 1", "Rep 2", "Rep 3")
	x4 <- r4[-1, ]
	names(x4) <- paste(grp, sub)
	x4 <- x4[1:(match("Pooled (3 years)", x4$`Aphid population years`) - 1), ]

	# the same village is written in several ways across the sheets
	sites <- data.frame(
		site = c("CPRS-Patna", "Kurkuri, Patna", "Kurkuri,", "Faridpur, Patna", "Faridpur",
			"Korji", "Korji, Patna", "Maner, Patna", "Maner", "Danapur, Patna", "Danapur",
			"Phulelpur, Patna", "Phuleapur", "Kari, Bihar Sarif, Nalanda", "Meyar, Bihar Sarif, Nalanda"),
		location = c("CPRS Patna", "Kurkuri", "Kurkuri", "Faridpur", "Faridpur",
			"Korji", "Korji", "Maner", "Maner", "Danapur", "Danapur",
			"Phulelpur", "Phulelpur", "Kari", "Meyar")
	)
	stopifnot(all(c(x1$site, x2$site, x3$site) %in% sites$site))

	# station and village coordinates; not in the source, from the processor's memory
	place <- data.frame(
		location = c("CPRS Patna", "Kurkuri", "Faridpur", "Korji", "Maner", "Danapur", "Phulelpur", "Kari", "Meyar"),
		adm2 = c("Patna", "Patna", "Patna", "Patna", "Patna", "Patna", "Patna", "Nalanda", "Nalanda"),
		latitude = c(25.5922, 25.5657, 25.6601, 25.5583, 25.6460, 25.6358, 25.4334, 25.2520, 25.0515),
		longitude = c(85.0747, 85.0831, 84.9158, 85.0150, 84.8729, 85.0465, 85.6315, 85.4817, 85.3720),
		geo_uncertainty = c(1000, rep(10000, 8))
	)

	tillage <- data.frame(
		Treatment = c("CT", "ZT", "MT", "PBs"),
		treatment = c("conventional tillage", "zero tillage with straw mulch", "minimum tillage", "permanent beds"),
		land_prep_method = c("conventional", "none", "minimum tillage", "permanent beds")
	)

	# one on-farm record per village, treatment and season (both sheets have the same fields)
	df <- unique(rbind(
		data.frame(site=x1$site, Treatment=x1$Treatment, yr=x1$years),
		data.frame(site=x2$site, Treatment=x2$Treatment, yr=x2$years)
	))
	df <- merge(merge(df, sites, by="site"), place, by="location")
	df$variety <- NA_character_
	df$rep <- NA_integer_
	df$on_farm <- TRUE
	# the station trial has one record per treatment, season and replicate
	ds <- expand.grid(site="CPRS-Patna", yr=unique(x3$years), rep=1:3, Treatment=tillage$Treatment,
		stringsAsFactors=FALSE)
	ds <- merge(merge(ds, sites, by="site"), place, by="location")
	ds$variety <- "Kufri Pukhraj"
	ds$on_farm <- FALSE

	d <- merge(rbind(df, ds), tillage, by="Treatment")
	stopifnot(nrow(d) == nrow(df) + nrow(ds))
	d$trial_id <- paste(d$location, d$yr, sep="_")
	d$country <- "India"
	d$adm1 <- "Bihar"
	d$crop <- "potato"
	d$season <- "rabi"
	# rabi potato is planted at the end of the first year and harvested early in the second
	d$planting_date <- substr(d$yr, 1, 4)
	d$harvest_date <- paste0("20", substr(d$yr, 6, 7))
	# the on-farm ZT fields are the PZTM practice: zero tillage under rice straw mulch
	d$mulch_type <- ifelse(d$on_farm & d$Treatment == "ZT", "straw", NA_character_)
	d$severity_scale <- "0-100"
	d$stress <- "pests;disease"
	d$geo_from_source <- FALSE
	d$geo_source <- "LLM memory"
	d$is_survey <- FALSE
	d$record_id <- 1:nrow(d)

	# turns a block of repeated-measurement columns into one row per measurement
	tolong <- function(x, cols, record_id, order, growth_stage) {
		data.frame(
			record_id = rep(record_id, length(cols)),
			order = rep(order, each=nrow(x)),
			growth_stage = rep(tolower(growth_stage), length(cols)),
			value = as.numeric(unlist(x[cols], use.names=FALSE))
		)
	}

	diseases <- data.frame(
		prefix = c("EB", "LB", "LC", "BS", "CS"),
		disease = c("early blight", "potato late blight", "leaf curl", "black scurf", "common scab")
	)
	bugs <- data.frame(
		prefix = c("ap", "wf", "lm", "ptm", "cp", "pbp", "lbp", "sp"),
		species = c("aphid", "whitefly", "leafminer", "potato tuber moth", "cutworm",
			"pentatomid bug", "lady beetle", "spider"),
		is_pest = c(TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, FALSE)
	)
	# the station sheets name the same groups differently
	sdis <- data.frame(
		prefix = c("Early blight (Severity%)-R", "Late blight (Severity %) R", "Leaf curl (severity %) R"),
		disease = c("early blight", "potato late blight", "leaf curl")
	)
	sbugs <- data.frame(
		prefix = c("Aphid population", "White fly population", "Leafminer population",
			"Cut worm (Agrotis ipsilon", "Lady beetal population", "Pentatomid bug population",
			"Spider mite population", "Ant population"),
		species = c("aphid", "whitefly", "leafminer", "cutworm", "lady beetle", "pentatomid bug",
			"spider mite", "ant"),
		is_pest = c(TRUE, TRUE, TRUE, TRUE, FALSE, TRUE, TRUE, FALSE)
	)

	stopifnot(all(paste0(rep(diseases$prefix, each=10), 1:10) %in% names(x1)))
	stopifnot(all(paste0(rep(bugs$prefix, each=10), 1:10) %in% names(x2)))
	stopifnot(all(paste0(rep(sdis$prefix, each=3), 1:3) %in% names(x3)))
	stopifnot(all(paste(rep(sbugs$prefix, each=3), "Rep", 1:3) %in% names(x4)))

	fid1 <- d$record_id[match(paste(x1$site, x1$Treatment, x1$years), paste(d$site, d$Treatment, d$yr))]
	fid2 <- d$record_id[match(paste(x2$site, x2$Treatment, x2$years), paste(d$site, d$Treatment, d$yr))]
	sid <- lapply(1:3, function(i)
		d$record_id[match(paste(x3$Treatment, x3$years, i), paste(d$Treatment, d$yr, d$rep))])
	sid4 <- lapply(1:3, function(i)
		d$record_id[match(paste(x4$`Aphid population Treatment`, x4$`Aphid population years`, i),
			paste(d$Treatment, d$yr, d$rep))])
	stopifnot(!anyNA(c(fid1, fid2, unlist(sid), unlist(sid4))))

	long1 <- do.call(rbind, lapply(1:nrow(diseases), function(i) {
		z <- tolong(x1, paste0(diseases$prefix[i], 1:10), fid1, 1:10, NA_character_)
		z$disease <- diseases$disease[i]
		z
	}))
	long3 <- do.call(rbind, lapply(1:nrow(sdis), function(i) {
		z <- do.call(rbind, lapply(1:3, function(r)
			tolong(x3, paste0(sdis$prefix[i], r), sid[[r]], NA_integer_, x3$Stage)))
		z$disease <- sdis$disease[i]
		z
	}))
	dis <- rbind(long1, long3)
	dis <- data.frame(dis[, c("record_id", "order", "growth_stage")], disease=dis$disease,
		disease_severity = as.character(dis$value), pest_species=NA_character_, pest_count=NA_real_,
		insect_species=NA_character_, insect_abundance=NA_character_)

	long2 <- do.call(rbind, lapply(1:nrow(bugs), function(i) {
		z <- tolong(x2, paste0(bugs$prefix[i], 1:10), fid2, 1:10, x2$Stage)
		z$species <- bugs$species[i]
		z$is_pest <- bugs$is_pest[i]
		z
	}))
	long4 <- do.call(rbind, lapply(1:nrow(sbugs), function(i) {
		z <- do.call(rbind, lapply(1:3, function(r)
			tolong(x4, paste(sbugs$prefix[i], "Rep", r), sid4[[r]], NA_integer_,
				x4$`Aphid population Stage`)))
		z$species <- sbugs$species[i]
		z$is_pest <- sbugs$is_pest[i]
		z
	}))
	ins <- rbind(long2, long4)
	ins <- data.frame(ins[, c("record_id", "order", "growth_stage")], disease=NA_character_,
		disease_severity = NA_character_,
		pest_species = ifelse(ins$is_pest, ins$species, NA_character_),
		pest_count = ifelse(ins$is_pest, ins$value, NA_real_),
		insect_species = ifelse(ins$is_pest, NA_character_, ins$species),
		insect_abundance = ifelse(ins$is_pest, NA_character_, as.character(ins$value))
	)

	dlong <- rbind(dis, ins)
	dlong <- dlong[!is.na(dlong$disease_severity) | !is.na(dlong$pest_count) | !is.na(dlong$insect_abundance), ]
	stopifnot(!anyDuplicated(dlong[, c("record_id", "order", "growth_stage", "disease", "pest_species", "insect_species")]))
	dlong <- dlong[order(dlong$record_id), ]
	rownames(dlong) <- NULL

	d$site <- NULL
	d$Treatment <- NULL
	d$yr <- NULL
	rownames(d) <- NULL

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
