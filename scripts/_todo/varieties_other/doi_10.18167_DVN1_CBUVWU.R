# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# data_organization: CARBAP (Centre Africain de Recherches sur Bananiers et Plantains, Cameroon)

## NEW VARIABLES
# plant_id: identifier of the plant (mat); there are nine in each plot
# plant_position: position of the plant in the plot (1-9)
# hands: number of hands of the bunch
# fingers: number of fingers of the bunch
# shoot: the shoot that was measured, "mother plant" or "sucker" (in the long data)
# pseudostem_girth: girth of the pseudostem at 50 cm above the soil, cm
# emitted_leaves: number of leaves that were emitted since planting
# living_leaves: number of living leaves
# emitted_leaf_area: total area of all leaves that were emitted since planting, m2/plant
# leaf_rank: rank of the leaf, in order of emission (1 is the oldest leaf)
# leaf_length: length of the leaf blade, cm
# leaf_width: width of the leaf blade, cm

carob_script <- function(path) {

"
The 'Plantain-Optim' dataset: growth, development and yield of 405 plantains

The 'Plantain-Optim' dataset contains growth, development and yield data of 405 plantain every 15 days from planting to harvest. These data represent 9 plantain varieties, included 5 natural plantains (Essong, Batard, French clair, Mbouroukou n°3 and Big Ebanga) and 4 plantain-like hybrids (CRBP39, FHIA21, DD248, DC535). These data come from the 'Optim' experiment conducted at CARBAP station (Cameroon) from 2009 to 2011.
"

issues <- "
	The paper has 29 July 2009 as planting date (used); the metadata of the dataset has 29 June 2009.
	It is assumed that the P and K rates in the paper are for the elements, not for P2O5 and K2O.
	The rates of K, Ca and Mg are above the terminag maximum. They are for a year; plantain gets much more than other crops.
"

notes <- "
	There is one record for each plant (mat), with the first bunch only.
	Yield is the bunch weight multiplied by the plant density (2 x 3 m; 1667 plants/ha).
	Location, spacing, fertilizer, irrigation, and crop protection are from the paper.
	The long data have the growth of the mother plant and of the sucker (every 15 days), the state at flowering and harvest, and leaf size.
	The green leaf area per plant was multiplied with the plant density to get the LAI.
	The green area at flowering is in a column without a name, because of an extra tab in the header of the file.
	The sucker data have three records for most plants at 280 DAP, and very few at 308 and 322 DAP.
	The second and third of these records were assigned to 308 and 322 DAP; plant growth is consistent with that.
	Two typos in the sucker data were fixed (68;5 to 68.5 and 9* to 9).
	MISSING: yield_moisture
	NOT PROCESSED
	Number of fingers per hand; intervals between inflorescence stages; intervals in degree-days.
"

	uri <- "doi:10.18167/DVN1/CBUVWU"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIRAD;CARBAP",
		publication = "doi:10.1016/j.dib.2018.01.065",
		project = "Optim",
		design = "completely randomized, five replicates",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;hands;fingers;flowering_days;harvest_days;plant_height;pseudostem_girth;emitted_leaves;living_leaves;emitted_leaf_area;LAI;leaf_length;leaf_width",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_completion = 95
	)

	f1 <- ff[basename(ff) == "optim_mp-harvest.txt"]
	f2 <- ff[basename(ff) == "optim_mp-flowering.txt"]
	f3 <- ff[basename(ff) == "optim_mp-growth.txt"]
	f4 <- ff[basename(ff) == "optim_sucker-growth.txt"]
	f5 <- ff[basename(ff) == "optim_mp-leaves-length.txt"]
	f6 <- ff[basename(ff) == "optim_mp-leaves-width.txt"]

	nas <- c("NA", "#N/A", "")
	r1 <- read.delim(f1, na.strings=nas)
	# the header has an extra tab; the 16th column is GAf (green area at flowering)
	r2 <- read.delim(f2, fileEncoding="UTF-16", na.strings=nas, strip.white=TRUE)[, 1:16]
	names(r2)[16] <- "GAf"
	r3 <- read.delim(f3, na.strings=nas)
	r4 <- read.delim(f4, na.strings=nas)
	r5 <- read.delim(f5, na.strings=nas, check.names=FALSE)
	r6 <- read.delim(f6, na.strings=nas, check.names=FALSE)

	# paper: 2 x 3 m
	dens <- 10000 / 6

	d1 <- data.frame(
		record_id = 1:nrow(r1),
		plant_id = as.character(r1$Plant),
		plot_id = as.character(r1$Plot),
		plant_position = r1$Pos,
		code = r1$Var,
		harvest_days = r1$PHP1,
		# kg/plant to kg/ha
		yield = r1$BW * dens,
		hands = r1$NHB,
		fingers = r1$NFB
	)

	d2 <- data.frame(
		plant_id = as.character(r2$Plant),
		flowering_days = r2$PFP
	)
	d <- merge(d1, d2, by="plant_id", all.x=TRUE)

	# names from the abstract; types and groups from Table 1 in the paper
	vars <- data.frame(
		code = c("BA", "BE", "ES", "FC", "MB", "CR", "DC", "DD", "FH"),
		variety = c("Batard", "Big Ebanga", "Essong", "French clair", "Mbouroukou n°3", "CRBP39", "DC535", "DD248", "FHIA21"),
		variety_type = c(rep("natural plantain (AAB)", 5), rep("plantain-like hybrid (AAAB)", 4)),
		variety_traits = c("French Horn", "False Horn", "French", "French", "False Horn", NA, NA, NA, NA)
	)
	d <- merge(d, vars, by="code", all.x=TRUE)
	d$variety_code <- d$code
	d$code <- NULL
	d$treatment <- d$variety

	# replicates: plots by variety
	p <- unique(d[, c("variety", "plot_id")])
	p <- p[order(p$variety, p$plot_id), ]
	p$rep <- as.integer(stats::ave(1:nrow(p), p$variety, FUN=seq_along))
	d <- merge(d, p, by=c("variety", "plot_id"), all.x=TRUE)

	d$trial_id <- "CARBAP_Optim"
	d$crop <- "plantain"
	d$yield_part <- "fruit"
	d$yield_isfresh <- TRUE
	d$planting_date <- "2009-07-29"
	d$harvest_date <- as.character(as.Date(d$planting_date) + d$harvest_days)

	d$row_spacing <- 300
	d$plant_spacing <- 200
	d$plant_density <- dens
	# nine plants of 6 m2
	d$plot_area <- 54

	# paper: g/plant per year (270 N, 140 P, 900 K, 400 Ca, 300 Mg, and 100 S), twice a month
	d$N_fertilizer <- 270 * dens / 1000
	d$P_fertilizer <- 140 * dens / 1000
	d$K_fertilizer <- 900 * dens / 1000
	d$Ca_fertilizer <- 400 * dens / 1000
	d$Mg_fertilizer <- 300 * dens / 1000
	d$S_fertilizer <- 100 * dens / 1000

	# paper: every two days in the dry season
	d$irrigated <- TRUE
	d$irrigation_interval <- 2
	d$weeding_done <- TRUE
	d$weeding_method <- "manual;herbicide"
	d$herbicide_used <- TRUE
	d$insecticide_used <- TRUE
	d$fungicide_used <- TRUE
	d$fungicide_interval <- 7L

	d$country <- "Cameroon"
	d$adm1 <- "Littoral"
	d$adm2 <- "Moungo"
	d$location <- "Njombé"
	# paper: 4 34' N, 9 38' E, 79 m
	d$latitude <- 4.5667
	d$longitude <- 9.6333
	d$elevation <- 79
	d$geo_from_source <- TRUE
	d$geo_uncertainty <- 2000

	d$on_farm <- FALSE
	d$is_survey <- FALSE


	# growth of the mother plants
	d3 <- data.frame(
		plant_id = as.character(r3$Plant),
		shoot = "mother plant",
		DAP = r3$DAP,
		plant_height = r3$Ht,
		pseudostem_girth = r3$G50,
		emitted_leaves = r3$NEL,
		living_leaves = r3$NLL,
		emitted_leaf_area = r3$ELA,
		# m2/plant to m2/m2
		LAI = r3$GFA * dens / 10000
	)

	d4 <- data.frame(
		plant_id = as.character(r4$Plant),
		shoot = "sucker",
		DAP = r4$DAP,
		plant_height = as.numeric(r4$Hts),
		pseudostem_girth = as.numeric(sub(";", ".", r4$G50s, fixed=TRUE)),
		emitted_leaves = r4$NELs,
		living_leaves = as.numeric(sub("*", "", r4$NLLs, fixed=TRUE))
	)
	# extra records for 280 DAP belong to the later dates that are missing for that plant
	days <- c(294L, 308L, 322L)
	for (p in unique(d4$plant_id)) {
		i <- which(d4$plant_id == p & d4$DAP == 280)[-1]
		d4$DAP[i] <- setdiff(days, d4$DAP[d4$plant_id == p])
	}

	d5 <- data.frame(
		plant_id = as.character(r2$Plant),
		shoot = "mother plant",
		growth_stage = "flowering",
		DAP = r2$PFP,
		plant_height = r2$Htf,
		pseudostem_girth = r2$G50f,
		emitted_leaves = r2$NELf,
		living_leaves = r2$NLLf,
		emitted_leaf_area = r2$TEFAf,
		LAI = r2$GAf * dens / 10000
	)

	d6 <- data.frame(
		plant_id = as.character(r1$Plant),
		shoot = "mother plant",
		growth_stage = "harvest",
		DAP = r1$PHP1,
		living_leaves = r1$NLLh,
		LAI = r1$GAh * dens / 10000
	)

	# leaf size; both files have one row for each plant and one column for each leaf
	d7 <- data.frame(
		plant_id = as.character(rep(r5[[1]], ncol(r5)-1)),
		shoot = "mother plant",
		leaf_rank = rep(1:(ncol(r5)-1), each=nrow(r5)),
		leaf_length = unlist(r5[,-1], use.names=FALSE)
	)
	d8 <- data.frame(
		plant_id = as.character(rep(r6[[1]], ncol(r6)-1)),
		leaf_rank = rep(1:(ncol(r6)-1), each=nrow(r6)),
		leaf_width = unlist(r6[,-1], use.names=FALSE)
	)
	d7 <- merge(d7, d8, by=c("plant_id", "leaf_rank"), all=TRUE)

	dlong <- carobiner::bindr(d3, d4, d5, d6, d7)
	v <- c("plant_height", "pseudostem_girth", "emitted_leaves", "living_leaves", "emitted_leaf_area", "LAI", "leaf_length", "leaf_width")
	dlong <- dlong[rowSums(!is.na(dlong[, v])) > 0, ]
	dlong <- merge(dlong, d[, c("plant_id", "record_id")], by="plant_id", all.x=TRUE)
	dlong$plant_id <- NULL

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}
