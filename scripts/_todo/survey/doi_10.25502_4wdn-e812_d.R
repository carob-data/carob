# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plant_number: number of the sampled plant within the plot and growth stage
# pest_stage: life stage of the pest ("larva", "dead larva" or "pupa")
# plant_part: part of the plant where the pest was found

carob_script <- function(path) {

"
Spatiotemporal infestation of maize by FAW and stemborer in Cameroon

Biological invasion is a global concern with species deployed out of native range, the most recent in Africa being the invasion by Fall armyworm (FAW) Spodoptera frugiperda J.E. Smith (Lepidoptera: Noctuidae). One of the most mentioned ecological consequences is the capacity of invaders to change native communities' structure. Busseola fusca Fuller (Lepidoptera: Noctuidae) has long been the most destructive pests of maize in Africa. Few or no studies have attempted to look at the interaction between FAW and native maize pests over a cropping cycle for sustainable management.
"

issues <- "
	There are no treatments and no yields; the data show how pests change over the season.
	The maize was sown with 50 x 25 cm spacing (doi:10.1111/jen.12827); the number of plants per hill is not clear.
"

notes <- "
	Missing: yield, yield_moisture, harvest_date
	There is one record per plot; the pest counts of about 10 plants per plot at each growth stage are in the long table.
	Site, variety, sowing month, spacing, manure and fertilizer are from doi:10.1111/jen.12827.
	N, P and K are not given as the number of plants per ha is not clear (11 g NPK 20-10-10 and 11 g urea per plant).
	plant_number is the order of the plants in the file.
	The plots were on the IITA station; as there are no treatments, this is a survey and not an experiment.
	The two rows with sums of the counts (without a season) were removed.
	Not processed: Total_SB, the sum of the stem borers, and the presence/absence columns.
	Not processed: Co_Infest, which can be derived from the counts.
"

	uri <- "doi:10.25502/4wdn-e812/d"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;Drexel",
		publication = "doi:10.1111/jen.12827",
		project = "Spatio-temporal partitioning and parasitoids sharing by Fall armyworm and indigenous maize insect borers in Cameroon",
		design = "maize without treatments in 4 blocks in 2 seasons; 10 plants per plot dissected at each of 7 growth stages",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "pest_incidence",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "spatio-temporal-partitioning-dataset140720201.csv"]
	r <- read.csv(f, fileEncoding="latin1")
	# remove two rows with sums
	r <- r[!is.na(r$Season), ]

	season <- c("first", "second")[r$Season]
	plot_id <- paste(season, r$Block, sep = "_")

	d <- unique(data.frame(
		plot_id = plot_id,
		trial_id = season,
		season = season,
		planting_date = c("2017-04", "2017-09")[r$Season],
		block_id = as.character(r$Block),
		rep = r$Block
	))
	d$record_id <- 1:nrow(d)

	d$country <- "Cameroon"
	d$adm1 <- "Centre"
	d$location <- "Nkolbisson"
	# 03 51.791 N, 011 27.706 E in doi:10.1111/jen.12827
	d$latitude <- 3.86318
	d$longitude <- 11.46177
	d$elevation <- 747
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 500
	d$geo_source <- "doi:10.1111/jen.12827"
	d$crop <- "maize"
	d$variety <- "PVA Syn6"
	d$yield_part <- "grain"
	d$plot_area <- 15
	d$row_spacing <- 50
	d$plant_spacing <- 25
	d$OM_used <- TRUE
	d$OM_type <- "poultry manure"
	d$fertilizer_used <- TRUE
	d$fertilizer_type <- "NPK;urea"
	d$irrigated <- FALSE
	d$stress <- "pests"
	d$on_farm <- FALSE
	d$is_survey <- TRUE

	stage <- trimws(r$Growth_stage)
	base <- data.frame(
		record_id = d$record_id[match(plot_id, d$plot_id)],
		growth_stage = stage,
		plant_number = ave(r$ID, plot_id, stage, FUN = seq_along)
	)
	faw_part <- tolower(trimws(r$Plant_partFAW))
	sb_part <- tolower(trimws(r$Plant_partSB))

	dd <- rbind(
		data.frame(base, pest_species = "Spodoptera frugiperda", pest_stage = "larva", pest_incidence = r$FAW_Larvae, plant_part = faw_part),
		data.frame(base, pest_species = "Busseola fusca", pest_stage = "larva", pest_incidence = r$Bf_Larvae, plant_part = sb_part),
		data.frame(base, pest_species = "Eldana saccharina", pest_stage = "larva", pest_incidence = r$Es_Larvae, plant_part = sb_part),
		data.frame(base, pest_species = "Mussidia nigrivenella", pest_stage = "larva", pest_incidence = r$M_n_Larvae, plant_part = sb_part),
		# formerly Cryptophlebia leucotreta
		data.frame(base, pest_species = "Thaumatotibia leucotreta", pest_stage = "larva", pest_incidence = r$Cryp_leuco_Larvae, plant_part = sb_part),
		data.frame(base, pest_species = "Sesamia calamistis", pest_stage = "larva", pest_incidence = r$Sc_Larvae, plant_part = sb_part),
		data.frame(base, pest_species = "stem borer", pest_stage = "dead larva", pest_incidence = r$Dead_SB, plant_part = sb_part),
		data.frame(base, pest_species = "stem borer", pest_stage = "pupa", pest_incidence = r$Pupae, plant_part = sb_part)
	)
	dd <- dd[!is.na(dd$pest_incidence), ]
	dd$plant_part[dd$pest_incidence == 0 | dd$plant_part == ""] <- NA

	carobiner::write_files(path, meta, d, long=dd, issues = issues, notes = notes)
}
