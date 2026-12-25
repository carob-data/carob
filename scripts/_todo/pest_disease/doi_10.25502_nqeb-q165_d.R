# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plant_number: number of the sampled plant within the plot
# pest_stage: life stage of the pest ("adult" or "nymph")
# pest_parasitized: number of individuals (included in pest_incidence) that were parasitized

carob_script <- function(path) {

"
IPM of cassava whiteflies and whitefly-transmitted viruses through farmer participatory trials using insecticidal cutting

RTB crops are of strategic importance to the future food security of Africa under predicted climate change scenarios. Cassava is the most important RTB crop in Africa, and its production and consumption are projected to increase due to its adaptability to climate change. Currently cassava is threatened by two viral diseases, cassava mosaic (CMD) and cassava brown streak (CBSD) disease. To boost and sustain cassava production there is a need to develop and deploy strategies that will halt/slow the spread of pandemics of these viruses. Approaches to achieve this include participatory surveillance based on digital tools as well as the promotion of IPM solutions such as use of clean planting materials and control of virus vectors. This project will seek to scale out the use of digital tools for diagnosis of pests and diseases (PlantVillage NURU), access to modern agronomic practices (AKILIMO) and access to clean seed planting material (SeedTracker). This study will strengthen surveillance methods for monitoring virus disease spread and develop early warning strategies that will facilitate tracking of disease fronts. IPM packages for control of cassava whiteflies will be developed through the evaluation and validation of insecticidal cutting dip treatments and spraying with entomopathogens.
"

issues <- "
	The plant spacing is not in the dataset; yield assumes 1 x 1 m, as in other cassava trials of the same team (doi:10.3389/fagro.2025.1623632).
	The dataset does not give the villages, the variety, or the planting and harvest dates.
	The severity scales are not described; 1-5 (1 = no symptoms) is assumed, as in doi:10.3389/fagro.2025.1623632.
	It is not clear if blocks 1 to 10 of the parasitism data are the ten farmers; they are kept as separate plots.
"

notes <- "
	Missing: yield_moisture, irrigated, N_fertilizer, P_fertilizer, K_fertilizer, planting_date, harvest_date
	There is one record per plot (farmer and treatment). The parasitism data have 50 plots of their own, without yield.
	yield is the mean fresh root weight of 30 plants per plot times the plant density.
	storage_density and stem_density are the mean numbers per plant times the plant density.
	root_infection is the percentage of all roots of a plot with brown streak symptoms.
	The long table has the observations of each plant at 1, 3, 6 and 10 months after planting.
	DAP is the number of months after planting times 30.
	Mandiplus contains thiamethoxam, mefenoxam and fludioxonil; Lecatech is Lecanicillium lecanii (doi:10.3389/fagro.2025.1623632).
	ID 134 of the yield data has 180 infected roots but only 4 roots; its infected roots were set to 0.
	ID 276 of the yield data has a stem height of 2 cm; set to NA.
"

	uri <- "doi:10.25502/nqeb-q165/d"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major = NA, minor = NA,
		data_organization = "IITA",
		publication = NA,
		project = "Mitigating the Impacts of Cassava Virus Epidemics and their Whitefly Vectors in East, Central and Southern Africa through Surveillance, Scaling of Digital Extension Tools, and IPM",
		design = "on-farm trial; 10 farmers with 5 treatments each",
		data_type = "on-farm experiment",
		treatment_vars = "insecticide_product;fungicide_product;seed_treatment",
		response_vars = "yield;pest_incidence;pest_severity;disease_severity",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "pest-and-disease-data.csv"]
	f2 <- ff[basename(ff) == "yield-data.csv"]
	f3 <- ff[basename(ff) == "parasitism-data.csv"]

	r1 <- read.csv(f1)
	r2 <- read.csv(f2)
	r3 <- read.csv(f3)

	trt <- c("Control" = "control", "Mandiplus" = "Mandiplus", "Imidacloprid" = "Imidacloprid",
		"Mandiplus + Lecatech" = "Mandiplus + Lecatech", "MandiLeca" = "Mandiplus + Lecatech",
		"Imidacloprid + Lecatech" = "Imidacloprid + Lecatech", "Imidacloprid+ Lecatech" = "Imidacloprid + Lecatech",
		"ImidaLeca" = "Imidacloprid + Lecatech")

	y <- data.frame(
		weight = r2$Total_Yield,
		roots = r2$Total_Root_Number,
		infected = r2$Total_Infected_Roots,
		plant_height = r2$Stem_Height,
		stems = r2$Stem_Numbers
	)
	# 180 is a copy of the stem height; all 4 roots are healthy
	y$infected[y$infected > y$roots] <- 0
	y$plant_height[y$plant_height < 10] <- NA

	d1 <- aggregate(y, data.frame(hhid = trimws(r2$Farmer), treatment = trt[trimws(r2$Treatment)]), mean, na.rm = TRUE)
	# assumed spacing of 1 x 1 m, see issues
	d1$plant_density <- 10000
	# from g per plant to kg/ha
	d1$yield <- d1$weight * d1$plant_density / 1000
	d1$storage_density <- d1$roots * d1$plant_density
	d1$stem_density <- d1$stems * d1$plant_density
	d1$root_infection <- 100 * d1$infected / d1$roots
	d1$weight <- d1$roots <- d1$infected <- d1$stems <- NULL
	d1$trial_id <- d1$hhid
	d1$plot_id <- paste(d1$hhid, d1$treatment, sep = "_")

	d2 <- unique(data.frame(block_id = as.character(r3$Block), treatment = trt[trimws(r3$Treatment)]))
	d2$trial_id <- paste0("parasitism_", d2$block_id)
	d2$plot_id <- paste(d2$trial_id, d2$treatment, sep = "_")

	d <- carobiner::bindr(d1, d2)
	d$record_id <- 1:nrow(d)

	mandi <- grepl("Mandiplus", d$treatment)
	products <- c("control" = "none", "Imidacloprid" = "imidacloprid", "Mandiplus" = "thiamethoxam",
		"Imidacloprid + Lecatech" = "imidacloprid;lecanicillium lecanii",
		"Mandiplus + Lecatech" = "thiamethoxam;lecanicillium lecanii")
	d$insecticide_used <- d$treatment != "control"
	d$insecticide_product <- products[d$treatment]
	d$fungicide_used <- mandi
	d$fungicide_product <- ifelse(mandi, "mefenoxam;fludioxonil", "none")
	d$seed_treatment <- "none"
	d$seed_treatment[mandi] <- "cuttings dipped in thiamethoxam, mefenoxam and fludioxonil"
	d$seed_treatment[grepl("Imidacloprid", d$treatment)] <- "cuttings dipped in imidacloprid"

	d$crop <- "cassava"
	d$yield_part <- "roots"
	d$yield_isfresh <- TRUE
	d$country <- "Tanzania"
	d$latitude <- -6.52471
	d$longitude <- 35.78784
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 400000
	d$geo_source <- "dataset coverage metadata (country)"
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$stress <- "pests;disease"

	base <- data.frame(
		record_id = d$record_id[match(paste(trimws(r1$Farmer), trt[trimws(r1$Treatment)], sep = "_"), d$plot_id)],
		plant_number = as.integer(r1$Plant),
		DAP = 30L * as.integer(sub("MAP", "", trimws(r1$Period)))
	)

	dd <- carobiner::bindr(
		data.frame(base, pest_species = "Bemisia tabaci", pest_stage = "adult", pest_incidence = r1$Whitefly_adults),
		data.frame(base, pest_species = "Bemisia tabaci", pest_stage = "nymph", pest_incidence = r1$Whitefly_nymphs),
		data.frame(base, pest_species = "Mononychellus tanajoa", pest_severity = as.character(r1$Cassava_green_mite_severity), severity_scale = "1-5"),
		data.frame(base, disease = "cassava mosaic", disease_severity = as.character(r1$Cassava_mosaic_disease_severity), severity_scale = "1-5"),
		data.frame(base, disease = "cassava brown streak", disease_severity = as.character(r1$Cassava_brown_streak_severity), severity_scale = "1-5"),
		data.frame(
			record_id = d$record_id[match(paste0("parasitism_", r3$Block, "_", trt[trimws(r3$Treatment)]), d$plot_id)],
			plant_number = as.integer(r3$Plant), DAP = 30L * as.integer(r3$Month),
			pest_species = "Bemisia tabaci", pest_stage = "nymph",
			pest_incidence = r3$Total_nymphs, pest_parasitized = r3$Parasitized_nymphs
		)
	)

	carobiner::write_files(path, meta, d, long = dd, issues = issues, notes = notes)
}
