# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plant_number: number of the sampled plant within the plot
# pest_stage: life stage of the pest ("adult" or "nymph")

carob_script <- function(path) {

"
Efficacy of botanical oils and cutting dipping in insecticides for control of cassava Bemisia tabaci whitefly

The project evaluated efficacy of crude formulation of neem oil, commercial neem oil in combination with cutting dipping in insecticides solutions for control of whiteflies in cassava.
"

issues <- "
	The plant spacing is not in the dataset; yield assumes 1 x 1 m, as in other cassava trials of the same team (doi:10.3389/fagro.2025.1623632).
	The trial site, variety, and planting and harvest dates are not in the dataset.
	The 2023 file has months 1 to 6 without a unit; assumed to be months after planting as in 2024.
"

notes <- "
	Missing: yield_moisture, N_fertilizer, P_fertilizer, K_fertilizer, irrigated, planting_date
	yield is the mean fresh root weight of the 12 plants per plot times the plant density.
	storage_density is the mean number of roots per plant times the plant density.
	The long table has the monthly observations of each plant.
	DAP is the number of months after planting times 30.
	The Block and Treatment headers are swapped in 2024-whitefly-virus.csv; this was corrected.
	Mandiplus contains thiamethoxam, fludioxonil and metalaxyl-M (mefenoxam) (doi:10.1111/jen.70046).
	Neem oil was sprayed every month until six months after planting (doi:10.1111/jen.70046).
	harvest_date is the year in the file name; the seasons were 2022/23 and 2023/24.
"

	uri <- "doi:10.25502/34f2-0h91/d"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;Keele",
		publication = "doi:10.1111/jen.70046",
		project = "Novel botanical formulations for control of virus vectors",
		design = "RCBD; 4 blocks; 12 plants per plot",
		data_type = "experiment",
		treatment_vars = "insecticide_product;fungicide_product;seed_treatment",
		response_vars = "yield;pest_incidence;disease_severity",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "2023-whitefly-virus.csv"]
	f2 <- ff[basename(ff) == "2023-root-yield.csv"]
	f3 <- ff[basename(ff) == "2024-whitefly-virus.csv"]
	f4 <- ff[basename(ff) == "2024-root-yield.csv"]

	r1 <- read.csv(f1)
	r2 <- read.csv(f2)
	r3 <- read.csv(f3)
	r4 <- read.csv(f4)

	y <- rbind(data.frame(year = "2023", r2), data.frame(year = "2024", r4))
	# the headers of Block and Treatment are swapped in the 2024 file
	w <- rbind(
		data.frame(year = "2023", block = r1$Block, trt = r1$Treatment, r1[c("Month", "Rep", "Whitefly_number", "Nymph_number", "CMD_severity", "CBSD_severity")]),
		data.frame(year = "2024", block = r3$Treatment, trt = r3$Block, r3[c("Month", "Rep", "Whitefly_number", "Nymph_number", "CMD_severity", "CBSD_severity")])
	)

	trt <- c("control" = "control", "topneem" = "TopNeem Ultra", "topneem ultra" = "TopNeem Ultra",
		"ethaneem" = "Ethanol Neem", "ethanolneem" = "Ethanol Neem", "ethanol neem" = "Ethanol Neem", "ethanol-neem" = "Ethanol Neem",
		"mandiplus" = "Mandiplus", "mandiplus+ethanol-neem" = "Mandiplus + Ethanol Neem",
		"mandiplus & ethanol neem" = "Mandiplus + Ethanol Neem")
	ytrt <- trt[tolower(trimws(y$Treatment))]
	wtrt <- trt[tolower(trimws(w$trt))]

	d <- aggregate(y[c("Root_weight", "Root_numbers")],
		data.frame(year = y$year, block_id = as.character(y$Block), treatment = ytrt), mean)
	names(d)[4:5] <- c("weight", "roots")

	# assumed spacing of 1 x 1 m, see issues
	d$plant_density <- 10000
	# from g per plant to kg/ha
	d$yield <- d$weight * d$plant_density / 1000
	d$storage_density <- d$roots * d$plant_density
	d$weight <- d$roots <- NULL

	neem <- grepl("Neem", d$treatment)
	mandi <- grepl("Mandiplus", d$treatment)
	d$insecticide_used <- neem | mandi
	d$insecticide_product <- "none"
	d$insecticide_product[neem] <- "margosa oil"
	d$insecticide_product[mandi] <- "thiamethoxam"
	d$insecticide_product[neem & mandi] <- "thiamethoxam;margosa oil"
	d$fungicide_used <- mandi
	d$fungicide_product <- ifelse(mandi, "mefenoxam;fludioxonil", "none")
	d$seed_treatment <- ifelse(mandi, "cuttings dipped in thiamethoxam, mefenoxam and fludioxonil", "none")

	d$record_id <- 1:nrow(d)
	d$trial_id <- d$year
	d$plot_id <- paste(d$year, d$treatment, d$block_id, sep = "_")
	d$rep <- as.integer(d$block_id)
	d$harvest_date <- d$year
	d$year <- NULL

	d$crop <- "cassava"
	d$yield_part <- "roots"
	d$yield_isfresh <- TRUE
	d$country <- "Tanzania"
	d$location <- "Dar es Salaam"
	d$latitude <- -6.7924
	d$longitude <- 39.2083
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 20000
	d$geo_source <- "Dar es Salaam (coverage in the data dictionary)"
	d$on_farm <- NA
	d$is_survey <- FALSE
	d$stress <- "pests;disease"

	base <- data.frame(
		record_id = d$record_id[match(paste(w$year, wtrt, w$block, sep = "_"), d$plot_id)],
		plant_number = as.integer(w$Rep),
		DAP = 30L * as.integer(sub("MAP", "", trimws(w$Month)))
	)

	dd <- carobiner::bindr(
		data.frame(base, pest_species = "Bemisia tabaci", pest_stage = "adult", pest_incidence = w$Whitefly_number),
		data.frame(base, pest_species = "Bemisia tabaci", pest_stage = "nymph", pest_incidence = w$Nymph_number),
		data.frame(base, disease = "cassava mosaic", disease_severity = as.character(w$CMD_severity), severity_scale = "1-5"),
		data.frame(base, disease = "cassava brown streak", disease_severity = as.character(w$CBSD_severity), severity_scale = "1-5")
	)

	carobiner::write_files(path, meta, d, long = dd, issues = issues, notes = notes)
}
