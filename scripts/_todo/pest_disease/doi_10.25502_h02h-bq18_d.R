# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# pest_control: product used against fall armyworm ("none" for the controls and the varieties)
# plant_number: number of the sampled plant within the plot (1-8 destructive, 9-30 non-destructive)
# sampling_method: "destructive" (plant cut open) or "non-destructive"
# pest_stage: life stage of the pest ("egg mass", "larva", "pupa")

## NEW VALUES
# pest_species: cricket
# insect_species: Charops; Cotesia icipe; other parasitoids; predatory wasps; earwigs; ants; predatory beetles

carob_script <- function(path) {

"
Efficacy and cost-effectiveness of different technologies against Spodoptera frugiperda (Lepidoptera: Noctuidae) in the Tropical humid forest of Cameroon

Assess the field biophysical efficacy of different products against FAW and determine the cost-effectiveness of different technologies;
"

issues <- "
	The fertilizer rates are not in the dataset, nor if fertilizer was used with the six pest control products.
	The rates of the local products (detergent, leaves, soil, wood ash) are not in the dataset.
	The severity scales are not described; the values are 0 to 100 and appear to be a percentage of damaged leaves.
	For the variety treatments in Mbalmayo most plant numbers occur twice per date; there may be two plots per block.
"

notes <- "
	Missing: yield, yield_moisture, irrigated, harvest_date, N_fertilizer, P_fertilizer, K_fertilizer
	There is one record per plot; the observations of about 30 plants per plot on four dates are in the long table.
	plot_id can be used to merge with doi:10.25502/zsnk-kk83/d, which has the yield of the same plots.
	Planting dates, spacing, herbicide, insecticide rate and coordinates are from doi:10.1093/jee/toae102 (same fields).
	Planting took two days per district; planting_date is the first day.
	Observations in Ndjie on 30 Oct 2020 labelled 8 WAP were given the date of the others of 8 WAP (13 Nov).
	Egg masses, pupae, crickets and natural enemies are only in the long table if the count is not zero.
	Not processed: Coccygidium_luteum (always 0).
"

	uri <- "doi:10.25502/h02h-bq18/d"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "Coordinating elucidation of science and effectiveness of Local Innovations for Managing Fall armyworm in Africa",
		design = "4 blocks; 6 pest control products, 2 controls, and 2 varieties with and without fertilizer, at 4 sites in 2 seasons",
		data_type = "on-farm experiment",
		related_to = "yield:doi_10.25502_zsnk-kk83_d",
		treatment_vars = "treatment;variety;pest_control;fertilizer_used",
		response_vars = "pest_incidence;pest_severity;insect_abundance",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "local_innovation_data.csv"]
	r <- read.csv(f, fileEncoding="latin1")
	# the file has 29,018 empty rows at the end
	r <- r[!is.na(r$ID) & trimws(r$Treatment) != "", ]

	# names of the treatments, the same in doi:10.25502/h02h-bq18/d and doi:10.25502/zsnk-kk83/d
	trt <- c(
		"Control with fertilizer" = "control, fertilized",
		"Control without fertilizer" = "control, unfertilized",
		"Detergent-OMO" = "detergent (OMO)",
		"Insecticide-GREMEC" = "insecticide (GREMEC)",
		"Leaf of T. diversifolia" = "Tithonia diversifolia leaves",
		"Leaf of T. neriifolia" = "Thevetia neriifolia leaves",
		"Soil-treatment" = "soil",
		"Wood ash-treatment" = "wood ash",
		"ACRO6TZCOMP4-C4F2-fertilized" = "ACRO6TZCOMP4-C4F2, fertilized",
		"ACRO6TZCOMP4-C4F2-unfertilized" = "ACRO6TZCOMP4-C4F2, unfertilized",
		"Local white-fertilized" = "local white, fertilized",
		"Local white-unfertilized" = "local white, unfertilized"
	)
	treatment <- trt[trimws(r$Treatment)]
	year <- as.character(r$Year)
	# from doi:10.1093/jee/toae102
	planting <- c("Batchenga 2020" = "2020-09-08", "Mbalmayo 2020" = "2020-09-14",
		"Batchenga 2021" = "2021-03-18", "Mbalmayo 2021" = "2021-03-23")
	planting_date <- planting[paste(trimws(r$Loc), year)]

	# the dates are either like "21/10/2020" or like "13-Oct-20"
	mdate <- trimws(r$Sampling_date)
	for (m in unique(gsub("[^A-Za-z]", "", mdate))) {
		if (m != "") mdate <- gsub(paste0("-", m, "-"), paste0("/", match(m, month.abb), "/20"), mdate)
	}
	date <- as.character(as.Date(mdate, "%d/%m/%Y"))
	week <- gsub("[A-Z]", "", trimws(r$WAP))
	date[trimws(r$Field) == "Ndjie" & date == "2020-10-30" & week == "8"] <- "2020-11-13"

	plot_id <- paste(trimws(r$Field), year, treatment, r$Block, sep = "_")

	d <- unique(data.frame(
		plot_id = plot_id,
		site = trimws(r$Field),
		planting_date = planting_date,
		season = ifelse(r$Cropping_season == 1, "first", "second"),
		treatment = treatment,
		block_id = as.character(r$Block),
		rep = r$Block
	))
	d$record_id <- 1:nrow(d)
	d$trial_id <- paste(d$site, substr(d$planting_date, 1, 4), sep = "_")
	d$crop <- "maize"
	d$yield_part <- "grain"

	d$variety <- "CMS 8704"
	d$variety[grepl("ACRO6", d$treatment)] <- "ACRO6TZCOMP4-C4F2"
	d$variety[grepl("local white", d$treatment)] <- "local white"
	d$fertilizer_used <- NA
	d$fertilizer_used[grepl(", fertilized", d$treatment)] <- TRUE
	d$fertilizer_used[grepl(", unfertilized", d$treatment)] <- FALSE

	gremec <- d$treatment == "insecticide (GREMEC)"
	d$pest_control <- ifelse(grepl("fertilized", d$treatment), "none", d$treatment)
	d$insecticide_used <- gremec
	d$insecticide_product <- ifelse(gremec, "emamectin benzoate", "none")
	d$insecticide_times <- ifelse(gremec, 2L, 0L)
	# 300 g/ha of a product with 5% emamectin benzoate, twice
	d$insecticide_amount <- ifelse(gremec, 2 * 0.3 * 0.05, 0)
	d$herbicide_used <- TRUE
	d$herbicide_product <- "glyphosate"
	d$row_spacing <- 50
	d$plant_spacing <- 50
	d$plant_density <- 40000

	geo <- data.frame(
		site = c("Avebe", "Memiam", "Okongolo", "Ndjie"),
		location = c("Mbalmayo", "Mbalmayo", "Batchenga", "Batchenga"),
		adm2 = c("Nyong-et-So'o", "Nyong-et-So'o", "Lekié", "Lekié"),
		latitude = c(3.36471, 3.47010, 4.25423, 4.34797),
		longitude = c(11.50853, 11.58514, 11.65100, 11.68201),
		elevation = c(673, 657, 510, 490)
	)
	i <- match(d$site, geo$site)
	d <- cbind(d, geo[i, -1])
	d$country <- "Cameroon"
	d$adm1 <- "Centre"
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 500
	d$geo_source <- "doi:10.1093/jee/toae102"
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$stress <- "pests"

	base <- data.frame(
		record_id = d$record_id[match(plot_id, d$plot_id)],
		date = date,
		DAP = as.integer(as.Date(date) - as.Date(planting_date)),
		growth_stage = tolower(trimws(r$Crop_Stage)),
		sampling_method = tolower(trimws(r$method)),
		plant_number = r$Plant
	)

	# severity is for the plant, not for a life stage; it is on the rows with the number of larvae
	main <- carobiner::bindr(
		data.frame(base, pest_species = "Spodoptera frugiperda", pest_stage = "larva",
			pest_incidence = r$FAWLar, pest_severity = as.character(r$FAWSev), severity_scale = "0-100"),
		data.frame(base, pest_species = "stem borer", pest_stage = "larva",
			pest_incidence = r$SBLar, pest_severity = as.character(r$SBSev), severity_scale = "0-100"),
		data.frame(base, pest_species = "leaf folder", pest_stage = "larva",
			pest_incidence = r$NbLeafFolder, pest_severity = as.character(r$LeafFolderSev), severity_scale = "0-100")
	)

	pests <- carobiner::bindr(
		data.frame(base, pest_species = "Spodoptera frugiperda", pest_stage = "egg mass", pest_incidence = r$NbEggmassFAW),
		data.frame(base, pest_species = "Spodoptera frugiperda", pest_stage = "pupa", pest_incidence = r$FAWPup),
		data.frame(base, pest_species = "stem borer", pest_stage = "egg mass", pest_incidence = r$NBEggmassSB),
		data.frame(base, pest_species = "stem borer", pest_stage = "pupa", pest_incidence = r$SBPup),
		data.frame(base, pest_species = "cricket", pest_incidence = r$Cricket)
	)
	pests <- pests[which(pests$pest_incidence > 0), ]

	enemies <- carobiner::bindr(
		data.frame(base, insect_species = "Charops", insect_abundance = r$Charops_sp),
		data.frame(base, insect_species = "Cotesia icipe", insect_abundance = r$Cotesia_icipe),
		data.frame(base, insect_species = "other parasitoids", insect_abundance = r$Other_Parasitoids),
		data.frame(base, insect_species = "predatory wasps", insect_abundance = r$Predatory_wasps),
		data.frame(base, insect_species = "earwigs", insect_abundance = r$Ear_wigs),
		data.frame(base, insect_species = "ants", insect_abundance = r$Ants),
		data.frame(base, insect_species = "predatory beetles", insect_abundance = r$Predatory_beetle)
	)
	enemies <- enemies[which(enemies$insect_abundance > 0), ]
	enemies$insect_abundance <- as.character(enemies$insect_abundance)

	dd <- carobiner::bindr(main, pests, enemies)

	carobiner::write_files(path, meta, d, long=dd, issues = issues, notes = notes)
}
