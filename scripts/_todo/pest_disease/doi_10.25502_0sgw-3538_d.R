# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plant_number: number of the observed plant within the plot
# petioles_infested: number of petioles of the plant with the pest (aphids)
# petioles_exudate: number of petioles of the plant with exudate
# fruit_class: class of the sampled fruits (1 or 2; not described)
# fruits_sampled: number of fruits in the incubated sample
# fruit_infestation: percentage of the sampled fruits that were infested by fruit flies
# pest_sex: sex of the counted insects ("male" or "female")
# pest_stage: life stage of the pest ("adult" or "pupa")

## NEW VALUES
# pest_species: fruit fly

carob_script <- function(path) {

"
GF-120 and Control of Cucurbit crops in Benin

Fruit flies belong to family Tephritidae are the most destructive pests of horticultural crops in Benin, West Africa. Given their economic losses in zucchini and watermelon crops, the protein bait GF-120 was evaluated for its effectiveness to control cucurbits-infesting fruit flies The protein bait was applied to clusters of sorghum and castor bean planted in four corners alternately as a border crops. For over 2 years – 2008 to 2009, we conducted on-station trials at IITA-Benin to identify 1) the most attractive roosting hosts to fruit flies among 12 tested, and 2) evaluate the effectiveness of GF-120 bait spray on the selected roosting hosts. The benefit obtained in applying GF-120 to protect zucchini and watermelon plants was assessed. The experimental design consisted of a 'Complete Random Block Design' with two treatments – untreated and GF-120 treated plots, replicated three times. The results revealed that the castor bean and sorghum were identified as the best roosting hosts naturally attractive to fruit flies. The protein bait GF-120 was therefore applied to the underside of young leaves of castor bean and sorghum every Monday morning from 7am to 9am during the test period. The GF-120-treated castor bean, attracted more fruit flies than GF-120-treated sorghum. Infestation rates on the zucchini and watermelon were significantly lower (29% and 20%) on GF-120-treated plots than on untreated plots (73% and 77%) respectively. The use of GF-120 in integrated fruit flies management is therefore benefic and advantageous for the vegetable growers.
"

issues <- "
	The exact location is not given; the coordinates of the IITA station in Benin are used.
	The unit of the fruit weight and the classes of the fruits are not described.
"

notes <- "
	Missing: yield, yield_moisture, N_fertilizer, P_fertilizer, K_fertilizer, irrigated, planting_date, harvest_date
	There is one record per crop, treatment and block; the repeated observations are in the long table.
	Sorghum and castor bean are border crops on which fruit flies rest; adult flies were counted on two plants each.
	Zucchini and watermelon fruits (10 per sample) were incubated; the counts are of the flies that emerged.
	The 40 rows of the incubation data without any observation were left out.
	The bait (GF-120, spinosad) was applied every week to the castor bean and sorghum, not to the vegetables.
	Not processed: Rain, Weather and Wind, which are almost the same for all observations.
	Not processed: FW (fruit weight), as there is no unit and no harvested area.
"

	uri <- "doi:10.25502/0sgw-3538/d"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "Identification of roosting hosts and their integration into bait applications for the management of cucurbit flies in Benin, West Africa",
		design = "RCBD; 3 blocks; with and without GF-120 bait on border plants (sorghum and castor bean) around zucchini and watermelon",
		data_type = "on-station experiment",
		treatment_vars = "insecticide_product;crop",
		response_vars = "pest_incidence;fruit_infestation",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "ff-counts-on-resting-plants.csv"]
	f2 <- ff[basename(ff) == "fruits-incubation-data.csv"]
	r1 <- read.csv(f1)
	r2 <- read.csv(f2)
	r2 <- r2[!is.na(r2$NFS), ]

	r <- carobiner::bindr(r1, r2)
	crop <- c("ricinus" = "castor bean", "sorghum" = "sorghum", "zucchini" = "zucchini", "watermelon" = "watermelon")[tolower(trimws(r$RHP))]
	treatment <- ifelse(trimws(r$Treatment) == "GF-120", "GF-120", "control")
	plot_id <- paste(crop, treatment, trimws(r$Block), sep = "_")

	d <- unique(data.frame(
		plot_id = plot_id,
		crop = crop,
		treatment = treatment,
		insecticide_used = treatment == "GF-120",
		insecticide_product = ifelse(treatment == "GF-120", "spinosad", "none"),
		block_id = trimws(r$Block),
		rep = match(trimws(r$Block), LETTERS)
	))
	d$record_id <- 1:nrow(d)
	d$yield_part <- ifelse(d$crop %in% c("zucchini", "watermelon"), "fruit", "none")

	d$trial_id <- "1"
	d$country <- "Benin"
	d$location <- "IITA-Benin"
	d$latitude <- 6.421
	d$longitude <- 2.328
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 2000
	d$geo_source <- "IITA station in Benin (Abomey-Calavi)"
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$stress <- "pests"

	base <- data.frame(
		record_id = d$record_id[match(plot_id, d$plot_id)],
		date = as.character(as.Date(r$Date, "%d/%m/%Y")),
		plant_number = r$plant.number,
		growth_stage = tolower(trimws(r$PlantStage)),
		fruit_class = r$FC,
		fruits_sampled = r$NFS,
		fruit_infestation = 100 * r$NFI / r$NFS
	)

	flies <- c("D_cilia" = "Dacus ciliatus", "D_verte" = "Dacus vertebratus", "D_bivit" = "Dacus bivittatus",
		"D_punct" = "Dacus punctatifrons", "Z_cucur" = "Zeugodacus cucurbitae")
	dd <- vector("list", length(flies))
	for (i in 1:length(flies)) {
		dd[[i]] <- rbind(
			data.frame(base, pest_species = flies[[i]], pest_stage = "adult", pest_sex = "male", pest_incidence = r[[paste0(names(flies)[i], "M")]]),
			data.frame(base, pest_species = flies[[i]], pest_stage = "adult", pest_sex = "female", pest_incidence = r[[paste0(names(flies)[i], "F")]])
		)
	}
	dd <- do.call(rbind, dd)

	pupae <- data.frame(base, pest_species = "fruit fly", pest_stage = "pupa", pest_incidence = r$TP)
	aphids <- data.frame(base, pest_species = "aphid", petioles_infested = r$Nbpetiolew_Aph, petioles_exudate = r$Nbpetiolew_Ex)
	dd <- carobiner::bindr(
		dd[!is.na(dd$pest_incidence), ],
		pupae[!is.na(pupae$pest_incidence), ],
		aphids[!is.na(aphids$petioles_infested), ]
	)

	carobiner::write_files(path, meta, d, long=dd, issues = issues, notes = notes)
}
