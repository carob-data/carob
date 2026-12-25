# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# fruits_sampled: number of fruits in the incubated sample
# fruit_weight: mean weight of the sampled fruits (g/fruit)
# pest_stage: life stage of the pest ("adult", "unhatched", "empty pupa")
# pest_sex: sex of the counted insects ("male" or "female")

## NEW VALUES
# pest_species: fruit fly
# insect_species: Fopius (parasitoid of fruit flies)

carob_script <- function(path) {

"
Effect of neem seed oil incidence on fruit fly incidence and abondance on cucumber and squash

Preliminary testing of plant extracts as insecticides in organic cultivation
"

issues <- "
	There is no yield; the weight and number of fruits are those of the incubated samples.
	The concentration and timing of the neem seed oil sprays are not in the dataset.
	The exact location is not given; the coordinates of the IITA station at Nkolbisson are used.
"

notes <- "
	Missing: yield, yield_moisture, irrigated, N_fertilizer, P_fertilizer, K_fertilizer, planting_date, harvest_date
	There is one record per plot; the insects that emerged from fruits sampled on 7 dates are in the long table.
	plot_id can be used to merge with doi:10.25502/amgf-wv22/d, the harvests of the same plots.
	The 42 rows without sampled fruits are left out.
	Not processed: Pupe (number of pupae), as it is the sum of the other insect counts.
	Not processed: Inccubation (number of the date), Sieving and Replication (always 1).
"

	uri <- "doi:10.25502/y7q6-rn92/d"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major = NA, minor = NA,
		data_organization = "IITA",
		publication = NA,
		project = "Enhancing horticultural productivity, incomes and livelihoods through integrated management of aphid pests on vegetables in sub-Saharan Africa",
		design = "4 blocks; neem seed oil or untreated, on cucumber and squash; samples of fruits incubated for fruit flies",
		data_type = "experiment",
		related_to = "yield:doi_10.25502_amgf-wv22_d",
		treatment_vars = "crop;insecticide_product",
		response_vars = "pest_incidence;insect_abundance",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "fruit-fly-incidnce-n-abundanc-on-cucmber-n-squash.csv"]
	r <- read.csv(f, fileEncoding = "latin1")

	crop <- c("Concombre" = "cucumber", "Courgette" = "squash")[trimws(r$Fruit)]
	treatment <- ifelse(grepl("^non", trimws(r$Traitement)), "control", "neem seed oil")
	plot_id <- paste(crop, treatment, r$Block, sep = "_")

	d <- unique(data.frame(
		plot_id = plot_id,
		crop = crop,
		treatment = treatment,
		insecticide_used = treatment != "control",
		insecticide_product = ifelse(treatment == "control", "none", "margosa oil"),
		block_id = as.character(r$Block),
		rep = r$Block
	))
	d$record_id <- 1:nrow(d)

	d$trial_id <- "1"
	d$country <- "Cameroon"
	d$adm1 <- "Centre"
	d$location <- "Nkolbisson"
	d$latitude <- 3.86318
	d$longitude <- 11.46177
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 5000
	d$geo_source <- "IITA station at Nkolbisson"
	d$yield_part <- "fruit"
	d$on_farm <- NA
	d$is_survey <- FALSE
	d$stress <- "pests"

	base <- data.frame(
		record_id = d$record_id[match(plot_id, d$plot_id)],
		# all dates are in July 2016
		date = paste0("2016-07-", substr(r$Date, 1, 2)),
		fruits_sampled = r$Nbre_des_fruits,
		fruit_weight = r$Weight_g / r$Nbre_des_fruits
	)

	dd <- carobiner::bindr(
		data.frame(base, pest_species = "Bactrocera", pest_stage = "adult", pest_sex = "male", pest_incidence = r$BD_male),
		data.frame(base, pest_species = "Bactrocera", pest_stage = "adult", pest_sex = "female", pest_incidence = r$BD_female),
		data.frame(base, pest_species = "Bactrocera", pest_stage = "unhatched", pest_incidence = r$UN_BD),
		data.frame(base, pest_species = "Dacus", pest_stage = "adult", pest_sex = "male", pest_incidence = r$DS_male),
		data.frame(base, pest_species = "Dacus", pest_stage = "adult", pest_sex = "female", pest_incidence = r$DS_female),
		data.frame(base, pest_species = "Dacus", pest_stage = "unhatched", pest_incidence = r$UN_DS),
		data.frame(base, pest_species = "fruit fly", pest_stage = "empty pupa", pest_incidence = r$Empty),
		data.frame(base, insect_species = "Fopius", insect_abundance = as.character(r$Fo_male + r$Fo_female + r$UN_Fo))
	)
	dd <- dd[!is.na(dd$fruits_sampled), ]

	carobiner::write_files(path, meta, d, long = dd, issues = issues, notes = notes)
}
