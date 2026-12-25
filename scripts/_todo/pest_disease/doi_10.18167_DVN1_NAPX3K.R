# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plant_number: number of the sampled plant within the plot and date
# row_number: number of the sampled 10 m row for the seedling stand count
# larva_present: logical; a fall armyworm larva was found on the plant
# damage_present: logical; fall armyworm foliar damage was seen on the plant
# larval_instar: developmental stage (instar) of the fall armyworm larva found

carob_script <- function(path) {

"
Maize seed treatment for fall armyworm control

Data on field and semi-field trials of maize seed treament for the control of fall armyworm
"

issues <- "
	No coordinates. Only the country is given, by the data and by the publication, which is paywalled.
	on_farm is not stated. The two fields are named D7C7D and JAUNE 3, which suggests a farm or a station.
	The plot size is not given. 'Surface parcelle 1ha' in Meta_data is the size of the field, not of a plot.
	In trial 2 the stand count was repeated two or three times per block, row and treatment on one date.
"

notes <- "
	Missing: latitude, longitude, geo_from_source, on_farm, plot_area, variety, yield, yield_part, yield_moisture, harvest_date, N_fertilizer, P_fertilizer, K_fertilizer
	Two field trials in Senegal (sown 2020-11-10 and 2022-01-14): maize seed treated with cyantraniliprole
	(Fortenza) against fall armyworm, in four blocks with a treated and an untreated plot each (Seye et al. 2023).
	The field name (Parcelle) is part of trial_id and plot_id; the place it stands for is not known.
	In long there are 960 plant records with a Davis 1-9 foliar damage score, larva presence and larval instar,
	and 120 stand counts of a 10 m row (Nombre_plant_ha = plants per 10 m row / (10 m x 0.75 m row spacing)).
	order is the number of weeks between the emergence date and the observation date. It agrees with Semaine_obs
	on the damage sheet; Semaine_al on the seedling sheet calls 2020-12-21 week 4 in one plot and week 5 in another.
	Over weeks 1-3 of trial 1 the treatment reduced plants with damage by 76% and plants scored 4 or more by 87%,
	which matches the 77% and 86% of the publication.
	Not processed: Data cage Seye.xlsx. Those are the semi-field experiments: egg batches laid in a large cage
	and larval survival and damage in a tunnel, on artificially infested plants 1, 3 and 5 weeks after emergence.
	Not processed: %plant_attaque (Pres_degat as 0 or 100) and Nb_plant_obs (always 1).
"

	uri <- "doi:10.18167/DVN1/NAPX3K"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIRAD",
		publication = "doi:10.1111/jen.13114",
		project = NA,
		design = "RCBD; 4 blocks x 2 seed treatments",
		data_type = "experiment",
		treatment_vars = "seed_treatment",
		response_vars = "pest_severity;plant_density",
		carob_contributor = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 85
	)

	f <- ff[basename(ff) == "Data Field Seye.xlsx"]
	# foliar damage score of 25 (trial 1) or 20 (trial 2) plants per plot and week
	r1 <- carobiner::read.excel(f, sheet="Data_damage")
	# plants counted in a 10 m row; the first four rows of the sheet hold the method
	r2 <- carobiner::read.excel(f, sheet="Data_seedling", skip=4)

	# 2 trials x 4 blocks x 2 seed treatments
	plots <- unique(r1[, c("Num_essai", "Bloc", "Parcelle", "Trait_au_fortenza", "Date_semis", "Date_lev")])
	plots <- plots[order(plots$Num_essai, plots$Bloc, plots$Trait_au_fortenza), ]
	treated <- trimws(plots$Trait_au_fortenza) == "Traite au Cyantranilipole"

	d <- data.frame(
		record_id = seq_len(nrow(plots)),
		trial_id = paste0(trimws(plots$Parcelle), "_", substr(plots$Date_semis, 1, 4)),
		plot_id = paste0(trimws(plots$Parcelle), "_B", as.integer(plots$Bloc), "_", ifelse(treated, "T", "NT")),
		country = "Senegal",
		crop = "maize",
		treatment = ifelse(treated, "cyantraniliprole seed treatment", "untreated"),
		seed_treatment = ifelse(treated, "cyantraniliprole", "none"),
		insecticide_used = treated,
		insecticide_product = ifelse(treated, "cyantraniliprole", "none"),
		rep = as.integer(plots$Bloc),
		planting_date = as.character(as.Date(plots$Date_semis)),
		emergence_date = as.character(as.Date(plots$Date_lev)),
		row_spacing = 75,
		plant_spacing = 24,
		irrigated = TRUE,
		irrigation_method = "drip",
		stress = "pests",
		pest_species = "Spodoptera frugiperda",
		on_farm = NA,
		is_survey = FALSE,
		intercropped = FALSE
	)

	plot_key <- paste(plots$Num_essai, plots$Bloc, trimws(plots$Trait_au_fortenza), sep="|")
	k1 <- match(paste(r1$Num_essai, r1$Bloc, trimws(r1$Trait_au_fortenza), sep="|"), plot_key)
	k2 <- match(paste(r2$Num_essai, r2$Bloc, trimws(r2$Trait_au_fortenza), sep="|"), plot_key)
	stopifnot(!any(is.na(c(k1, k2))))

	l1 <- data.frame(
		record_id = d$record_id[k1],
		trial_id = d$trial_id[k1],
		date = as.character(as.Date(r1$Date_obs)),
		order = as.integer(round(as.numeric(as.Date(r1$Date_obs) - as.Date(r1$Date_lev)) / 7)),
		plant_number = as.integer(r1$Num_plant),
		pest_severity = as.character(as.integer(r1$Devis)),
		severity_scale = "1-9",
		larva_present = r1$Presence_larv == 1,
		damage_present = r1$Pres_degat == 1,
		larval_instar = as.integer(r1$Stade_larv)
	)

	l2 <- data.frame(
		record_id = d$record_id[k2],
		trial_id = d$trial_id[k2],
		date = as.character(as.Date(r2$Date_obs)),
		order = as.integer(round(as.numeric(as.Date(r2$Date_obs) - as.Date(r2$Date_lev)) / 7)),
		row_number = as.integer(r2$Num_ligne),
		plant_density = as.numeric(r2$Nombre_plant_ha)
	)

	long <- carobiner::bindr(l1, l2)

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
