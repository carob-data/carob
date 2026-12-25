# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Phenotypic data of the CNA6 population from cycle 3 to cycle 7

The CNA6 population, evaluated over five cycles (3 to 7) of selection, including 20 field trials, was used to assess the realized genetic gain. The experimental data used in this study was generated in multisite trials conducted on S0:2 families from five cycles of recurrent selection in the CNA6 population. The following traits were analyzed: grain yield (YLD, kg‧ha−1), days to flowering (FLW, days) and plant height (PHT, cm).
"

issues <- "
	Three plot numbers were used for two check varieties (A09ERF009: 103 and 208; A09ERF007: 110); both records are kept.
	The moisture content of the grain yield is not reported.
"

notes <- "
	There is one record for each plot in 20 trials. Trial codes, sites, designs and plot size are explained in the paper.
	Only the first year of the season (e.g. 2000 for 2000/01) is reported; used as planting_date.
	Two impossible plant heights (2 and 17 cm) were set to NA; all others are at least 65 cm.
	The checks are identified in variety_traits; all other entries are S0:2 families of the CNA6 population.
	The sites have no coordinates in the source. Those used are within the municipality (checked with GADM 4.1).
	The paper reports that fertilizer was applied, but not how much.
	MISSING: yield_moisture, harvest_date, N_fertilizer, P_fertilizer, K_fertilizer
"

	uri <- "doi:10.18167/DVN1/O9TJEO"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIRAD;Embrapa",
		publication = "doi:10.1038/s41437-023-00636-3",
		project = NA,
		design = "cycles 3 to 6: augmented blocks; cycle 7: alpha lattice, two replicates",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;flowering_days;plant_height",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_completion = 100
	)

	f <- ff[basename(ff) == "CNA6_phenotypic_data.csv"]
	r <- read.csv(f)

	d <- data.frame(
		trial_id = r$study,
		plot_id = paste(r$study, r$plot, sep="_"),
		block_id = as.character(r$bloc),
		rep = r$rep,
		loc_code = r$location,
		planting_date = as.character(r$year),
		selection_cycle = as.character(r$cycle),
		variety_code = r$gid,
		yield = as.numeric(r$yld),
		flowering_days = as.numeric(r$flw),
		plant_height = r$pht
	)

	# plot numbers that were used twice
	i <- duplicated(d$plot_id)
	d$plot_id[i] <- paste0(d$plot_id[i], "b")

	# 2 and 17 cm are not possible
	d$plant_height[d$plant_height < 20] <- NA

	# check varieties
	checks <- data.frame(
		variety_code = c("BRS_Primavera", "Carajas", "Guarani", "CNA_8097", "BRS_Bonanca", "BRSMG_Curinga", "BRS_Sertaneja", "BRS_Esmeralda"),
		variety = c("BRS Primavera", "Carajás", "Guarani", "CNA 8097", "BRS Bonança", "BRSMG Curinga", "BRS Sertaneja", "BRS Esmeralda")
	)
	d <- merge(d, checks, by="variety_code", all.x=TRUE)
	i <- is.na(d$variety)
	d$variety[i] <- d$variety_code[i]
	d$variety_type <- ifelse(i, "S0:2 family", "cultivar")
	d$variety_traits <- ifelse(i, NA, "check")
	d$variety_population <- ifelse(i, "CNA6", NA)
	d$treatment <- d$variety

	# sites are named in Table 1 of the paper; coordinates are not given
	geo <- data.frame(
		loc_code = c("GOI", "LAV", "PAR", "POR", "PRI", "SAG", "SIN", "TER", "VIL"),
		location = c("Goianira", "Lavras", "Paragominas", "Porangatu", "Primavera do Leste", "Santo Antônio de Goiás", "Sinop", "Teresina", "Vilhena"),
		adm1 = c("Goiás", "Minas Gerais", "Pará", "Goiás", "Mato Grosso", "Goiás", "Mato Grosso", "Piauí", "Rondônia"),
		latitude = c(-16.496, -21.245, -2.996, -13.441, -15.556, -16.484, -11.864, -5.089, -12.741),
		longitude = c(-49.427, -45.000, -47.353, -49.149, -54.296, -49.309, -55.505, -42.802, -60.146)
	)
	geo$adm2 <- geo$location
	d <- merge(d, geo, by="loc_code", all.x=TRUE)
	d$loc_code <- NULL
	d$country <- "Brazil"
	d$geo_from_source <- FALSE
	d$geo_source <- "LLM memory"
	d$geo_uncertainty <- 10000

	d$crop <- "rice"
	d$yield_part <- "grain"
	# harvested grain, not oven-dried
	d$yield_isfresh <- TRUE

	# paper: four rows of 5 m, 0.3 m apart, 60 seeds per m of row
	d$plot_length <- 5
	d$plot_width <- 1.2
	d$plot_area <- 6
	d$row_spacing <- 30
	d$seed_density <- 60 / 0.3 * 10000

	# paper: rainfed, wet season, fertilized; herbicides and insecticide, but no fungicides
	d$irrigated <- FALSE
	d$fertilizer_used <- TRUE
	d$herbicide_used <- TRUE
	d$insecticide_used <- TRUE
	d$fungicide_used <- FALSE

	d$on_farm <- FALSE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
