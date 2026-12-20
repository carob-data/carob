# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Phenotypic data of the CNA6 population from cycle 3 to cycle 7

The CNA6 population, evaluated over five cycles (3 to 7) of selection, including 20 field trials, was used to assess the realized genetic gain. The experimental data used in this study was generated in multisite trials conducted on S0:2 families from five cycles of recurrent selection in the CNA6 population. The following traits were analyzed: grain yield (YLD, kg‧ha−1), days to flowering (FLW, days) and plant height (PHT, cm).
"

	issues <- "
	Exact planting/harvest days and fertilizer rates not in the file.
	Plant height includes a 2 cm value (kept as reported).
	Some yield values are NA (kept). irrigated=FALSE from upland-rice context; confirm with paper.
	"

	notes <- "
	One row per plot in CNA6_phenotypic_data.csv. Yield already kg/ha (YLD).
	Crop is upland rice (dataset alternative title, keyword, Oryza sativa).
	Locations decoded from Pereira de Castro et al. (2023). Year stored as planting_date YYYY.
	Design codes BAF and LAT are not defined in the deposit; design left NA.
	Not processed: design column (BAF, LAT) — meanings not given in the deposit.
	"

	uri <- "doi:10.18167/DVN1/O9TJEO"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIRAD; Embrapa",
		publication = "doi:10.1038/s41437-023-00636-3",
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;flowering_days;plant_height",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 85,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "CNA6_phenotypic_data.csv"]
	r <- read.csv(f)

	# Trial locations from Pereira de Castro et al. (2023) doi:10.1038/s41437-023-00636-3
	geo <- data.frame(
		loc_code = c("GOI", "LAV", "PAR", "POR", "PRI", "SAG", "SIN", "TER", "VIL"),
		location = c("Goianira", "Lavras", "Paragominas", "Porangatu", "Primavera do Leste",
			"Santo Antônio de Goiás", "Sinop", "Teresina", "Vilhena"),
		adm1 = c("Goiás", "Minas Gerais", "Pará", "Goiás", "Mato Grosso",
			"Goiás", "Mato Grosso", "Piauí", "Rondônia"),
		latitude = c(-16.496, -21.245, -2.996, -13.441, -15.556, -16.484, -11.864, -5.089, -12.741),
		longitude = c(-49.427, -45.000, -47.353, -49.149, -54.296, -49.309, -55.505, -42.802, -60.146),
		geo_uncertainty = 5000,
		geo_source = "Pereira de Castro et al. 2023 (site centroids)"
	)
	ig <- match(r$location, geo$loc_code)

	d <- data.frame(
		trial_id = r$study,
		crop = "rice",
		variety = as.character(r$gid),
		treatment = as.character(r$gid),
		variety_population = "CNA6",
		variety_type = "S0:2 family",
		selection_cycle = as.character(r$cycle),
		country = "Brazil",
		adm1 = geo$adm1[ig],
		location = geo$location[ig],
		latitude = geo$latitude[ig],
		longitude = geo$longitude[ig],
		geo_uncertainty = geo$geo_uncertainty[ig],
		geo_source = geo$geo_source[ig],
		planting_date = as.character(r$year),
		rep = as.integer(r$rep),
		block_id = as.character(r$bloc),
		plot_id = as.character(r$plot),
		flowering_days = as.numeric(r$flw),
		plant_height = as.numeric(r$pht),
		yield = as.numeric(r$yld),
		yield_part = "grain",
		geo_from_source = FALSE,
		irrigated = FALSE,
		on_farm = FALSE,
		is_survey = FALSE
	)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
