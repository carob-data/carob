# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# insect_loss_percent: percentage of maize grain losses caused by insects (0-100); checked pest_incidence, pest_severity.
# rodent_loss_percent: percentage of maize grain losses caused by rodents (0-100); checked pest_incidence, pest_severity.
# planting_method value not in terminag: animal.

carob_script <- function(path) {

"
Data for: Postharvest grain system in Ecuador and small-scale farmers' perceptions of gender roles and postharvest loss

INIAP (Instituto Nacional de Investigaciones Agropecuarias) and CIMMYT implemented a postharvest diagnostic in Ecuador to document grain production and postharvest practices among small-scale farmers in Ecuador. The survey was conducted between 2021 and 2022, to characterize production systems, identify determinants of postharvest loss, and understand gendered participation across the agricultural value chain.
"

	issues <- "
	Legend does not state land_area / crop_area units; magnitudes match hectares and were stored as such.
	Seven records have crop_area > land_area; kept as reported.
	57 rows coded Bean monoculture while crop_name is a maize variety; crop kept as maize.
	planting_method value \"animal\" (yunta) is not in terminag planting values.
	data_organization term INIAP is not in terminag organization values.
	"

	notes <- "
	Postharvest diagnostic of small-scale maize farmers in Ecuador, 2021-2022 (INIAP and CIMMYT).
	crop_name holds maize variety names; crop is maize and crop_name is stored as variety.
	Spanish categorical values translated to English; GADM 4.1 province centroids used for coordinates.
	Altitude values (12-3200 m) stored as elevation.
	Not processed: Gendered task participation columns (seed_seleccion_*, seeding_*, fertilizacion_*, harvest_*, sale_*, etc.).
	Not processed: Detailed storage construction attributes (roof/floor/wall type, ventilation, light, humidity).
	Not processed: Field-loss source multi-select options 1-6; seed preference free-text reasons.
	"

	uri <- "doi:10.71682/10549370"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT; INIAP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "insect_loss_percent;rodent_loss_percent;field_size",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 60,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "AppendixA-Database-PostharvestManagementGrain-2025-12-10.xlsx"]

	# r1: household and maize postharvest survey records
	r1 <- carobiner::read.excel(f1, sheet="Data")

	yn <- function(x) {
		x <- tolower(trimws(as.character(x)))
		x[x %in% c("si", "sí", "yes")] <- "yes"
		x[x %in% c("no")] <- "no"
		x[!(x %in% c("yes", "no"))] <- NA_character_
		ifelse(is.na(x), NA, x == "yes")
	}
	clean <- function(x) {
		x <- trimws(as.character(x))
		x[!nzchar(x) | x %in% c("NA", "No especificado", "no especificado")] <- NA_character_
		x
	}

	edu_map <- c(
		"none" = "none", "Primary School" = "primary", "Secondary School" = "secondary",
		"High School" = "secondary", "University" = "university"
	)
	tenure_map <- c(
		Private = "owned", Rented = "rented", Communal = "communal",
		Sharecropping = "sharecropped", Other = "other"
	)
	topo_map <- c(
		Flat = "plain", Slope = "slope", Undulating = "undulating", Other = "other"
	)
	pm_map <- c(
		"Manual" = "manual", "Mecanizada" = "mechanized",
		"Yunta (tiro animal)" = "animal"
	)
	hm_map <- c(
		"Manual" = "manual", "Mecanizado" = "mechanized"
	)
	vt_map <- c(
		"Criollo o nativo" = "landrace", "Híbrido" = "hybrid"
	)
	seed_map <- c(
		"Compra" = "market", "Cosecha anterior" = "own",
		"Otro productor" = "farmer", "Regalo de empresa" = "company"
	)
	psys <- clean(r1$production_system)
	intercropped <- ifelse(psys %in% c("Maíz-fréjol", "Maíz asociado"), TRUE,
		ifelse(psys %in% c("Maíz monocultivo", "Bean monoculture"), FALSE, NA))
	intercrops <- ifelse(psys == "Maíz-fréjol", "common bean", NA_character_)

	# GADM 4.1 province centroids and radii (m); survey spelling -> GADM spelling
	# hard-coded offline (no live geocode)
	geo <- data.frame(
		adm1_survey = c("Azuay", "Bolívar", "Carchi", "Chimborazo", "Galápagos", "Imbabura", "Loja", "Los Ríos", "Manabí", "Orellana", "Sucumbíos"),
		adm1 = c("Azuay", "Bolivar", "Carchi", "Chimborazo", "Galápagos", "Imbabura", "Loja", "Los Rios", "Manabi", "Orellana", "Sucumbios"),
		longitude = c(-79.219, -79.071, -77.976, -78.740, -90.365, -78.331, -79.803, -79.538, -80.058, -76.221, -76.684),
		latitude = c(-3.072, -1.652, 0.771, -2.029, -0.628, 0.499, -4.038, -1.335, -0.783, -0.797, 0.003),
		geo_uncertainty = c(101564, 56402, 75564, 72131, 314098, 106736, 95608, 99783, 136524, 159145, 176562)
	)

	d <- data.frame(
		country = "Ecuador",
		adm1 = clean(r1$province),
		adm2 = carobiner::fix_name(clean(r1$canton), "title"),
		adm3 = carobiner::fix_name(clean(r1$parish), "title"),
		location = carobiner::fix_name(clean(r1$locality), "title"),
		hhid = clean(r1$ID),
		trial_id = clean(r1$ID),
		sex = tolower(clean(r1$gender)),
		age = as.numeric(r1$age),
		education = unname(edu_map[clean(r1$education_level)]),
		civil_status = tolower(clean(r1$marital_status)),
		hh_size = as.numeric(r1$household_size),
		occupation = tolower(clean(r1$main_economic_activity)),
		farmland = as.numeric(r1$land_area),	# unit unstated; magnitudes match ha
		field_size = as.numeric(r1$crop_area),	# unit unstated; magnitudes match ha
		land_tenure = unname(tenure_map[clean(r1$land_ownership_type)]),
		landscape_position = unname(topo_map[clean(r1$plot_topography)]),
		elevation = as.numeric(r1$altitude),
		crop = "maize",
		variety = carobiner::fix_name(clean(r1$crop_name), "title"),
		variety_type = unname(vt_map[clean(r1$crop_seed_type)]),
		seed_source = unname(seed_map[clean(r1$seed_origin)]),
		planting_method = unname(pm_map[clean(r1$sowing)]),
		harvest_method = unname(hm_map[clean(r1$harvest_method)]),
		intercropped = intercropped,
		intercrops = intercrops,
		irrigated = yn(r1$irrigation),
		fertilizer_used = yn(r1$chemical_fertilizers),
		OM_used = yn(r1$organic_fertilizers),
		insect_loss_percent = as.numeric(r1$insect_loss_percentage),
		rodent_loss_percent = as.numeric(r1$rodent_loss_percentage),
		date = "2021",
		survey_year = 2021L,
		on_farm = TRUE,
		is_survey = TRUE,
		geo_from_source = FALSE
	)

	i <- match(d$adm1, geo$adm1_survey)
	d$adm1 <- geo$adm1[i]
	d$longitude <- geo$longitude[i]
	d$latitude <- geo$latitude[i]
	d$geo_uncertainty <- geo$geo_uncertainty[i]
	d$geo_source <- "GADM 4.1, adm1"	# province centroids; geo_from_source = FALSE

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
