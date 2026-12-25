# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# storage_loss_percent: percentage of the stored grain that is lost during storage
# insect_loss_percent: percentage of grain losses caused by insects
# rodent_loss_percent: percentage of grain losses caused by rodents
# threshing_method: method used for threshing or shelling
# storage_method: container or structure in which the grain is stored
# storage_form: form in which the grain is stored (shelled, cobs with or without husks)
# dried_in_field: was the crop left to dry in the field before harvest?
# field_loss_cause: causes of grain losses while the crop dries in the field
# percentage_consumed: percentage of the grain consumed by the household
# percentage_feed: percentage of the grain used as animal feed
# percentage_seed: percentage of the grain kept as seed

carob_script <- function(path) {

"
Data for: Postharvest grain system in Ecuador and small-scale farmers' perceptions of gender roles and postharvest loss

INIAP (Instituto Nacional de Investigaciones Agropecuarias) and CIMMYT implemented a postharvest diagnostic in Ecuador to document grain production and postharvest practices among small-scale farmers in Ecuador. The survey was conducted between 2021 and 2022, to characterize production systems, identify determinants of postharvest loss, and understand gendered participation across the agricultural value chain.
"

issues <- "
	The units of land_area and crop_area are not given; hectares were assumed. Seven farms have a crop area larger than the land area.
	The losses caused by insects and rodents are described as \"percentage of losses\", but their sum often exceeds the total loss and can be over 100. It is not clear what they are a percentage of.
"

notes <- "
	Survey of 613 small-scale farmers in Ecuador in 2021 and 2022, with one record per farm. The interview dates are not in the data; 2021 is the first year of the survey.
	The data have no yields. They have the crop area, variety, use of inputs, postharvest practices, grain losses and use of the harvest.
	Farms with a bean monoculture (57) have crop common bean. Farms with maize and beans have crop maize and intercrops common bean. The intercrop of \"maíz asociado\" is not known.
	Thirty-seven farms without a production system (33), or with an \"other\" one (4), have no crop or variety name, and were removed.
	The variety \"criollo\" (local) is not a name, and is only in variety_type.
	The coordinates are the centroids of the provinces.
	fertilizer_used is for mineral fertilizer only. Amounts and types are not in the data.
	NOT PROCESSED: gender roles per task; storage location and construction (roof, floor, walls, ventilation, light, humidity); storage of seed.
	NOT PROCESSED: problems with grain quality, criteria for the time of harvest, control of field losses, perceived risk of insecticides, use of damaged grain, purchases of grain, timing and destination of sales.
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
		response_vars = "storage_loss_percent;insect_loss_percent;rodent_loss_percent",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_completion = 75
	)

	f1 <- ff[basename(ff) == "AppendixA-Database-PostharvestManagementGrain-2025-12-10.xlsx"]

	# r1: farm and postharvest records (one row per farm)
	r1 <- carobiner::read.excel(f1, sheet="Data", na=c("", " ", "\u00a0", "NA", "No especificado"))

	# farms without an identified crop
	r1 <- r1[!(is.na(r1$crop_name) & (is.na(r1$production_system) | (r1$production_system == "Otro sistema de producción"))), ]

	edu <- c("none"="none", "Primary School"="primary", "Secondary School"="secondary", "High School"="secondary", "University"="university")
	tenure <- c(Private="owned", Rented="rented", Communal="communal", Sharecropping="sharecropped", Other="other")
	topo <- c(Flat="plain", Slope="slope", Undulating="undulating", Other="other")
	pmeth <- c("Manual"="manual", "Mecanizada"="mechanized", "Yunta (tiro animal)"="unknown")
	pimpl <- c("Yunta (tiro animal)"="animal")
	hmeth <- c("Manual"="manual", "Mecanizado"="mechanized")
	vtype <- c("Criollo o nativo"="landrace", "Híbrido"="hybrid")
	seeds <- c("Compra"="market", "Cosecha anterior"="own", "Otro productor"="farmer", "Regalo de empresa"="company")
	color <- c("Amarillo"="yellow", "Blanco"="white", "Amarillo-naranja"="yellow-orange", "Rojo"="red", "Negro"="black", "Morado"="purple", "Naranja"="orange")
	constraint <- c("Sequía"="drought", "Lluvias fuertes"="heavy rain", "Enfermedades de las plantas"="disease", "Exceso de humedad"="excess moisture", "Vientos fuertes"="wind", "Insectos"="insects", "Heladas"="frost", "Falta de nutrientes/fertilizantes"="nutrient deficiency", "Otro"="other", "Granizada"="hail")
	thresh <- c("Manual (la mano)"="manual", "Desgranador motorizado"="mechanized", "Desgranador manual"="manual sheller", "Con un palo"="stick", "Con palo"="stick", "Con Palo en  fréjol"="stick", "Con Palo en fréjol"="stick", "Otra"="other", "No se aplica"="none")
	stform <- c("Maíz desgranado"="shelled grain", "Mazorca con pajas"="cobs with husks", "Mazorca desnuda"="cobs without husks", "Otra"="other")
	stmeth <- c("Costal de polipropileno"="polypropylene bag", "Recipientes de plástico"="plastic container", "Costal de yute"="jute bag", "Recipientes de metal"="metal container", "Troje tradicional"="traditional crib", "Granero"="granary", "A granel"="bulk", "Otro"="other")
	cause <- c("Insectos"="insects", "Pudrición"="rot", "Aves"="birds", "Ratones"="mice", "Robo"="theft", "Acame"="lodging", "Ardilla"="squirrel", "Ardilla y Chonto"="squirrel", "Capibara"="capybara", "Ganado de vecinos"="cattle", "Mono"="monkey", "Sajínos"="peccary", "Perros"="dogs", "Cerdos"="pigs", "Desgrane"="shattering", "Descuido del productor"="neglect", "Se queda en el lote sin recoger"="not harvested", "Otra fuente de pérdidas"="other")
	# different spellings of the same variety
	vars <- c("Dekalb 7088"="DK 7088", "Pionner 30K75"="Pioneer 30K75")

	# causes of losses in the field; the names of weather causes are long and differ
	cs <- r1[, paste0("field_loss_source_", 1:6)]
	cs[] <- lapply(cs, \(x) ifelse(grepl("^Clima", x), "weather", unname(cause[x])))

	bean <- r1$production_system %in% "Bean monoculture"
	other <- r1$production_system %in% c("Maíz-fréjol", "Maíz asociado")

	d <- data.frame(
		country = "Ecuador",
		adm1 = r1$province,
		adm2 = carobiner::fix_name(r1$canton, "title"),
		adm3 = carobiner::fix_name(r1$parish, "title"),
		location = carobiner::fix_name(r1$locality, "title"),
		hhid = as.character(r1$ID),
		trial_id = as.character(r1$ID),
		sex = tolower(r1$gender),
		age = as.numeric(r1$age),
		education = unname(edu[r1$education_level]),
		civil_status = ifelse(r1$marital_status == "none", NA, tolower(r1$marital_status)),
		hh_size = as.integer(r1$household_size),
		farming_experience = as.numeric(r1$years_cultivating),
		occupation = tolower(r1$main_economic_activity),
		farmland = as.numeric(r1$land_area),
		field_size = as.numeric(r1$crop_area),
		land_tenure = unname(tenure[r1$land_ownership_type]),
		landscape_position = unname(topo[r1$plot_topography]),
		elevation = as.numeric(r1$altitude),
		crop = ifelse(bean, "common bean", "maize"),
		variety = r1$crop_name,
		variety_type = unname(vtype[r1$crop_seed_type]),
		seed_source = unname(seeds[r1$seed_origin]),
		grain_color = unname(color[r1$seed_color]),
		planting_method = unname(pmeth[r1$sowing]),
		planting_implement = unname(pimpl[r1$sowing]),
		harvest_method = unname(hmeth[r1$harvest_method]),
		intercropped = ifelse(is.na(r1$production_system), NA, other),
		intercrops = ifelse(r1$production_system %in% "Maíz-fréjol", "common bean", ifelse(r1$production_system %in% "Maíz asociado", "unknown", "none")),
		irrigated = r1$irrigation == "Si",
		fertilizer_used = r1$chemical_fertilizers == "Si",
		OM_used = r1$organic_fertilizers == "Si",
		season_constraint = unname(constraint[r1$yield_problem]),
		dried_in_field = r1$drying_in_field == "Si",
		field_loss_cause = apply(cs, 1, \(x) paste(unique(stats::na.omit(x)), collapse=";")),
		threshing_method = unname(thresh[r1$threshing_shelling_method]),
		storage_form = unname(stform[r1$storage_method]),
		storage_method = unname(stmeth[r1$traditional_storage_containers]),
		storage_loss_percent = as.numeric(r1$lost_maize),
		insect_loss_percent = as.numeric(r1$insect_loss_percentage),
		rodent_loss_percent = as.numeric(r1$rodent_loss_percentage),
		percentage_sold = as.numeric(r1$sale),
		percentage_consumed = as.numeric(r1$self_consumption),
		percentage_feed = as.numeric(r1$animal_feed_use),
		percentage_seed = as.numeric(r1$seed_for_planting),
		date = "2021",
		survey_year = 2021L,
		on_farm = TRUE,
		is_survey = TRUE
	)

	d$intercrops[is.na(d$intercropped)] <- NA
	d$field_loss_cause[d$field_loss_cause == ""] <- NA
	d$occupation[d$occupation == "no response"] <- NA
	d$variety[d$variety == "Criollo"] <- NA
	i <- d$variety %in% names(vars)
	d$variety[i] <- vars[d$variety[i]]
	# no losses during storage
	d$storage_loss_percent[r1$storage_grain_loss == "No" & is.na(d$storage_loss_percent)] <- 0

	# GADM 4.1 province centroids and radii (m)
	geo <- data.frame(
		adm1 = c("Azuay", "Bolívar", "Carchi", "Chimborazo", "Galápagos", "Imbabura", "Loja", "Los Ríos", "Manabí", "Orellana", "Sucumbíos"),
		longitude = c(-79.219, -79.071, -77.976, -78.740, -90.365, -78.331, -79.803, -79.538, -80.058, -76.221, -76.684),
		latitude = c(-3.072, -1.652, 0.771, -2.029, -0.628, 0.499, -4.038, -1.335, -0.783, -0.797, 0.003),
		geo_uncertainty = c(101564, 56402, 75564, 72131, 314098, 106736, 95608, 99783, 136524, 159145, 176562),
		geo_source = "GADM 4.1, adm1",
		geo_from_source = FALSE
	)
	d <- merge(d, geo, by="adm1", all.x=TRUE)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
