# R script for "carob"
# license: GPL (>=3)

## NOTES
# Litter-bag decomposition, vegetation cover, detritivorous macrofauna, earthworm community, and plot microclimate experiment across 6 organic and 6 conventional banana plantations in two bioclimatic zones of Martinique (Dec 2020 - Mar 2021; El Jaouhari, Damour & Coulis, 2024, Applied Soil Ecology 204:105697, doi:10.1016/j.apsoil.2024.105697).
# Coordinates are estimated at bioclimatic zone level from El Jaouhari et al. (2024) because exact farm GPS coordinates are not published (Southern zone / Vertisol near Le Vauclin: 14.545 N, -60.838 E for Bioban and Petite Grenade; Central zone / Ferrisol near Saint-Joseph / Lézarde station: 14.663 N, -60.996 E for Banabio; geo_from_source = FALSE, geo_uncertainty = 5000 m).
# Treatments: farming_type (organic vs conventional), mesh_ (small vs large mesh litter bags), and glyphosate_ (TRUE for G+ glyphosate-contaminated banana leaf litter, FALSE for G-).
# Decomposition variables from Decomposition.csv: initial and final ash-free dry litter mass (g/bag), ash-free mass loss (g/bag), decomposition fraction (decomp = mass_loss / mass_i, 0.14-0.98), and faunal_contribution_ (large-mesh decomp minus plot mean of small-mesh decomp). Soil codes "verti"/"niti" are normalized to "Vertisol"/"Ferrisol" per labels and temperature files.
# Field-level vegetation cover (Plant variables.csv: %soil_cover -> ground_cover, %shadow -> canopy_shade_; note conventional Banabio codes C-EX1..3 normalized to C-EXC1..3), earthworm community (Earthworm's community.csv), and macroarthropod community (Macroarthropod's community.csv) are preserved at sample level in long linked via trial_id.
# Daily plot microclimate (Temperature & humidity.csv, 2020-12-15 to 2021-03-15) is passed via wth.

## ISSUES
# This is a litter-decomposition and soil-fauna study in established banana fields; crop yield, fertilizer rates, irrigation, and banana planting/harvest dates were not measured (triggers missing variables for yield, yield_part, yield_moisture, irrigated, N/P/K_fertilizer, planting_date, harvest_date).
# Coordinates are bioclimatic-zone estimates (Le Vauclin vs Saint-Joseph/Lézarde); exact plantation coordinates are withheld for grower privacy.

## NEW VARIABLES
# farming_type: plantation management system ("organic" or "conventional")
# mesh: litter-bag mesh size ("small" or "large")
# herbicide_used: TRUE when banana leaf litter was glyphosate-contaminated (G+), FALSE for G-
# litter_mass: ash-free dry litter mass per bag (g), recorded at initial and final timing in long table
# litter_mass_loss: ash-free dry litter mass loss over 3 months (g)
# decomposition: proportion of initial ash-free litter mass decomposed (0-1)
# faunal_contribution: macrofaunal contribution to decomposition (large-mesh minus plot mean small-mesh decomposition)
# sample_code_: within-field sampling unit identifier in plant and fauna tables
# canopy_shade: overhead canopy shade cover from hemispherical photographs (%)
# soil_macrofauna_group: soil fauna group ("earthworm" or "macroarthropod")
# soil_macrofauna_class: taxonomic class (macroarthropods)
# soil_macrofauna_order: taxonomic order (macroarthropods)
# soil_macrofauna_family: taxonomic family (macroarthropods)
# soil_macrofauna_species: species or morphospecies name
# soil_macrofauna_number: count of individuals in the sample

## NOT PROCESSED
# Decomposition.csv: intermediate moisture/ash calculation columns (initial_mass, part_humid, mass_dry_i, ash_rate_i, part_ash_i, final_dry_mass, ash_rate_f, part_ash_f) already summarized in ash-free mass_i, mass_f, and mass_loss.
# Temperature & humidity.csv: Temp_range (= Temp_max - Temp_min).
# Decomposition_labels.csv, Plant variables_labels.csv, Decomposer's community_labels.csv, Temperature & humidity_labels.csv: codebooks/label dictionaries, not observation tables.


carob_script <- function(path) {

"
Dataset on the effect of organic farming on microbial and macrofaunal litter decomposition in banana fields

Data from a field experiment in the banana agroecosystems of Martinique (Lesser Antilles). Six organic and six conventional banana plantations located in two bioclimatic zones of the island were studied. To measure the microbial and macrofaunal contribution to decomposition, 264 bags of small- and large-mesh litter were placed and left in the field for three months. The chemical composition and decomposition of glyphosate-contaminated and glyphosate-free banana leaf litter were studied. Biotic (plant cover, abundance and composition of detritivorous macrofauna) and abiotic (microclimatic variables) characteristics were also measured.
"

	uri <- "doi:10.18167/DVN1/RUCBAH"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIRAD",
		publication = "doi:10.1016/j.apsoil.2024.105697",
		project = NA,
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "farming_type;mesh_size;herbicide_used",
		response_vars = "decomposition;litter_mass_loss;ground_cover",
		notes = NA,
		carob_contributor = "Cedric Ngakou",
		carob_date = "2026-12-02",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90,
		carob_effort = 2
	)

	f_dec <- ff[basename(ff) == "Decomposition.csv"]
	f_plt <- ff[basename(ff) == "Plant variables.csv"]
	f_ew  <- ff[basename(ff) == "Earthworm's community.csv"]
	f_ma  <- ff[basename(ff) == "Macroarthropod's community.csv"]
	f_wth <- ff[basename(ff) == "Temperature & humidity.csv"]

	r <- read.csv(f_dec, sep=";", na.strings=c("NA", ""), check.names=FALSE)
	names(r) <- trimws(names(r))

	soil_raw <- tolower(trimws(as.character(r$soil)))
	soil_std <- ifelse(soil_raw == "verti", "Vertisol", ifelse(soil_raw == "niti", "Ferrisol", trimws(as.character(r$soil))))
	# Bioclimatic-zone coordinates from El Jaouhari et al. (2024): Vertisol (south, Le Vauclin) vs Ferrisol (central, Saint-Joseph/Lézarde)
	lat <- ifelse(soil_std == "Vertisol", 14.545, 14.663)
	lon <- ifelse(soil_std == "Vertisol", -60.838, -60.996)

	d <- data.frame(
		trial_id = trimws(as.character(r$code_field)),
		plot_id = trimws(as.character(r$code_LB)),
		country = "Martinique",
		latitude = lat,
		longitude = lon,
		geo_from_source = FALSE,
		geo_uncertainty = 5000,
		crop = "banana",
		date = "2020-12-15",
		farming_type = tolower(trimws(as.character(r$agriculture))),
		land_prep_method = ifelse(r$agriculture== "Conventional", "conventional", "none"),
		type = r$plantation,
		mesh_size = ifelse(r$mesh_size == "S", "small", ifelse(r$mesh_size == "L", "large", trimws(as.character(r$mesh_size)))),
		herbicide_product = ifelse(trimws(as.character(r$litter_glypho)) == "G+", "glyphosate", "none"),
		herbicide_used = trimws(as.character(r$litter_glypho)) == "G+", 
		soil_type = soil_std,
		litter_mass_loss = as.numeric(r$mass_loss),
		decomposition = as.numeric(r$decomp),
		#faunal_contribution = as.numeric(r$faunal_contrib),
		#station_id = trimws(as.character(r$code_field)),
		on_farm = TRUE,
		is_survey = FALSE
	)
	d$treatment <- paste(d$farming_type, d$mesh, ifelse(d$herbicide_used, "glyphosate", "no glyphosate"))
	
	# Plant cover & canopy shade (Plant variables.csv; normalize C-EX1..3 -> C-EXC1..3 to match Decomposition.csv)
	rp <- read.csv(f_plt, sep=";", na.strings=c("NA", ""), check.names=FALSE)
	names(rp) <- trimws(names(rp))
	pf_id <- trimws(as.character(rp$code_field))
	pf_id <- sub("^C-EX([123])$", "C-EXC\\1", pf_id)
	dp <- data.frame(
		trial_id = pf_id,
		ground_cover = as.numeric(rp[["%soil_cover"]]),
		canopy_shade = as.numeric(rp[["%shadow"]]),
		land_prep_method = ifelse(rp$agriculture=="Conventionnelle","conventional", "none"),
		type = rp$plantation
	)
	
	dp <- aggregate(dp[, c("ground_cover", "canopy_shade")], dp[, c("trial_id", "land_prep_method", "type")], FUN = mean, na.rm = TRUE)
	
	d <- merge( d, dp, by= c("trial_id", "land_prep_method", "type"), all.x = TRUE)
	d$type <- NULL
	# Long 0: initial and final ash-free dry litter mass per bag
	long_lit <- data.frame(
		trial_id = rep(d$trial_id, 2),
		timing = rep(c("initial", "final"), each = nrow(r)),
		litter_mass = c(as.numeric(r$mass_i), as.numeric(r$mass_f))
	)
	long_lit <- long_lit[!is.na(long_lit$litter_mass), ]

	

	# Long 1: Earthworm community
	rew <- read.csv(f_ew, sep=";", na.strings=c("NA", ""), check.names=FALSE)
	names(rew) <- trimws(names(rew))
	long_ew <- data.frame(
		trial_id = trimws(as.character(rew$code_field)),
		#sample_code = trimws(as.character(rew$code_sample)),
		soil_macrofauna_group = "earthworm",
		soil_macrofauna_species = trimws(as.character(rew$species_name)),
		soil_macrofauna_number = as.integer(rew$abundance)
	)

	# Long 2: Macroarthropod community
	rma <- read.csv(f_ma, sep=";", na.strings=c("NA", ""), check.names=FALSE)
	names(rma) <- trimws(names(rma))
	long_ma <- data.frame(
		trial_id = trimws(as.character(rma$code_field)),
		#sample_code = trimws(as.character(rma$code_sample)),
		soil_macrofauna_group = "macroarthropod",
		soil_macrofauna_class = trimws(as.character(rma$class)),
		soil_macrofauna_order = trimws(as.character(rma$order)),
		soil_macrofauna_family = trimws(as.character(rma$family)),
		soil_macrofauna_species = trimws(as.character(rma$species)),
		soil_macrofauna_number = as.integer(rma$abundance)
	)

	dlong <- carobiner::bindr(long_lit, long_ew, long_ma)

	# Daily microclimate weather (Dec 2020 - Mar 2021)
	rw <- read.csv(f_wth, sep=";", na.strings=c("NA", ""), check.names=FALSE)
	names(rw) <- trimws(names(rw))
	w_soil <- trimws(as.character(rw$soil))
	wth <- data.frame(
		station_id = trimws(as.character(rw$code_plot)),
		station_name = carobiner::fix_name(trimws(as.character(rw$plantation)), "title"),
		country = "Martinique",
		latitude = ifelse(w_soil == "Vertisol", 14.545, 14.663),
		longitude = ifelse(w_soil == "Vertisol", -60.838, -60.996),
		geo_from_source = FALSE,
		date = as.character(as.Date(rw$date, "%d/%m/%Y")),
		tmin = as.numeric(rw$Temp_min),
		tmax = as.numeric(rw$Temp_max),
		temp = as.numeric(rw$Temp_mean),
		rhmn = as.numeric(rw$hum_min),
		rhmx = as.numeric(rw$hum_max),
		rhum = as.numeric(rw$hum_mean)
	)
	
	d$yield <- NA
	d$yield_moisture <- NA
	d$yield_isfresh <- NA
	d$yield_part <- "none"
	d$irrigated <- NA
	d$K_fertilizer <- d$N_fertilizer <- d$P_fertilizer <- as.numeric(NA)
	d$planting_date <- NA
	d$harvest_date <- NA

	carobiner::write_files(path, meta, d, long=dlong, wth=wth)
}
