# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# farming: plantation management system ("organic" or "conventional")
# mesh: litter-bag mesh size ("small" or "large")
# glyphosate: TRUE when banana leaf litter was glyphosate-contaminated (G+), FALSE for G-
# litter_mass: ash-free dry litter mass per bag (g), recorded at initial and final timing in long table
# litter_mass_loss: ash-free dry litter mass loss over 3 months (g)
# decomposition: proportion of initial ash-free litter mass decomposed (0-1)
# faunal_contribution: macrofaunal contribution to decomposition (large-mesh minus plot mean small-mesh decomposition)
# sample_code: within-field sampling unit identifier in plant and fauna tables
# canopy_shade: overhead canopy shade cover from hemispherical photographs (%)
# fauna_group: soil fauna group ("earthworm" or "macroarthropod")
# fauna_class: taxonomic class (macroarthropods)
# fauna_order: taxonomic order (macroarthropods)
# fauna_family: taxonomic family (macroarthropods)
# fauna_species: species or morphospecies name
# fauna_abundance: count of individuals in the sample


carob_script <- function(path) {

"
Dataset on the effect of organic farming on microbial and macrofaunal litter decomposition in banana fields

Data from a field experiment in the banana agroecosystems of Martinique (Lesser Antilles). Six organic and six conventional banana plantations located in two bioclimatic zones of the island were studied. To measure the microbial and macrofaunal contribution to decomposition, 264 bags of small- and large-mesh litter were placed and left in the field for three months. The chemical composition and decomposition of glyphosate-contaminated and glyphosate-free banana leaf litter were studied. Biotic (plant cover, abundance and composition of detritivorous macrofauna) and abiotic (microclimatic variables) characteristics were also measured.
"

	notes <- "
	Litter-bag decomposition, vegetation cover, soil fauna, and microclimate trial across 12 Martinique banana plantations (2020-2021; El Jaouhari et al. 2024).
	Assigned bioclimatic-zone coordinates (Le Vauclin Vertisol vs Saint-Joseph/Lézarde Ferrisol; geo_from_source = FALSE, geo_uncertainty = 5000 m).
	Soil codes verti/niti standardized to Vertisol/Ferrisol; Plant variables C-EX1..3 normalized to C-EXC1..3 to match Decomposition.csv.
	Initial/final litter mass, vegetation cover/shade, earthworm, and macroarthropod samples stored in long linked by trial_id; daily microclimate in wth.
	Missing: yield, yield_part, yield_moisture, irrigated, N_fertilizer, P_fertilizer, K_fertilizer, planting_date, harvest_date (not measured in litter-bag study).
	Not processed: Decomposition.csv: intermediate moisture/ash columns summarized in ash-free mass_i/mass_f/mass_loss.
	Not processed: Temperature & humidity.csv: Temp_range; *_labels.csv codebooks.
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
		treatment_vars = "farming;mesh;glyphosate",
		response_vars = "decomposition;litter_mass_loss;faunal_contribution;ground_cover",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90,
		carob_effort = 0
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
		location = carobiner::fix_name(trimws(as.character(r$plantation)), "title"),
		latitude = lat,
		longitude = lon,
		geo_from_source = FALSE,
		geo_uncertainty = 5000,
		geo_source = "gazetteer",
		crop = "banana",
		date = "2020-12-15",
		farming = tolower(trimws(as.character(r$agriculture))),
		mesh = ifelse(r$mesh_size == "S", "small", ifelse(r$mesh_size == "L", "large", trimws(as.character(r$mesh_size)))),
		glyphosate = trimws(as.character(r$litter_glypho)) == "G+",
		soil_type = soil_std,
		litter_mass_loss = as.numeric(r$mass_loss),
		decomposition = as.numeric(r$decomp),
		faunal_contribution = as.numeric(r$faunal_contrib),
		station_id = trimws(as.character(r$code_field)),
		on_farm = TRUE,
		is_survey = FALSE
	)
	d$treatment <- paste(d$farming, d$mesh, ifelse(d$glyphosate, "glyphosate", "no glyphosate"))

	# Long 0: initial and final ash-free dry litter mass per bag (linked via trial_id + sample_code matching d$plot_id)
	long_lit <- data.frame(
		trial_id = rep(d$trial_id, 2),
		sample_code = rep(d$plot_id, 2),
		timing = rep(c("initial", "final"), each = nrow(r)),
		litter_mass = c(as.numeric(r$mass_i), as.numeric(r$mass_f))
	)
	long_lit <- long_lit[!is.na(long_lit$litter_mass), ]

	# Long 1: Plant cover & canopy shade (Plant variables.csv; normalize C-EX1..3 -> C-EXC1..3 to match Decomposition.csv)
	rp <- read.csv(f_plt, sep=";", na.strings=c("NA", ""), check.names=FALSE)
	names(rp) <- trimws(names(rp))
	pf_id <- trimws(as.character(rp$code_field))
	pf_id <- sub("^C-EX([123])$", "C-EXC\\1", pf_id)
	long_plt <- data.frame(
		trial_id = pf_id,
		sample_code = trimws(as.character(rp$code_sample)),
		ground_cover = as.numeric(rp[["%soil_cover"]]),
		canopy_shade = as.numeric(rp[["%shadow"]])
	)

	# Long 2: Earthworm community
	rew <- read.csv(f_ew, sep=";", na.strings=c("NA", ""), check.names=FALSE)
	names(rew) <- trimws(names(rew))
	long_ew <- data.frame(
		trial_id = trimws(as.character(rew$code_field)),
		sample_code = trimws(as.character(rew$code_sample)),
		fauna_group = "earthworm",
		fauna_species = trimws(as.character(rew$species_name)),
		fauna_abundance = as.integer(rew$abundance)
	)

	# Long 3: Macroarthropod community
	rma <- read.csv(f_ma, sep=";", na.strings=c("NA", ""), check.names=FALSE)
	names(rma) <- trimws(names(rma))
	long_ma <- data.frame(
		trial_id = trimws(as.character(rma$code_field)),
		sample_code = trimws(as.character(rma$code_sample)),
		fauna_group = "macroarthropod",
		fauna_class = trimws(as.character(rma$class)),
		fauna_order = trimws(as.character(rma$order)),
		fauna_family = trimws(as.character(rma$family)),
		fauna_species = trimws(as.character(rma$species)),
		fauna_abundance = as.integer(rma$abundance)
	)

	dlong <- carobiner::bindr(long_lit, long_plt, long_ew, long_ma)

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
		geo_uncertainty = 5000,
		geo_source = "gazetteer",
		date = as.character(as.Date(rw$date, "%d/%m/%Y")),
		tmin = as.numeric(rw$Temp_min),
		tmax = as.numeric(rw$Temp_max),
		temp = as.numeric(rw$Temp_mean),
		rhmn = as.numeric(rw$hum_min),
		rhmx = as.numeric(rw$hum_max),
		rhum = as.numeric(rw$hum_mean)
	)

	carobiner::write_files(path, meta, d, long=dlong, wth=wth, notes=notes)
}
