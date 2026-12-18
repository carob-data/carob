# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# ridge: ridge identification number separating deep ditches
# plant_number: plant replicate index (1-3) within variety x treatment x ridge
# fertiliser_regime: fertilization treatment code (0, M, or P)
# npk_per_tree_month: NPK product applied per tree per month (g/tree/month)
# kcl_per_tree_month: KCl applied per tree per month from the 5th month (g/tree/month)
# cycle: crop cycle number (1, 2, or 3)
# pseudostem_girth50: pseudostem girth 50 cm above corm (cm)
# pseudostem_girth100: pseudostem girth 100 cm above corm (cm)
# emitted_leaves: cumulative number of emitted leaves
# living_leaves: number of living (green) leaves at flowering or harvest
# leaf_length: length of first leaf after planting (stage = first_leaf) or last emitted leaf at harvest (cm)
# leaf_width: width of first leaf after planting (stage = first_leaf) or last emitted leaf at harvest (cm)
# leaf3_length: length of third-last emitted leaf at harvest (cm)
# leaf3_width: width of third-last emitted leaf at harvest (cm)
# bunch_weight: fresh bunch weight per plant (kg/plant)
# hands: number of hands per bunch
# fingers: number of fingers per bunch
# finger_grade: caliper grade of the middle finger of the second hand (cm)
# finger_girth: girth of the middle finger of the second hand (cm)
# finger_length: length of the middle finger of the second hand (cm)
# sigatoka_leaf4: number of black sigatoka lesions on the 4th leaf
# sigatoka_leaf5: number of black sigatoka lesions on the 5th leaf
# sigatoka_leaf6: number of black sigatoka lesions on the 6th leaf
# sigatoka_leaf6_rank: emitted leaf rank corresponding to the 6th leaf assessed for black sigatoka
# youngest_necrotic_leaf: rank of the youngest leaf presenting necrotic tissue (YLS)
# villardebo_new_galleries: Villardebo weevil damage index counting only new galleries at harvest


carob_script <- function(path) {

"
Essai agronomique fertilisation et irrigation de 8 variétés de bananiers plantain en Côte d'Ivoire, 2023 - 2025

Essai agronomique visant à déterminer les variétés les plus adaptées aux conditions de culture du producteur. Données de croissance, de rendement et de dégâts de charançons (Villardebo) de 8 variétés de bananiers plantain sur deux cycles de culture. Cet essai inclus 3 modalités de fertilisation azoté et 2 modalités d'irrigation.

An agronomic trial designed to identify the varieties best suited to the grower's cultivation conditions. Data on growth, yield, and weevil damage (Villardebo) for 8 plantain varieties over two growing cycles. This trial included 3 nitrogen fertilization treatments and 2 irrigation treatments.
"

	notes <- "
	On-farm plantain trial (B2A project, 8 varieties x 2 irrigation x 3 fertilization regimes, cycles 1-3) at Akoupé-Zeudji, Côte d'Ivoire.
	Village centroid coordinates assigned for Akoupé-Zeudji (5.483, -4.150; geo_from_source = FALSE, geo_uncertainty = 5000 m).
	Fertilization regimes (0/M/P) and per-tree monthly NPK/KCl doses stored explicitly; bunch weight stored as bunch_weight (kg/plant) in long.
	Wide d has 1,152 trees (including 19 dead trees); long holds stage-dated observations across cycles 1-3 linked by record_id.
	Cycle 1 flowering_days (172-617) and harvest_days (256-616) naturally exceed annual bounds; Cycle 2/3 follower heights include 0-9 cm.
	MISSING
	yield (kg/ha), yield_part, yield_moisture, plant_density, N_fertilizer, P_fertilizer, K_fertilizer (planting density and NPK grade unreported).
	NOT PROCESSED
	INoVar_Dataverse.csv: Name of the observer; INoVar_Dataverse_data meanings.csv (codebook).
"

	uri <- "doi:10.18167/DVN1/H081K2"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIRAD",
		publication = NA,
		project = "B2A",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "variety;irrigated;fertiliser_regime",
		response_vars = "plant_height;bunch_weight;SPAD;pest_severity",
		notes = NA,
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "INoVar_Dataverse.csv"]
	r <- read.csv(f, sep=";", na.strings=c("NA", ""), check.names=FALSE)
	names(r) <- gsub("\\s+", " ", trimws(names(r)))

	vname <- c(BA="Batard", BE="Big Ebanga", BC="Blanche Créole", CE="Curare Enano",
		DH="Dominico Harton", MP="MP1", MB="Mbouroukou 3", OR="Orishele")
	# From meanings file (g/tree/month; KCl from 5th month)
	npk <- c("0"=0, "M"=25, "P"=75)
	kcl <- c("0"=100, "M"=85, "P"=50)
	fert <- trimws(as.character(r$fertilisation))

	d <- data.frame(
		record_id = seq_len(nrow(r)),
		trial_id = "Akoupe_2023",
		plot_id = as.character(r[["Unique ID per banana tree"]]),
		ridge = as.integer(r[["Ridge number"]]),
		plant_number = as.integer(r[["plant number"]]),
		variety = unname(vname[trimws(as.character(r[["Plantain variety"]]))]),
		treatment = paste(unname(vname[trimws(as.character(r[["Plantain variety"]]))]), r$irrigation, fert),
		fertiliser_regime = fert,
		fertilizer_used = TRUE,
		fertilizer_type = ifelse(fert == "0", "KCl", "NPK;KCl"),
		npk_per_tree_month = unname(npk[fert]),
		kcl_per_tree_month = unname(kcl[fert]),
		irrigated = r$irrigation == "Ir",
		planting_date = as.character(as.Date(r[["Plantation date"]])),
		country = "Côte d'Ivoire",
		adm1 = "Lagunes",
		location = "Akoupé-Zeudji",
		# Estimated village coordinates for Akoupé-Zeudji, Côte d'Ivoire (approx. 5°29'N, 4°09'W)
		longitude = -4.150,
		latitude = 5.483,
		geo_from_source = FALSE,
		geo_uncertainty = 5000,
		geo_source = "gazetteer",
		crop = "plantain",
		stress = "pests;disease",
		on_farm = TRUE,
		is_survey = FALSE
	)

	num_col <- function(nm) {
		if (!nzchar(nm) || !nm %in% names(r)) return(rep(NA_real_, nrow(r)))
		x <- gsub(",", ".", trimws(as.character(r[[nm]])), fixed=TRUE)
		x[x %in% c("", "NA")] <- NA_character_
		as.numeric(x)
	}
	date_col <- function(nm) {
		if (!nzchar(nm) || !nm %in% names(r)) return(rep(NA_character_, nrow(r)))
		as.character(as.Date(trimws(as.character(r[[nm]]))))
	}
	chr_col <- function(nm) {
		if (!nzchar(nm) || !nm %in% names(r)) return(rep(NA_character_, nrow(r)))
		x <- trimws(as.character(r[[nm]]))
		x[x %in% c("", "NA")] <- NA_character_
		x
	}

	n <- nrow(r)
	mk <- function(cycle, growth_stage, date = rep(NA_character_, n),
			flowering_date = rep(NA_character_, n), harvest_date = rep(NA_character_, n),
			flowering_days = rep(NA_real_, n), harvest_days = rep(NA_real_, n),
			plant_height = rep(NA_real_, n), pseudostem_girth50 = rep(NA_real_, n),
			pseudostem_girth100 = rep(NA_real_, n), emitted_leaves = rep(NA_real_, n),
			living_leaves = rep(NA_real_, n), leaf_length = rep(NA_real_, n),
			leaf_width = rep(NA_real_, n), leaf3_length = rep(NA_real_, n),
			leaf3_width = rep(NA_real_, n), SPAD = rep(NA_real_, n),
			bunch_weight = rep(NA_real_, n), hands = rep(NA_real_, n),
			fingers = rep(NA_real_, n), finger_grade = rep(NA_real_, n),
			finger_girth = rep(NA_real_, n), finger_length = rep(NA_real_, n),
			pest_severity = rep(NA_character_, n), villardebo_new_galleries = rep(NA_real_, n),
			sigatoka_leaf4 = rep(NA_real_, n), sigatoka_leaf5 = rep(NA_real_, n),
			sigatoka_leaf6 = rep(NA_real_, n), sigatoka_leaf6_rank = rep(NA_real_, n),
			youngest_necrotic_leaf = rep(NA_real_, n)) {
		out <- data.frame(
			record_id = d$record_id,
			trial_id = d$trial_id,
			plot_id = d$plot_id,
			cycle = as.integer(cycle),
			growth_stage = as.character(growth_stage),
			date = date,
			flowering_date = flowering_date,
			harvest_date = harvest_date,
			flowering_days = flowering_days,
			harvest_days = harvest_days,
			plant_height = plant_height,
			pseudostem_girth50 = pseudostem_girth50,
			pseudostem_girth100 = pseudostem_girth100,
			emitted_leaves = emitted_leaves,
			living_leaves = living_leaves,
			leaf_length = leaf_length,
			leaf_width = leaf_width,
			leaf3_length = leaf3_length,
			leaf3_width = leaf3_width,
			SPAD = SPAD,
			bunch_weight = bunch_weight,
			hands = hands,
			fingers = fingers,
			finger_grade = finger_grade,
			finger_girth = finger_girth,
			finger_length = finger_length,
			pest_severity = pest_severity,
			villardebo_new_galleries = villardebo_new_galleries,
			sigatoka_leaf4 = sigatoka_leaf4,
			sigatoka_leaf5 = sigatoka_leaf5,
			sigatoka_leaf6 = sigatoka_leaf6,
			sigatoka_leaf6_rank = sigatoka_leaf6_rank,
			youngest_necrotic_leaf = youngest_necrotic_leaf
		)
		val_cols <- setdiff(names(out), c("record_id", "trial_id", "plot_id", "cycle", "growth_stage"))
		keep <- rowSums(!is.na(out[, val_cols])) > 0
		out[keep, ]
	}

	pd <- as.Date(d$planting_date)
	c1_fl <- date_col("Cycle 1 flowering date")
	c1_hv <- date_col("Cycle 1 date of harvest")
	c2_fl <- date_col("Cycle 2 flowering date")
	c2_hv <- date_col("Cycle 2 date of harvest")

	dlong <- rbind(
		# Cycle 1: first leaf
		mk(1, "first_leaf",
			date = date_col("Cycle 1 apparition date of the first leaf"),
			leaf_length = num_col("Cycle 1 length of first leaf after planting"),
			leaf_width = num_col("Cycle 1 width of first leaf after planting")),
		# Cycle 1: flowering
		mk(1, "flowering",
			date = c1_fl,
			flowering_date = c1_fl,
			flowering_days = as.numeric(as.Date(c1_fl) - pd),
			plant_height = num_col("Cycle 1 height of plantain tree at flowering"),
			pseudostem_girth50 = num_col("Cycle 1 pseudostem girth 50cm above corm at flowering"),
			pseudostem_girth100 = num_col("Cycle 1 pseudostem girth 100cm above corm at flowering"),
			emitted_leaves = num_col("Cycle 1 number of emitted leaves at flowering"),
			living_leaves = num_col("Cycle 1 number of leaving leaves at flowering"),
			SPAD = num_col("Cycle 1 chlorophyll content (SPAD) at flowering")),
		# Cycle 1: punctual Black Sigatoka observation
		mk(1, "sigatoka",
			date = date_col("Date of Black Sigatoka punctual observation"),
			sigatoka_leaf4 = num_col("Cycle 1 number of black sigatoka lesion of the fourth leaf"),
			sigatoka_leaf5 = num_col("Cycle 1 number of black sigatoka lesion of the fifth leaf"),
			sigatoka_leaf6 = num_col("Cycle 1 number of black sigatoka lesion of the sixth leaf"),
			sigatoka_leaf6_rank = num_col("Cycle 1 rank of the sixth leaf"),
			youngest_necrotic_leaf = num_col("Cycle 1 Youngest leave presenting necrotic tissues")),
		# Cycle 1: harvest
		mk(1, "harvest",
			date = c1_hv,
			harvest_date = c1_hv,
			harvest_days = as.numeric(as.Date(c1_hv) - pd),
			leaf_length = num_col("Cycle 1 length of the last emitted leaf"),
			leaf_width = num_col("Cycle 1 width of the last emitted leaf"),
			leaf3_length = num_col("Cycle 1 length of the third-last emitted leaf"),
			leaf3_width = num_col("Cycle 1 width of the third-last emitted leaf"),
			bunch_weight = num_col("Cycle 1 weight of the bunch"),
			hands = num_col("Cycle 1 number of hands of the bunch"),
			fingers = num_col("Cycle 1 number of fingers of the bunch"),
			finger_grade = num_col("Cycle 1 grade of the middle finger of the second hand"),
			finger_girth = num_col("Cycle 1 girth of the middle finger of the second hand"),
			finger_length = num_col("Cycle 1 length of the middle finger of the second hand"),
			living_leaves = num_col("Cycle 1 number of leaving leaves at harvest"),
			pest_severity = chr_col("Cycle 1 Villardebo index at harvest"),
			villardebo_new_galleries = num_col("Cycle 1 Villardebo index of new galeries at harvest")),
		# Cycle 2: initial follower measurement (generally at Cycle 1 harvest)
		mk(2, "follower",
			date = date_col("Cycle 2 First date of measure for cycle 2"),
			plant_height = num_col("Cycle 2 heigth at measuring date"),
			pseudostem_girth50 = num_col("Cycle 2 pseudostem girth 50cm above corm at measuring date"),
			pseudostem_girth100 = num_col("Cycle 2 pseudostem girth 100cm above corm at measuring date"),
			emitted_leaves = num_col("Cycle 2 number of emitted leaves at measuring date")),
		# Cycle 2: flowering
		mk(2, "flowering",
			date = c2_fl,
			flowering_date = c2_fl,
			plant_height = num_col("Cycle 2 height of plantain tree at flowering"),
			pseudostem_girth50 = num_col("Cycle 2 pseudostem girth 50cm above corm at flowering"),
			pseudostem_girth100 = num_col("Cycle 2 pseudostem girth 100cm above corm at flowering"),
			emitted_leaves = num_col("Cycle 2 number of emitted leaves at flowering"),
			living_leaves = num_col("Cycle 2 number of living leaves at flowering")),
		# Cycle 2: harvest
		mk(2, "harvest",
			date = c2_hv,
			harvest_date = c2_hv,
			leaf_length = num_col("Cycle 2 length of the last emitted leaf"),
			leaf_width = num_col("Cycle 2 width of the last emitted leaf"),
			leaf3_length = num_col("Cycle 2 length of the third-last emitted leaf"),
			leaf3_width = num_col("Cycle 2 width of the third-last emitted leaf"),
			bunch_weight = num_col("Cycle 2 weight of the bunch"),
			hands = num_col("Cycle 2 number of hands of the bunch"),
			fingers = num_col("Cycle 2 number of fingers of the bunch"),
			finger_grade = num_col("Cycle 2 grade of the middle finger of the second hand"),
			finger_girth = num_col("Cycle 2 girth of the middle finger of the second hand"),
			finger_length = num_col("Cycle 2 length of the middle finger of the second hand"),
			living_leaves = num_col("Cycle 2 number of leaving leaves at harvest"),
			pest_severity = chr_col("Cycle 2 Villardebo index at harvest"),
			villardebo_new_galleries = num_col("Cycle 2 Villardebo index of new galeries at harvest")),
		# Cycle 3: initial follower measurement
		mk(3, "follower",
			date = date_col("Cycle 3 First date of measure for cycle 2"),
			plant_height = num_col("Cycle 3 heigth at measuring date"),
			pseudostem_girth50 = num_col("Cycle 3 pseudostem girth 50cm above corm at measuring date"),
			pseudostem_girth100 = num_col("Cycle 3 pseudostem girth 100cm above corm at measuring date"),
			emitted_leaves = num_col("Cycle 3 number of emitted leaves at measuring date"))
	)

	carobiner::write_files(path, meta, d, long=dlong, notes=notes)
}
