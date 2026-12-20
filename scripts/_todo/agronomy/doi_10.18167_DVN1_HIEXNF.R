# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plant_role: functional role in the banana cropping system ("cover crop", "spontaneous", or "banana")
# crown_width1: maximal crown width (cm)
# crown_width2: crown width perpendicular to crown_width1 (cm)
# crown_area: crown projected area (m2)
# dmy_leaf_blade: leaf blade dry weight per ha (kg/ha)
# dmy_petiole: petiole dry weight per ha (kg/ha)
# leaf_area: total leaf blade area per plant (m2)
# LSA: leaf-to-soil area ratio, LA / crown_area (m2/m2)
# SLA: specific leaf area with petioles (m2/kg)
# LDMC: leaf dry matter content (mg/g)
# rooting_depth: maximal rooting depth (cm)
# rooting_depth_med: median rooting depth (cm)
# rooting_width: maximal rooting width (cm)
# nodule_score: categorical root nodule activity code (0, 2, 3)
# root_diameter: mean root diameter (mm)
# SRL: specific root length (m/g)
# RLD: root length density (cm/cm3)
# RWD: root weight density (g/cm3)
# root_impact_density: root impact density by soil depth layer (/dm2), in long table with depth_top and depth_bottom

## NEW VALUES
# crop: Arachis pintoi (perennial peanut cover crop)
# crop: Bidens pilosa (blackjack spontaneous weed)
# crop: Centrosema pascuorum (centurion cover crop)
# crop: Mucuna deeringiana (velvet bean relative cover crop)
# crop: Neonotonia wightii (perennial soybean cover crop)
# crop: Pueraria phaseoloides (tropical kudzu cover crop)


carob_script <- function(path) {

"
A dataset on above- and below-ground traits of 17 cover crops, two wild plant species and two banana cultivars, cultivated individually

This dataset describes 21 species of cover crops (17 sp.), wild plant species (2 sp.) and bananas (2 sp.), each repeated four times and cultivated individually under non-limiting conditions, on 16m² plots. Data were acquired at flowering (annuals with short cycle) or after six months of growth (other species/varieties). The traits and variables measured refer to whole plant (7 variables), leaves (21 variables), and roots (12 variables). This dataset is made available to enable comparisons between datasets, extended analysis and meta-analysis on cover crops
"

	issues <- "
	Nodule activity (Nod) uses codes 0, 2, 3 whose scale is undefined in variables.txt; kept as nodule_score.
"

	notes <- "
	Individual-plant RCBD trial of 21 species (1 plant per 16 m2 plot, 625 plants/ha) at CIRAD Neufchâteau, Guadeloupe (2013; Damour et al. 2020).
	Code P is Momordica charantia (mapped to bitter gourd); g/plant dry weights converted to kg/ha (* 0.625) with BMa in dmy_total and yield.
	LNC (%) is leaf N concentration (* 10 -> mg/g); 50 g urea/plant = 14.375 kg N/ha, rainfed, 0 P/K; coordinates from Damour et al. (2020).
	Planting date derived as harvest_date minus DAS; low creeping heights (7-9 cm) and single-plant biomass < 100 kg/ha are legitimate and kept.
	Not processed: data_CC_indiv_plant.txt: subsample leaf weights (DWb_we, DWp_we, DWleaf_we) and derived ratios (PBR, LMF*, LDMCps, SLA*, LAR*).
	Not processed: data_CC_indiv_plant_variables.txt (codebook).
"

	uri <- "doi:10.18167/DVN1/HIEXNF"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIRAD",
		publication = "doi:10.1016/j.dib.2020.105890",
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "crop;variety",
		response_vars = "yield;dmy_total;plant_height;leaf_N;rooting_depth",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 85,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "data_CC_indiv_plant.txt"]
	r <- read.delim(f, na.strings=c("NA", "na", ""), check.names=FALSE)
	names(r) <- make.unique(trimws(names(r)))
	r$esp <- trimws(r$esp)
	r <- r[!is.na(r$esp) & nzchar(r$esp), ]

	# Table 1 of Damour et al. (2020), doi:10.1016/j.dib.2020.105890; code P = Momordica charantia (spontaneous Cucurbitaceae)
	sp <- data.frame(
		esp = c("AP", "B925", "Bcav", "BD", "BP", "BR", "CCG", "CP", "CS", "CZ", "DL", "GS", "MD", "N", "NW", "P", "PN", "PP", "RC", "SG", "TP"),
		crop = c("Arachis pintoi", "banana", "banana", "brachiaria", "Bidens pilosa", "brachiaria", "pigeon pea",
			"Centrosema pascuorum", "crotalaria", "crotalaria", "lablab", "gliricidia", "Mucuna deeringiana",
			"cowpea", "Neonotonia wightii", "bitter gourd", "bahia grass", "Pueraria phaseoloides", "castor bean",
			"stylosanthes", "marigold"),
		variety = c("Arachis pintoi", "Cirad 925", "Cavendish", "Brachiaria decumbens", "Bidens pilosa",
			"Brachiaria ruziziensis", "Cajanus cajan Guadeloupe", "Centrosema pascuorum", "Crotalaria spectabilis",
			"Crotalaria zanzibarica", "Dolichos lablab", "Gliricidia sepium", "Mucuna deeringiana",
			"Vigna unguiculata David", "Neonotonia wightii", "Momordica charantia", "Paspalum notatum",
			"Pueraria phaseoloides", "Ricinus communis", "Stylosanthes guianensis", "Tagetes patula"),
		plant_role = c("cover crop", "banana", "banana", "cover crop", "spontaneous", "cover crop", "cover crop",
			"cover crop", "cover crop", "cover crop", "cover crop", "cover crop", "cover crop",
			"cover crop", "cover crop", "spontaneous", "cover crop", "cover crop", "cover crop",
			"cover crop", "cover crop")
	)
	r <- merge(r, sp, by="esp", all.x=TRUE)

	# 1 plant per 16 m2 plot: g/plant * (10000 / 16) / 1000 -> kg/ha
	to_ha <- 10000 / 16 / 1000
	collected <- as.Date(trimws(r$date), "%d/%m/%Y")
	das <- as.integer(r$DAS)
	block <- trimws(r$block)

	d <- data.frame(
		record_id = seq_len(nrow(r)),
		trial_id = "Neufchateau_2013",
		plot_id = paste(r$esp, block, sep="_"),
		rep = as.integer(sub("^B", "", block)),
		country = "Guadeloupe",
		location = "Neufchateau",
		# Coordinates from Damour et al. (2020): 16°05'N, 61°35'W
		latitude = 16 + 5/60,
		longitude = -(61 + 35/60),
		geo_from_source = TRUE,
		plot_area = 16,
		plant_density = 10000 / 16,
		crop = r$crop,
		variety = r$variety,
		plant_role = r$plant_role,
		treatment = r$variety,
		planting_date = as.character(collected - das),
		harvest_date = as.character(collected),
		harvest_days = das,
		plant_height = as.numeric(r$H),
		crown_width1 = as.numeric(r$W1),
		crown_width2 = as.numeric(r$W2),
		crown_area = as.numeric(r$A),
		dmy_stems = as.numeric(r$DWs) * to_ha,
		dmy_leaves = as.numeric(r$DWleaf) * to_ha,
		dmy_leaf_blade = as.numeric(r$DWb) * to_ha,
		dmy_petiole = as.numeric(r$DWp) * to_ha,
		dmy_total = as.numeric(r$BMa) * to_ha,
		yield = as.numeric(r$BMa) * to_ha,
		yield_part = "aboveground biomass",
		yield_moisture = 0,
		# LNC is leaf N concentration (%) -> * 10 for mg/g
		leaf_N = as.numeric(r$LNC) * 10,
		leaf_area = as.numeric(r$LA),
		LSA = as.numeric(r$LSA),
		SLA = as.numeric(r$SLA),
		LDMC = as.numeric(r$LDMC),
		rooting_depth = as.numeric(r$RDmax),
		rooting_depth_med = as.numeric(r$RDmed),
		rooting_width = as.numeric(r$RWmax),
		nodule_score = as.character(r$Nod),
		root_diameter = as.numeric(r$Diam),
		SRL = as.numeric(r$SRL),
		RLD = as.numeric(r$RLD),
		RWD = as.numeric(r$RWD),
		# 50 g urea (46% N) per plant on 16 m2 plot; no P or K applied
		fertilizer_used = TRUE,
		fertilizer_type = "urea",
		N_fertilizer = 50 * 0.46 * (10000 / 16) / 1000,
		P_fertilizer = 0,
		K_fertilizer = 0,
		irrigated = FALSE,
		on_farm = FALSE,
		is_survey = FALSE
	)

	dlong <- data.frame(
		record_id = rep(d$record_id, 4),
		depth_top = rep(c(0, 20, 40, 60), each = nrow(r)),
		depth_bottom = rep(c(20, 40, 60, 80), each = nrow(r)),
		root_impact_density = c(
			as.numeric(r[["RID0-20"]]),
			as.numeric(r[["RID20-40"]]),
			as.numeric(r[["RID40-60"]]),
			as.numeric(r[["RID60-80"]])
		)
	)
	dlong <- dlong[!is.na(dlong$root_impact_density), ]

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}
