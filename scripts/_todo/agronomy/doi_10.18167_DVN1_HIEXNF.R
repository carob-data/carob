# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# crown_width1, crown_width2: largest width of the crown, and the width perpendicular to it, cm
# crown_area: ground area covered by the crown, m2
# dmy_leaf_blades, dmy_petioles: dry matter of leaf blades and of petioles, kg/ha
# leaf_area: total leaf area of the plant, cm2/plant
# SLA: specific leaf area, with petioles, cm2/g
# LDMC: leaf dry matter content, mg/g
# root_depth, root_depth_median: maximum and median rooting depth, cm
# root_width: maximum rooting width, cm
# root_diameter: mean root diameter, mm
# specific_root_length: m/g
# root_length_density: cm/cm3
# root_weight_density: g/cm3
# nodule_score: 0 = no nodules to 3 = large and pink nodules
# root_impact_density: number of roots on the wall of the soil profile, per dm2

## NEW VALUES
# crop: blackjack (Bidens pilosa, wild species, spontaneous in banana fields)
# crop: perennial soybean (Neonotonia wightii, cover crop)


carob_script <- function(path) {

"
A dataset on above- and below-ground traits of 17 cover crops, two wild plant species and two banana cultivars, cultivated individually

This dataset describes 21 species of cover crops (17 sp.), wild plant species (2 sp.) and bananas (2 sp.), each repeated four times and cultivated individually under non-limiting conditions, on 16m² plots. Data were acquired at flowering (annuals with short cycle) or after six months of growth (other species/varieties). The traits and variables measured refer to whole plant (7 variables), leaves (21 variables), and roots (12 variables). This dataset is made available to enable comparisons between datasets, extended analysis and meta-analysis on cover crops
"

issues <- "
	Yields are of single plants, 625 per ha, without competition; they are not comparable to those of a crop stand.
"

notes <- "
	Single plants in plots of 16 m2, 4 per species, placed at random in 6 blocks (Damour et al. 2020).
	Coordinates, soil, fertilizer (50 g urea per plant), weeding and nodule scale are from the paper.
	Leaf N was measured on a pooled sample per species: the 4 plants have the same value.
	Crown area in the data is pi * W1 * W2, 4 times that of the ellipse; divided by 4.
	Species P is Momordica charantia (M in the paper).
	planting_date is the harvest date minus the days after sowing.

	NOT PROCESSED: weights of the well-exposed leaves (DWb_we, DWp_we, DWleaf_we).
	NOT PROCESSED: ratios that can be computed: PBR, LMF, LAR, LSA, and the other versions of SLA and LDMC.
"

	uri <- "doi:10.18167/DVN1/HIEXNF"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIRAD",
		publication = "doi:10.1016/j.dib.2020.105890",
		project = NA,
		design = "single-plant plots at random in 6 blocks; 4 plants per species",
		data_type = "experiment",
		treatment_vars = "crop;variety",
		response_vars = "dmy_total;plant_height;leaf_area;SLA;leaf_N;root_depth;specific_root_length",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 95
	)

	f <- ff[basename(ff) == "data_CC_indiv_plant.txt"]
	r <- read.delim(f, na.strings=c("na", ""))
	r <- r[!is.na(r$esp), ]     # empty rows

	## species, Table 1 in the paper
	sp <- read.csv(text="
esp,treatment,crop,variety
AP,Arachis pintoi,pinto peanut,
B925,Musa acuminata CIRAD 925,banana,CIRAD 925
Bcav,Musa acuminata Cavendish,banana,Cavendish
BD,Brachiaria decumbens,brachiaria,
BP,Bidens pilosa,blackjack,
BR,Brachiaria ruziziensis,brachiaria,
CCG,Cajanus cajan Guadeloupe,pigeon pea,Guadeloupe
CP,Centrosema pascuorum,centrosema,
CS,Crotalaria spectabilis,crotalaria,
CZ,Crotalaria zanzibarica,crotalaria,
DL,Lablab purpureus,lablab,
GS,Gliricidia sepium,gliricidia,
MD,Mucuna deeringiana,velvet bean,
N,Vigna unguiculata David,cowpea,David
NW,Neonotonia wightii,perennial soybean,
P,Momordica charantia,bitter gourd,
PN,Paspalum notatum,bahia grass,
PP,Pueraria phaseoloides,neustanthus,
RC,Ricinus communis,castor bean,
SG,Stylosanthes guianensis,stylosanthes,
TP,Tagetes patula,marigold,
", na.strings="")

	harvest <- as.Date(r$date, "%d/%m/%Y")
	ha <- 625 / 1000    # g/plant to kg/ha, one plant per 16 m2

	d <- data.frame(
		record_id = 1:nrow(r),
		trial_id = "Neufchateau_2013",
		plot_id = paste(r$esp, r$block, sep="_"),
		rep = as.integer(sub("B", "", r$block)),
		esp = r$esp,
		planting_date = as.character(harvest - r$DAS),
		harvest_date = as.character(harvest),
		plant_height = r$H,
		crown_width1 = r$W1,
		crown_width2 = r$W2,
		crown_area = r$A / 4,
		dmy_stems = r$DWs * ha,
		dmy_leaves = r$DWleaf * ha,
		dmy_leaf_blades = r$DWb * ha,
		dmy_petioles = r$DWp * ha,
		dmy_total = r$BMa * ha,
		yield = r$BMa * ha,
		leaf_N = r$LNC * 10,           # % to mg/g
		leaf_area = r$LA * 10000,      # m2 to cm2
		SLA = r$SLA * 10,              # m2/kg to cm2/g
		LDMC = r$LDMC,
		root_depth = r$RDmax,
		root_depth_median = r$RDmed,
		root_width = r$RWmax,
		root_diameter = r$Diam,
		specific_root_length = r$SRL,
		root_length_density = r$RLD,
		root_weight_density = r$RWD,
		nodule_score = r$Nod
	)
	d <- merge(d, sp, by="esp", all.x=TRUE)
	d$esp <- NULL

	d$yield_part <- "aboveground biomass"
	d$yield_moisture <- 0
	d$plot_area <- 16
	d$plant_density <- 625
	d$fertilizer_used <- TRUE
	d$fertilizer_type <- "urea"
	d$fertilizer_amount <- 50 * ha
	d$N_fertilizer <- 50 * ha * 0.46
	d$P_fertilizer <- 0
	d$K_fertilizer <- 0
	d$weeding_done <- TRUE
	d$irrigated <- FALSE

	d$country <- "Guadeloupe"
	d$adm1 <- "Basse-Terre"
	d$adm2 <- "Capesterre-Belle-Eau"
	d$location <- "Neufchâteau"
	# 16°05'N, 61°35'W in the paper
	d$latitude <- 16.0833
	d$longitude <- -61.5833
	d$geo_from_source <- TRUE
	d$soil_type <- "Andosol"
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	long <- data.frame(
		record_id = 1:nrow(r),
		depth_top = rep(c(0, 20, 40, 60), each=nrow(r)),
		depth_bottom = rep(c(20, 40, 60, 80), each=nrow(r)),
		root_impact_density = c(r$RID0.20, r$RID20.40, r$RID40.60, r$RID60.80)
	)
	long <- long[!is.na(long$root_impact_density), ]
	long <- merge(d[, c("record_id", "trial_id", "plot_id")], long, by="record_id")

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
