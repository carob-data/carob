# R script for "carob"
# license: GPL (>=3)

## NOTES
# Paper (found by search; same title as the dataset): Badu-Apraku et al. 2021, Agronomy 11:1371, doi:10.3390/agronomy11071371.
# 190 diallel single crosses of 20 early provitamin A inbreds + 6 hybrid checks; 14 x 14 incomplete blocks, 2 reps; 13 environments.
# Drought (Ikenne), low N (Mokwa), Striga-infested (Mokwa, Abuja) and optimal (Ikenne, Mokwa, Kadawa, Abuja, Bagauda), 2016-2017.
# data_dictionary_gene_action.csv is the codebook; used for comments only. Striga counts and ratings are in the long table.

## ISSUES
# 502 records in 237 groups have all 22 traits identical to another plot: all set NA, rows kept.
#   155 groups: other entries in the same trial; 50: same entry in the other rep; 32: same plot in another environment.
#   Members share 18-20 non-missing values, including yield and Striga counts, so they are copies, not chance matches.
# YIELD recomputes from FWT with plot areas of 2.04-3.3 m2 (paper: 3 m x 0.75 m = 2.25 m2); kept as reported.
# Optimal, Striga and drought 2016 yields assume 80% shelling (from ear weight); low-N 2016 and drought 2017 use FWT as grain weight.
# 64 plots with yield 0, no FWT, and ears harvested or no ear count: set NA (weight not recorded?). Check.
# Likely data errors, kept: MOIST 0 (2 plots), stay-green 0 (5), ear aspect 0 (1), ear rot > ears (3), 9 yields without FWT.
# Days to silking < days to 50% tasselling on 52 plots; ASI is |DY_SK - ND50PerTas|. Kept as labelled.
# Husk cover is 1-9 in the data (paper: 1-5), and mostly 1-3 at Kadawa and Bagauda; kept as reported.
# Data "Male" code is the first parent of the pedigree; male_parent and female_parent follow the data, not the usual female x male order.
# Abstract lists low N at Mokwa and Ile-Ife; data and Methods have Mokwa only.
# Drought: "60 kg P/ha and 60 kg K/ha" taken as elements, as written; may be P2O5 and K2O.
# Low N: N applied "to bring total available N to 30 kg/ha" and "60 kg/ha" SSP and KCl (product or oxide): N, P, K left NA.
# Optimal: "60 kg/ha each of N, P and K", element or oxide unclear: P and K left NA.
# Drought trials were in the 2016/17 and 2017/18 dry seasons; planting_date is the data year (2016, 2017), month unknown.
# Kadawa and Bagauda coordinates are not in the paper (taken from other papers); adm2 of Ikenne and Kadawa not checked in GADM (server down).
# Planting and harvest dates not reported (year only); irrigated not stated except for the drought trials; left NA.

## NEW VARIABLES
# ear_plant: ears per plant (ears harvested / plants harvested), ratio (checked: cob_density = per ha; tiller_number; ear_aspect)
# grain_moisture: grain moisture at harvest, % (checked: yield_moisture = moisture of the reported yield; storage_moisture, unclear for grain)
# stay_green: stay-green score at 70 DAP, 1 = almost all leaves green, 9 = virtually all dead (checked: green, senescence, leaf, death, aspect)

## NOT PROCESSED
# RLSTAT, SLSTAT: sqrt(% + 1) transformations of RL_PERC and SL_PERC. STRCO1, STRCO2: ln(count + 1) of the Striga counts.
# RL, SL (counts per plot): RL_PERC = 100 RL / PLST and SL_PERC = 100 SL / PL_HARV, both stored as root_lodging, stalk_lodging.
# PL_HARV (plants harvested per plot; 114 on one plot): recoverable as cob_density / ear_plant. FWT (ear or grain weight, kg per plot; codebook says g): used to compute yield.
# Male, Female (parent codes 1-20): follow from the pedigree.
# Drought irrigation "17 mm of water each week for the first three weeks", withdrawn at 25 DAP (paper): total unclear (checked: irrigation_amount).
# Parent inbred reaction to drought and Striga and provitamin A content (paper Table 1): traits of the parents, not the hybrids.
# Provitamin A of 13 hybrids grown in 2018 (paper): not in the dataset. Herbicide rate 5 L/ha of product: concentration not given.


carob_script <- function(path) {

"
Phenotypic data of Gene Action, Heterotic Patterns, and Inter-Trait Relationships of Early Maturing Pro-Vitamin a Maize Inbred Lines and Performance of Testcrosses under Contrasting Environments

Vitamin A deficiency is the leading cause of night blindness, total blindness, maternal and childhood mortality in developing countries. Drought, low soil nitrogen and Striga hermonthica parasitism are major constraints to maize production in sub-Saharan Africa (SSA). Thus, the development of multiple stress tolerant maize varieties with elevated levels of PVA is an economically feasible approach to simultaneously tackle malnutrition and food insecurity in SSA. The objectives of this study were to determine the gene action modulating the inheritance of grain yield and other traits, group the inbred lines, investigate inter-trait relationships among grain yield and other traits and assess the performance and stability of single-cross hybrids derived from a set of inbred lines under stress and non-stress environments. One hundred and ninety diallel crosses plus six hybrid checks were evaluated under managed drought at Ikenne during the 2016/17 and 2017/18 dry seasons, low soil N conditions at Mokwa and Ile-Ife, Striga infestation at Abuja and Mokwa, and optimal management conditions at Ikenne, Kadawa, Abuja, Bagauda and Mokwa during the 2016 and 2017 growing seasons. Both additive and non-additive gene actions were prominent in the inheritance of grain yield and other measured traits under stress and optimal management conditions. However, additive gene action was preponderant over the non-additive. The PVA inbreds were classified into three heterotic groups with TZEI 25 and TZEIOR 164 identified as inbred testers for heterotic groups 2 and 3, respectively. Plant and ear heights, ears per plant, plant and ear aspects were identified as reliable secondary traits for genetic enhancement of grain yield under both stress and non-stress conditions. Hybrids TZEIOR 4 x TZEIOR 158 and TZEIOR 119 × TZEIOR 158 were outstanding in performance and should be tested extensively for possible commercialization to combat malnutrition and food insecurity in SSA.
"

	uri <- "doi:10.25502/9t32-8p46/d"
	group <- "varieties_maize"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = "doi:10.3390/agronomy11071371",
		project = "Stress Tolerant Maize for Africa (STMA)",
		design = "14 x 14 randomized incomplete blocks, 2 replicates; single-row plots 3 m x 0.75 m",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;plant_density;cob_density;ear_plant;anthesis_days;silking_days;asi;plant_height;ear_height;root_lodging;stalk_lodging;husk;aspect;ear_aspect;disease_incidence;grain_moisture;stay_green;weed_density;weed_severity",
		notes = NA,
		carob_contributor = "Stella Muthoni",
		carob_date = "2026-12-08",
		carob_completion = 95,
		carob_effort = 0.3,
		carob_LLM = "claude-opus-5-5"
	)

	f1 <- ff[basename(ff) == "gene-action-and-heterotic-pettern-and-inter-trait-relationship.csv"]

	r1 <- read.csv(f1, na.strings="")    # one row per plot; 13 environments (Year x Loc x Condition) x 196 entries x 2 reps

	## records whose 22 measured values all equal another plot's (other rep, other entry, or the same plot in another environment):
	## copies; the original cannot be told apart, so all members are set NA
	traits <- c("Grain_yield_ha_Kgha", "PLST", "ND50PerTas", "DY_SK", "ASI", "PLHT", "E_HT", "RL", "SL", "HC", "PL_ASP", "PL_HARV", "FWT", "E_HARV", "E_ASP", "E_rot", "MOIST", "Stay_green_characteristics", "RAT1", "RAT2", "Stria_emergence_count_at_8WAP", "Stria_emergence_count_at_10WAP")
	tkey <- apply(r1[, traits], 1, paste, collapse="_")
	copied <- duplicated(tkey) | duplicated(tkey, fromLast=TRUE)

	## d1: plots, from r1
	cond <- c("Optimum"="optimal", "Drought"="drought", "Low N"="lowN", "Striga-infested"="striga")[r1$Condition]
	tid <- paste(r1$Loc, r1$Year, cond, sep="_")
	ped <- gsub(" +", " ", trimws(sub("^Check [0-9] - ", "", r1$Pedigree)))   # without the "Check n - " prefix; "TZEI  129" has a double space
	ischeck <- grepl("^Check", r1$Pedigree)
	parea <- 3 * 0.75                                                # m2; single-row plots 3 m long, rows 0.75 m apart (paper)
	d1 <- data.frame(
		record_id = r1$ID,
		trial_id = tid,
		location = r1$Loc,
		planting_date = as.character(r1$Year),                       # year only (codebook: trial year)
		rep = as.integer(r1$Rep),
		block_id = as.character(r1$Block),
		plot_id = paste(tid, r1$Plot, sep="_"),
		variety_code = as.character(r1$Entry),                       # entry number
		variety = ped,
		variety_pedigree = ped,
		male_parent = ifelse(ischeck, NA, sub(" x .*", "", ped)),     # data code "Male" (1-19) is the first parent of the pedigree; checks have no codes
		female_parent = ifelse(ischeck, NA, sub(".* x ", "", ped)),   # data code "Female" (2-20) is the second parent
		yield = r1$Grain_yield_ha_Kgha,                              # kg/ha at 15% moisture (paper; recomputed from FWT and MOIST)
		plant_density = r1$PLST / parea * 10000,                     # plant stand per plot (codebook) -> plants/ha
		cob_density = r1$E_HARV / parea * 10000,                     # ears harvested per plot (codebook) -> ears/ha
		ear_plant = r1$EPP,                                          # = E_HARV / PL_HARV (recomputed)
		anthesis_days = r1$ND50PerTas,                               # codebook: days to 50% tasselling; paper: days to 50% pollen shed
		silking_days = r1$DY_SK,                                     # days from planting to 50% silk extrusion (paper)
		asi = r1$ASI,                                                # as reported; = |DY_SK - ND50PerTas|
		plant_height = r1$PLHT,                                      # cm, base to first tassel branch (codebook)
		ear_height = r1$E_HT,                                        # cm, base to node of the upper ear (paper)
		root_lodging = r1$RL_PERC,                                   # % plants leaning > 30 degrees (paper); = 100 RL / PLST
		stalk_lodging = r1$SL_PERC,                                  # % plants broken at or below the ear node (paper); = 100 SL / PL_HARV
		husk = r1$HC,                                                # paper: 1 = husks tight and extended beyond the ear tip, 5 = ear tips exposed
		aspect = r1$PL_ASP,                                          # plant aspect: 1 = excellent, 9 = poor plant type (paper); not scored under Striga
		ear_aspect = r1$E_ASP,                                       # 1 = clean, uniform, large, well-filled ears, 9 = undesirable ears (paper)
		disease_incidence = ifelse(r1$E_HARV > 0, 100 * r1$E_rot / r1$E_HARV, NA),   # % of harvested ears with rot; E_rot is a count (values <= E_HARV)
		grain_moisture = r1$MOIST,                                   # % of shelled grain at harvest (paper)
		stay_green = r1$Stay_green_characteristics                   # at 70 DAP, drought and low N only (paper)
	)
	measured <- c("yield", "plant_density", "cob_density", "ear_plant", "anthesis_days", "silking_days", "asi", "plant_height", "ear_height", "root_lodging", "stalk_lodging", "husk", "aspect", "ear_aspect", "disease_incidence", "grain_moisture", "stay_green")
	d1[copied, measured] <- NA
	# yield 0 without field weight: weight not recorded where ears were harvested (or ear count missing); 0 kept where no ears were harvested
	norecord <- is.na(r1$FWT) & (is.na(r1$E_HARV) | r1$E_HARV > 0)
	d1$yield[norecord] <- NA
	d1$ear_plant[is.na(r1$E_HARV)] <- NA                            # EPP is 0 on 7 Ikenne 2017 plots without an ear count
	d1$disease <- "ear rot"
	d1$disease_incidence <- as.character(round(d1$disease_incidence, 1))   # terminag type is character
	d1$root_lodging <- as.character(round(d1$root_lodging, 1))
	d1$stalk_lodging <- as.character(round(d1$stalk_lodging, 1))
	d1$husk <- as.character(d1$husk)
	d1$treatment <- d1$variety
	d1$variety_type <- ifelse(grepl("Pop", d1$variety), "top-cross hybrid", "single-cross hybrid")   # population x inbred = top cross
	d1$variety_traits <- "early maturity; provitamin A"                                              # paper
	d1$variety_traits[ischeck] <- "hybrid check"                                                     # "Check n" in the data; paper: six hybrid checks
	pvacheck <- d1$variety == "TZEI 124 x TZEI 25"
	d1$variety_traits[pvacheck] <- "hybrid check; provitamin A commercial hybrid"                    # paper (Discussion)
	d1$crop <- "maize"
	d1$yield_part <- "grain"
	d1$yield_moisture <- 15                                          # grain weight adjusted to 15% moisture (paper)
	d1$yield_isfresh <- FALSE
	d1$is_survey <- FALSE
	d1$plot_length <- 3                                              # paper
	d1$plot_width <- 0.75
	d1$plot_area <- parea
	d1$row_spacing <- 75                                             # cm (paper)
	d1$plant_spacing <- 40                                           # cm; 3 seeds per hill, thinned to 2 (paper)

	## management by condition (paper, section 2.3)
	drought <- cond == "drought"
	lown <- cond == "lowN"
	striga <- cond == "striga"
	optimal <- cond == "optimal"
	ikenne <- d1$location == "Ikenne"
	d1$on_farm <- FALSE                                              # IITA, IAR and other research stations
	d1$season <- ifelse(drought, "dry", NA)                          # 2016/17 and 2017/18 dry seasons; other trials "growing season"
	d1$irrigated <- ifelse(drought, TRUE, NA)                        # sprinkler irrigation until drought was imposed at 25 DAP (paper)
	d1$irrigation_method <- ifelse(drought, "sprinkler", NA)
	d1$stress <- NA
	d1$stress[drought] <- "drought"                                  # managed drought: irrigation withdrawn from 25 DAP to maturity
	d1$stress[lown] <- "nitrogen deficiency"                         # field depleted of N by years of maize with biomass removal
	d1$stress[striga] <- "striga"
	d1$striga_trial <- striga
	d1$striga_infected <- striga                                     # artificially infested with S. hermonthica seed (paper)
	d1$N_fertilizer <- as.numeric(NA)
	d1$P_fertilizer <- as.numeric(NA)
	d1$K_fertilizer <- as.numeric(NA)
	d1$N_splits <- as.integer(NA)
	d1$fertilizer_type <- NA
	d1$fertilizer_dap <- NA
	# drought: "60 kg N/ha, 60 kg P/ha and 60 kg K/ha" at planting, plus 60 kg N/ha top-dressed at 4 WAP
	d1$N_fertilizer[drought] <- 60 + 60
	d1$P_fertilizer[drought] <- 60                                   # as written (element)
	d1$K_fertilizer[drought] <- 60
	d1$N_splits[drought] <- 2L
	d1$fertilizer_dap[drought] <- "0;28"
	# low N: N "to bring the total available N to 30 kg N/ha at 2 WAP"; "60 kg/ha" of SSP (P2O5) and muriate of potash (K2O)
	d1$fertilizer_type[lown] <- "unknown;SSP;KCl"                    # N product not named
	d1$fertilizer_dap[lown] <- "14"
	# Striga: 30 kg/ha each of N, P and K as NPK 15-15-15 at about 21-25 DAP; equal amounts of all three imply oxides (15-15-15 is N-P2O5-K2O)
	d1$N_fertilizer[striga] <- 30
	d1$P_fertilizer[striga] <- 30 / 2.29
	d1$K_fertilizer[striga] <- 30 / 1.2051
	d1$fertilizer_type[striga] <- "NPK"
	# optimal: 60 kg/ha each of N, P and K at 2 WAP plus 30 kg N/ha top-dressed at 4 WAP (P and K element or oxide unclear)
	d1$N_fertilizer[optimal] <- 60 + 30
	d1$N_splits[optimal] <- 2L
	d1$fertilizer_dap[optimal] <- "14;28"
	# atrazine pre- and gramoxone post-emergence in all trials except under Striga, where weeds other than Striga were hand-pulled
	d1$herbicide_used <- !striga
	d1$herbicide_product <- ifelse(striga, NA, "atrazine;paraquat dichloride")
	d1$herbicide_times <- ifelse(striga, 0L, 2L)
	d1$weeding_done <- ifelse(striga, TRUE, NA)
	d1$weeding_method <- ifelse(striga, "manual", NA)
	d1$harvest_date <- as.character(NA)                              # not reported

	## d1long: Striga counts and damage ratings at 8 and 10 WAP, from r1 (Striga-infested trials only)
	d1long <- data.frame(
		record_id = rep(r1$ID, 2),
		DAP = rep(c(56L, 70L), each=nrow(r1)),                       # 8 and 10 WAP (codebook); the paper also says "50 and 70 DAP"
		weed_species = "Striga hermonthica",                         # paper
		weed_density = c(r1$Stria_emergence_count_at_8WAP, r1$Stria_emergence_count_at_10WAP) / parea * 10000,   # emerged Striga plants per plot -> plants/ha
		weed_severity = as.character(c(r1$RAT1, r1$RAT2)),           # 1 = no damage, normal growth; 9 = collapse or death of the maize plant (paper)
		severity_scale = "1-9"
	)
	d1long <- d1long[!rep(copied, 2), ]
	d1long <- d1long[!(is.na(d1long$weed_density) & is.na(d1long$weed_severity)), ]

	## site coordinates and elevation
	# Ikenne, Mokwa, Abuja: paper (degrees and minutes). Bagauda: Badu-Apraku and Akinwale 2019, CRC 47(3), doi:10.1556/0806.47.2019.25.
	# Kadawa: IAR irrigation research station, 11 deg 39 N, 8 deg 27 E, 500 m (abstract of Onyibe 2005, JARTS 106(2), https://jarts.info/index.php/jarts/article/download/93/86;
	# its Methods give 8 deg 15 E). adm1 and adm2 of Mokwa, Abuja and Bagauda as in GADM 4.1 for these points (earlier carob scripts)
	geo <- data.frame(
		location = c("Ikenne", "Mokwa", "Abuja", "Kadawa", "Bagauda"),
		country = "Nigeria",
		adm1 = c("Ogun", "Niger", "Federal Capital Territory", "Kano", "Kano"),
		adm2 = c("Ikenne", "Mokwa", "Bwari", "Garun Mallam", "Tofa"),   # Ikenne, Garun Mallam: LGA of the station, not checked in GADM
		longitude = c(3 + 42/60, 5 + 4/60, 7 + 20/60, 8 + 27/60, 8 + 22/60),
		latitude = c(6 + 53/60, 9 + 18/60, 9 + 16/60, 11 + 39/60, 12),
		elevation = c(60, 457, 300, 500, 580),
		geo_from_source = c(TRUE, TRUE, TRUE, FALSE, FALSE),
		geo_uncertainty = c(NA, NA, NA, 2000, 1000),                 # research stations; exact fields unknown
		geo_source = c(NA, NA, NA, "Onyibe 2005, JARTS 106(2), IAR Kadawa station", "Badu-Apraku and Akinwale 2019, CRC 47(3)")
	)

	d <- merge(d1, geo, by="location", all.x=TRUE)
	d <- d[order(d$record_id), ]
	long <- d1long
	carobiner::write_files(path, meta, d, long=long)
}
