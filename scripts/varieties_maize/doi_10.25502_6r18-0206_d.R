# R script for "carob"
# license: GPL (>=3)

## NOTES
# Paper (its data statement cites this dataset): Obeng-Bio et al. 2020, BMC Genetics, doi:10.1186/s12863-020-00887-7.
# 96 NC II single crosses + 4 hybrid checks; 10 x 10 alpha lattice, 2 reps; 30 kg N/ha; Ile-Ife, Mokwa 2016-2017.
# The paper's optimal-N trials are a separate dataset (doi:10.25502/tenz-sh65/d), not processed here.
# column_metadata.csv is the codebook; used for comments only.

## ISSUES
# 60 records (29 groups) identical to another plot. Mokwa 2016 is in 26 groups (with Ile-Ife 2016 at the same plot number, or Mokwa 2017):
#   taken as the copy and set NA; groups without Mokwa 2016 (within one site) all set NA; rows kept.
# 2017 root lodging % not derivable on 76 plots with RL > 0 and SL = 0; left NA.
# Husk scores mostly 1-2.5 at Ile-Ife 2016 but 5-9 at Mokwa 2016; kept.
# Likely data errors, kept: ASI sign lost (2 plots), EPP 0 with yield (6 plots), yield 12388 kg/ha.
# P and K "60 kg/ha each" (paper) may be elements or oxides; P and K left NA.
# Basal fertilizer date not given ("after thinning"), top dressing at 4 WAP; fertilizer_dap left NA.
# Soil N, P, K given once per site, year not stated; applied to both years. Soil P looks too high.
# rotten_cob_density assumes the whole 3 m2 plot was harvested. Check.
# Planting and harvest dates not reported (year only); on_farm and irrigated not stated; left NA.

## NEW VARIABLES
# ear_plant: ears per plant (ears / plants in the plot), ratio (checked: cob_density = per ha; ear_aspect)
# stay_green: stay-green score at 70 DAP, 1-9 (checked: senescence, green, leaf_*, aspect)
# rotten_cob_density: ears with rot, cobs/ha (checked: disease_incidence = %, needs ears harvested; cob_density)

## NOT PROCESSED
# RLSTAT, SLSTAT, EROTSTAT: sqrt(x+1) transformations (EROTSTAT inconsistent with EROT in 2016).
# SET (NC II set 1-6): follows from female_parent and male_parent.
# RL counts on the 76 plots of 2017 where root lodging % cannot be derived.
# Herbicide rate 5 l/ha of product (paper): herbicide_amount is kg a.i./ha, concentrations not given.


carob_script <- function(path) {

"
Phenotypic data of 70 early PVA-QPM maize hybrids evaluated under low N conditions at Ile Ife and Mokwa, 2016 & 2017

Stress Tolerant Maize for Africa for Improved Livelihoods
"

	uri <- "doi:10.25502/6r18-0206/d"
	group <- "varieties_maize"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;CSIR;UGHA;CRIG;ITRA",
		publication = "doi:10.1186/s12863-020-00887-7",
		project = "Stress Tolerant Maize for Africa (STMA) Phase II",
		design = "10 x 10 alpha lattice, 2 replicates; single-row plots 4 m x 0.75 m",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;anthesis_days;silking_days;asi;plant_height;ear_height;root_lodging;stalk_lodging;husk;aspect;ear_aspect;ear_plant;rotten_cob_density;stay_green",
		notes = NA,
		carob_contributor = "Stella Muthoni",
		carob_date = "2026-12-07",
		carob_completion = 95,
		carob_effort = 0.25,
		carob_LLM = "claude-opus-5-5"
	)

	f1 <- ff[basename(ff) == "low-n-hybrid_datasets_ile-ife-mokwa_2016-2017.csv"]

	r1 <- read.csv(f1, na.strings="")    # one row per plot; 4 environments (LOCATION x YEAR), 100 entries x 2 reps each

	## d1: plots, from r1
	ped <- trimws(sub("^Check [0-9] - ", "", r1$PEDIGREE))           # pedigree without the "Check n - " prefix; trailing spaces on 4 entries
	parea <- 4 * 0.75                                                # m2; single-row plot 4 m long, rows 0.75 m apart (paper)
	# root lodging %: 2016 RLSTAT = sqrt(% + 1); 2017 RLSTAT = sqrt(count + 1), so % from RL and plants harvested (SL / SLPERC)
	y16 <- r1$YEAR == 2016
	rlperc <- ifelse(y16, r1$RLSTAT^2 - 1, ifelse(r1$RL == 0, 0, 100 * r1$RL / (100 * r1$SL / r1$SLPERC)))
	d1 <- data.frame(
		record_id = r1$SN,
		trial_id = paste(r1$LOCATION, r1$YEAR, sep="_"),
		location = r1$LOCATION,
		planting_date = as.character(r1$YEAR),                       # year only; codebook: YEAR 2016 and 2017
		rep = as.integer(r1$REP),
		block_id = as.character(r1$BLOCK),
		plot_id = paste(r1$LOCATION, r1$YEAR, r1$PLOT, sep="_"),
		variety_code = as.character(r1$ENTRY),                       # entry number (codebook: ENTRY, genotypes)
		variety = ped,
		variety_pedigree = ped,
		female_parent = trimws(sub(" x .*", "", ped)),
		male_parent = trimws(sub(".* x ", "", ped)),
		yield = r1$YIELD,                                            # kg/ha, from grain weight at 15% moisture (paper)
		anthesis_days = r1$POLLEN,                                   # days to 50% anthesis
		silking_days = r1$DYSK,                                      # days to 50% silking
		asi = r1$ASI,                                                # as reported; equals |DYSK - POLLEN| on 2 plots with negative difference
		plant_height = r1$PLHT,                                      # cm, to first tassel branch, mean of 10 plants (codebook)
		ear_height = r1$EHT,                                         # cm, to upper ear node, mean of 10 plants (codebook)
		root_lodging = round(rlperc, 1),                             # % of harvested plants leaning > 30 degrees (codebook: RL); RL itself is a count
		stalk_lodging = r1$SLPERC,                                   # % of harvested plants broken at or below the upper ear node (codebook)
		husk = r1$HUSK,                                              # 1 = husks tight and extended beyond the ear tip, 9 = ear tips exposed (codebook)
		aspect = r1$PASP,                                            # plant aspect: 1 = excellent overall appeal, 9 = extremely poor (codebook)
		ear_aspect = r1$EASP,                                        # 1 = excellent ears, 9 = only one or no grain on a single ear (codebook)
		ear_plant = r1$EPP,                                          # ears harvested / plants in the plot (codebook, paper)
		rotten_cob_density = r1$EROT / parea * 10000,                # ears with rot per plot (codebook) -> per ha
		stay_green = r1$STGR                                         # 1 = 0-10%, 9 = 81-100% dead leaf area (codebook), at 70 DAP (paper)
	)
	# records whose measured values all equal another plot's (yield equal to < 0.1 kg/ha): copies.
	# Mokwa 2016 is the copy where it is in the group; otherwise the original cannot be told apart and all are set to NA
	traits <- c("YIELD", "POLLEN", "DYSK", "ASI", "PLHT", "EHT", "RL", "SL", "SLPERC", "HUSK", "PASP", "EASP", "EROT", "EPP", "STGR")
	tkey <- apply(round(r1[, traits], 1), 1, paste, collapse="_")
	m16 <- r1$LOCATION == "Mokwa" & r1$YEAR == 2016
	copied <- duplicated(tkey) | duplicated(tkey, fromLast=TRUE)
	copied <- copied & (m16 | !ave(m16, tkey, FUN=any))
	measured <- c("yield", "anthesis_days", "silking_days", "asi", "plant_height", "ear_height", "root_lodging", "stalk_lodging", "husk", "aspect", "ear_aspect", "ear_plant", "rotten_cob_density", "stay_green")
	d1[copied, measured] <- NA
	d1$root_lodging <- as.character(d1$root_lodging)                 # terminag type is character
	d1$stalk_lodging <- as.character(d1$stalk_lodging)
	d1$husk <- as.character(d1$husk)
	d1$variety_type <- ifelse(grepl("Pop", d1$variety), "top-cross hybrid", "single-cross hybrid")   # population x inbred = top cross
	d1$variety_traits <- "early maturity; provitamin A; quality protein maize"                         # paper
	d1$variety_traits[grepl("^Check", r1$PEDIGREE)] <- "commercial hybrid check"                                        # paper: released in Nigeria, Ghana and Mali
	check1 <- d1$variety == "TZEIOR 127 x TZEIOR 57"
	d1$variety_traits[check1] <- "hybrid check, not released"                                         # paper
	d1$treatment <- d1$variety
	d1$crop <- "maize"
	d1$yield_part <- "grain"
	d1$yield_moisture <- 15                                          # grain weight adjusted to 15% moisture (paper)
	d1$yield_isfresh <- FALSE
	d1$on_farm <- NA                                                 # not stated in the paper
	d1$is_survey <- FALSE
	d1$irrigated <- NA                                               # not stated in the paper
	d1$stress <- "nitrogen deficiency"                               # fields depleted of N by years of maize without N and biomass removal (paper)
	d1$plot_length <- 4                                              # paper
	d1$plot_width <- 0.75
	d1$plot_area <- parea
	d1$row_spacing <- 75                                             # 0.75 m between rows (paper)
	d1$plant_spacing <- 40                                           # 0.4 m between hills (paper)
	d1$plant_density <- 66666                                        # two plants per hill, "about 66,666 plants per hectare" (paper; target, not counted)
	d1$N_fertilizer <- 30                                            # 15 kg/ha N as urea after thinning + 15 kg/ha N as urea at 4 WAP (paper)
	d1$N_splits <- 2L
	d1$P_fertilizer <- as.numeric(NA)                                # paper does not say whether the 60 kg/ha of P and K are elements or oxides
	d1$K_fertilizer <- as.numeric(NA)
	d1$fertilizer_type <- "urea;SSP;KCl"                             # urea, single superphosphate and muriate of potash (paper)
	d1$herbicide_used <- TRUE
	d1$herbicide_product <- "atrazine;metolachlor;paraquat dichloride"   # pre-emergence primextra (atrazine + metolachlor), post-emergence paraquat (paper)
	d1$herbicide_times <- 2L                                         # one pre- and one post-emergence application (paper)
	d1$weeding_done <- TRUE                                          # manual weeding "intermittently" (paper)
	d1$weeding_method <- "manual"
	d1$harvest_date <- as.character(NA)                              # not reported

	## site coordinates, elevation, soil type and soil N, P, K (0-15 cm, Kjeldahl digestion, g/kg in the paper) of the low-N fields, from the paper
	# adm1, adm2 from GADM 4.1 for these points
	geo <- data.frame(
		location = c("Ile-Ife", "Mokwa"),
		country = "Nigeria",
		adm1 = c("Osun", "Niger"),
		adm2 = c("Ife North", "Mokwa"),
		longitude = c(4 + 33/60, 5 + 4/60),
		latitude = c(7 + 28/60, 9 + 18/60),
		elevation = c(244, 457),
		geo_from_source = TRUE,
		soil_type = c("Alfisol", "Luvisol"),
		depth_top = 0,
		depth_bottom = 15,
		soil_N_total = c(0.084, 0.085) * 1000,                       # g/kg -> mg/kg
		soil_P_total = c(2.05, 6.32) * 1000,
		soil_K_total = c(0.358, 0.20) * 1000
	)

	d <- merge(d1, geo, by="location", all.x=TRUE)
	d <- d[order(d$record_id), ]
	carobiner::write_files(path, meta, d)
}
