# R script for "carob"
# license: GPL (>=3)

## NOTES
# Paper (found by search; its data statement cites this dataset): Okunlola et al. 2022, G3, doi:10.1093/g3journal/jkac237.
# 169 extra-early QPM inbred lines, 13 x 13 lattice, 2 reps, Striga-infested; Mokwa 2019, 2020 and Abuja 2020.
# Striga counts (log10(count+1) in the data) back-transformed and stored per ha in the long table.
# column_metadata.csv is the codebook; used for comments only. Striga is treated as a weed (weed_density, weed_severity).
# Planting and harvest dates not reported (year only); on_farm, irrigated and yield moisture not stated; left NA.

## ISSUES
# Data label TZEEQI 7, 11, 60, 134, 294, 321 as "Check"; paper calls 4 of them testers (described in variety_traits).
# Fertilizer "about 30 kg/ha", split at 21 and 35 DAP, without nutrient or product; N, P, K left NA.

## NEW VARIABLES
# ear_plant: ears per plant (ears / plants in the plot), ratio

## NOT PROCESSED
# Striga infestation (about 5000 germinable S. hermonthica seeds per hill, paper): no terminag term.
# Striga damage rating at 8 WAP and broad-sense heritabilities (paper): not in the data / summary statistics.


carob_script <- function(path) {

"
Phenotypic data of 169 extra-early maturing quality protein maize  evaluated under Striga conditions across 3 environments, 2019-2020

Phenotypic data of 169 extra-early maturing quality protein maize  evaluated under Striga conditions across 3 environments, 2019-2020
"

	uri <- "doi:10.25502/14yp-5w46/d"
	group <- "varieties_maize"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = "doi:10.1093/g3journal/jkac237",
		project = "Stress Tolerant Maize for Africa (STMA) Phase II",
		design = "13 x 13 lattice, 2 replicates; single-row plots 3 m x 0.75 m",
		data_type = "experiment",
		treatment_vars = "variety_pedigree",
		response_vars = "yield;ear_aspect;ear_plant;weed_severity;weed_density",
		notes = NA,
		carob_contributor = "Stella Muthoni",
		carob_date = "2026-12-07",
		carob_completion = 100,
		carob_effort = 0.5,
		carob_LLM = "claude-opus-5-5"
	)

	f1 <- ff[basename(ff) == "phenotypic-data.csv"]

	r1 <- read.csv(f1, na.strings="")    # one row per plot; Loc = location code + year (ABJI20, MKWI19, MKWI20)

	## d1: plots, from r1
	# location name from the first letters of the Loc code
	site <- c(ABJ="Abuja", MKW="Mokwa")[substr(r1$Loc, 1, 3)]

	d1 <- data.frame(
		record_id = r1$ID,
		trial_id = r1$Loc,
		location = site,
		planting_date = paste0("20", substr(r1$Loc, 5, 6)),          # year only; codebook: LOC Mokwa and Abuja, YEAR 2019 and 2020
		rep = as.integer(r1$Rep),
		block_id = as.character(r1$BLOCK),
		variety_code = as.character(r1$Entry),                       # entry number (codebook: ENTRY, genotypes)
		variety_pedigree = trimws(sub("^ *Check [0-9]: *", "", r1$Pedigree)), # line name without the "Check n:" prefix
		ear_aspect = r1$EASP,                                        # 1 = excellent, 9 = only one or no grain on a single ear (codebook)
		ear_plant = r1$EPP,                                          # ears per plant in the plot (codebook)
		yield = r1$YIELD                                             # grain yield, kg/ha (codebook)
	)
	d1$plot_id <- paste(d1$trial_id, d1$rep, d1$variety_code, sep="_")
	d1$treatment <- d1$variety_pedigree
	d1$crop <- "maize"
	d1$yield_part <- "grain"
	d1$yield_moisture <- as.numeric(NA)                              # not reported
	d1$yield_isfresh <- NA                                           # not reported
	d1$variety_type <- "inbred line"                                 # 163 S8 lines, 4 testers and 2 checks, all inbreds (paper)

	# entries labelled "Check" in the data: 4 testers and 2 inbred checks (paper), used in variety_traits
	testers <- d1$variety_pedigree %in% c("TZEEQI 294", "TZEEQI 321", "TZEEQI 7", "TZEEQI 134")
	checks <- d1$variety_pedigree %in% c("TZEEQI 11", "TZEEQI 60")
	d1$variety_traits <- NA
	d1$variety_traits[testers] <- "IITA tester; from Striga-resistant population"          # paper
	d1$variety_traits[checks] <- "Striga resistance; drought tolerance; low N tolerance"   # paper: inbred checks
	d1$on_farm <- NA                                                 # not stated in the paper
	d1$is_survey <- FALSE
	d1$irrigated <- NA                                               # not stated in the paper
	d1$striga_trial <- TRUE
	d1$striga_infected <- TRUE                                       # all plots artificially infested with S. hermonthica (paper)
	d1$stress <- "striga"
	d1$plot_length <- 3                                              # single-row plots 3 m long, rows 0.75 m apart (paper)
	d1$plot_width <- 0.75
	d1$plot_area <- d1$plot_length * d1$plot_width
	d1$row_spacing <- 75
	d1$plant_spacing <- 40                                           # 0.4 m between hills (paper)
	d1$seed_density <- 100000                                        # 3 seeds per hill at 0.75 x 0.4 m (paper)
	d1$plant_density <- 66000                                        # thinned to 2 plants per hill at 2 WAP, "66,000 plants/ha" (paper; target, not counted)
	d1$N_fertilizer <- as.numeric(NA)                                # paper: "about 30 kg/ha", no nutrient or product given
	d1$P_fertilizer <- as.numeric(NA)
	d1$K_fertilizer <- as.numeric(NA)
	d1$fertilizer_dap <- "21;35"                                     # first application delayed to 21 DAP, top dressing at about 35 DAP (paper)
	d1$weeding_done <- TRUE                                          # weeds other than Striga removed by hand (paper)
	d1$weeding_method <- "manual"
	d1$harvest_date <- as.character(NA)                              # not reported

	## site coordinates and elevation from the paper (degrees and minutes); adm2 from GADM 4.1 for these points
	geo <- data.frame(
		location = c("Mokwa", "Abuja"),
		country = "Nigeria",
		adm1 = c("Niger", "Federal Capital Territory"),
		adm2 = c("Mokwa", "Bwari"),
		longitude = c(5 + 4/60, 7 + 20/60),
		latitude = c(9 + 18/60, 9 + 15/60),
		elevation = c(457, 300),
		geo_from_source = TRUE
	)

	## d1long: Striga observations per plot, from r1
	# counts are log10(count + 1) in the data (10^x - 1 gives whole numbers); per plot of 2.25 m2 -> plants/ha
	d1long <- data.frame(
		record_id = rep(r1$ID, 2),
		DAP = rep(c(56L, 70L), each=nrow(r1)),                      # 8 and 10 weeks after planting
		weed_species = "Striga hermonthica",
		weed_density = round(10^c(r1$CO1S, r1$CO2S) - 1) / 2.25 * 10000,
		weed_severity = c(rep(NA, nrow(r1)), as.character(r1$STRIGA))   # damage rating 1-9 at 10 WAP: 1 = normal growth, 9 = plant dead, no ear (paper)
	)

	d <- merge(d1, geo, by="location", all.x=TRUE)
	d <- d[order(d$record_id), ]
	long <- d1long
	carobiner::write_files(path, meta, d, long=long)
}
