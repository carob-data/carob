# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# spikelets_per_panicle: number of spikelets per panicle
# spikelet_density: number of spikelets per m2
# specific_leaf_weight: dry weight per leaf area (g/m2)
# soil_P_method: method used to determine soil_P (Olsen)

carob_script <- function(path) {

"
N management trial

N management trial in DSR
"

issues <- "
	The codes N1 and N2 of the data are switched in the paper. All means by treatment agree if N1 is N2 in the paper, and the reverse.
	The wet season has no replicate numbers. It has the same treatments in the same plots as the dry season, and gets the same numbers.
	The wet season harvest date of the documentation (4 October) is before the sampling at maturity in the paper (115 days after sowing, 8 October).
"

notes <- "
	Dry direct-seeded rice at IRRI in the dry and wet season of 2016: no N and four split-N regimes (main plots), two varieties (subplots), four replicates.
	N rates, varieties, soil, other inputs and coordinates are from the paper.
	V1 is NSIC Rc222 and V2 is NSIC Rc282: the means by variety are the same as in tables 2 to 4 of the paper.
	The treatment has the code of the data and the N applied (kg/ha) at 15, 40, 60 and 85 days after sowing.
	Yield is at 14% moisture, from 5 m2. The biomass is dry, from 1 m of row (0.2 m2).
	The harvest index of the wet season does not include the half-filled grains.
	Specific leaf weight is in g/m2 (documented as g/cm2); it is equal to the leaf weight divided by the leaf area.
	Data by growth stage are in the long table. DAP are the sampling dates of the paper; it has none for booting. FL-15 is 15 days after flowering.
	Soil C (77.5 g/kg) and N (8.0 g/kg) of the paper are not used; they are too high for this soil.
	NOT PROCESSED
	2016 DS.xlsx: yellow leaves before maturity, sample weights and numbers of grains
	2016 WS.xlsx: number of panicles by stage (values at panicle initiation do not fit), sample weights and numbers of grains
"

	uri <- "doi:10.7910/DVN/1CZPHH"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "IRRI",
		publication = "doi:10.1016/j.fcr.2019.01.010",
		project = NA,
		design = "split-plot",
		data_type = "experiment",
		treatment_vars = "N_fertilizer;N_splits;fertilizer_dap;variety",
		response_vars = "yield;dmy_total;harvest_index;head_density;seed_weight;grain_fill",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 95
	)

	f1 <- ff[basename(ff) == "2016 DS.xlsx"]
	f2 <- ff[basename(ff) == "2016 WS.xlsx"]

	# two header rows; the columns are used by number
	r1 <- carobiner::read.excel(f1, sheet="Sheet1", col_names=FALSE, skip=2)
	r2 <- carobiner::read.excel(f2, sheet="summary", col_names=FALSE, skip=2)

	d1 <- data.frame(
		season = "dry",
		treatment = r1[[1]],
		variety = r1[[2]],
		rep = as.integer(r1[[3]]),
		plot_id = as.character(r1[[4]]),
		# t/ha
		yield = r1[[39]] * 1000,
		# g per 0.2 m2
		dmy_stems = r1[[41]] * 50,
		# green and yellow leaves
		dmy_leaves = (r1[[43]] + r1[[44]]) * 50,
		# g/m2
		dmy_total = r1[[53]] * 10,
		harvest_index = r1[[54]] * 100,
		# per m2
		head_density = r1[[55]] * 10000,
		spikelet_density = r1[[56]],
		spikelets_per_panicle = r1[[57]],
		grain_fill = r1[[58]] * 100,
		seed_weight = r1[[59]],
		# from % to mg/g
		residue_N = as.numeric(r1[[61]]) * 10,
		grain_N = as.numeric(r1[[62]]) * 10,
		planting_date = "2016-01-12",
		harvest_date = "2016-05-04"
	)

	d2 <- data.frame(
		season = "wet",
		treatment = r2[[1]],
		variety = r2[[2]],
		plot_id = as.character(r2[[3]]),
		yield = r2[[17]] * 1000,
		dmy_stems = r2[[7]] * 50,
		dmy_leaves = (r2[[5]] + r2[[8]]) * 50,
		dmy_total = r2[[18]] * 10,
		harvest_index = r2[[19]] * 100,
		head_density = r2[[20]] * 10000,
		spikelets_per_panicle = r2[[21]],
		spikelet_density = r2[[22]],
		grain_fill = r2[[23]] * 100,
		seed_weight = r2[[24]],
		planting_date = "2016-06-15",
		harvest_date = "2016-10-04"
	)
	d2 <- merge(d2, d1[c("plot_id", "treatment", "variety", "rep")], by = c("plot_id", "treatment", "variety"), all.x = TRUE)

	# columns by growth stage
	stages <- c(MT = "mid-tillering", PI = "panicle initiation", BT = "booting", FL = "flowering",
		FL15 = "15 days after flowering", PM = "physiological maturity")
	st4 <- c("PI", "FL", "FL15", "PM")
	st5 <- c("MT", st4)
	cols1 <- rbind(
		data.frame(variable = "plant_height", stage = c("PI", "FL"), col = 5:6),
		data.frame(variable = "dmy_total", stage = st4, col = 7:10),
		data.frame(variable = "LAI", stage = st4, col = 11:14),
		data.frame(variable = "specific_leaf_weight", stage = st4, col = 15:18),
		data.frame(variable = "SPAD", stage = st5, col = 23:27),
		data.frame(variable = "NDVI", stage = st5, col = 28:32),
		data.frame(variable = "frac_int_radiation", stage = names(stages), col = 33:38)
	)
	cols2 <- rbind(
		data.frame(variable = "SPAD", stage = st5, col = 25:29),
		data.frame(variable = "NDVI", stage = st5, col = 30:34),
		data.frame(variable = "plant_height", stage = c("PI", "FL"), col = 35:36),
		data.frame(variable = "frac_int_radiation", stage = names(stages), col = 42:47)
	)
	x1 <- lapply(1:nrow(cols1), \(i) data.frame(trial_id = "2016_dry", plot_id = as.character(r1[[4]]),
		growth_stage = cols1$stage[i], variable = cols1$variable[i], value = r1[[cols1$col[i]]]))
	x2 <- lapply(1:nrow(cols2), \(i) data.frame(trial_id = "2016_wet", plot_id = as.character(r2[[3]]),
		growth_stage = cols2$stage[i], variable = cols2$variable[i], value = r2[[cols2$col[i]]]))
	dlong <- reshape(do.call(rbind, c(x1, x2)), direction = "wide", idvar = c("trial_id", "plot_id", "growth_stage"), timevar = "variable")
	names(dlong) <- gsub("^value\\.", "", names(dlong))
	rownames(dlong) <- NULL
	# from g/m2 to kg/ha
	dlong$dmy_total <- dlong$dmy_total * 10
	# days after sowing, from the paper
	dap <- cbind(dry = c(MT = 43, PI = 57, BT = NA, FL = 80, FL15 = 95, PM = 112), wet = c(43, 62, NA, 83, 98, 115))
	dlong$DAP <- as.integer(dap[cbind(dlong$growth_stage, gsub("2016_", "", dlong$trial_id))])
	dlong$growth_stage <- stages[dlong$growth_stage]

	d <- carobiner::bindr(d1, d2)
	d$trial_id <- paste0("2016_", d$season)
	d$record_id <- 1:nrow(d)
	dlong <- merge(dlong, d[c("trial_id", "plot_id", "record_id")], by = c("trial_id", "plot_id"))
	dlong$trial_id <- dlong$plot_id <- NULL

	# N applied at 15, 40, 60 and 85 days after sowing (paper, table 1). N1 and N2 are switched; see issues
	n <- data.frame(
		season = rep(c("dry", "wet"), each = 5),
		treatment = c("N0", "N1", "N2", "N3", "N4"),
		n1 = c(0, 0, 50, 25, 50, 0, 0, 40, 20, 40),
		n2 = c(0, 50, 50, 25, 0, 0, 40, 40, 20, 0),
		n3 = c(0, 50, 50, 75, 50, 0, 40, 40, 60, 40),
		n4 = c(0, 50, 0, 25, 50, 0, 40, 0, 20, 40)
	)
	rates <- n[c("n1", "n2", "n3", "n4")]
	n$N_fertilizer <- rowSums(rates)
	n$N_splits <- as.integer(rowSums(rates > 0))
	# P and K were applied 15 days after sowing
	n$fertilizer_dap <- apply(rates, 1, \(i) paste(c("15 (TSP)", "15 (KCl)", paste0(c(15, 40, 60, 85), " (urea; ", i, ")")[i > 0]), collapse = ";"))
	n$label <- paste0(n$treatment, " (", n$n1, "-", n$n2, "-", n$n3, "-", n$n4, ")")
	n[c("n1", "n2", "n3", "n4")] <- NULL
	d <- merge(d, n, by = c("season", "treatment"), all.x = TRUE)
	d$treatment <- d$label
	d$label <- NULL
	d$fertilizer_type <- ifelse(d$N_fertilizer > 0, "urea;TSP;KCl", "TSP;KCl")
	# 30 kg/ha P2O5 and K2O
	d$P_fertilizer <- 30 / 2.29
	d$K_fertilizer <- 30 / 1.2051
	d$variety <- carobiner::replace_values(d$variety, c("V1", "V2"), c("NSIC Rc222", "NSIC Rc282"))

	d$crop <- "rice"
	d$yield_part <- "grain"
	d$yield_moisture <- 14
	d$yield_isfresh <- TRUE
	d$planting_method <- "direct seeding;line sowing"
	d$seed_rate <- 60
	d$row_spacing <- 20
	d$plot_area <- 24
	d$irrigated <- TRUE
	d$soil_type <- "Aquandic Epiaquoll"
	d$soil_sand <- 8
	d$soil_silt <- 71
	d$soil_clay <- 21
	d$soil_pH <- 6.5
	d$soil_CEC <- 16.1
	d$soil_P <- 15.0
	d$soil_P_method <- "Olsen"
	d$soil_K_exch <- 0.243
	d$country <- "Philippines"
	d$adm1 <- "Laguna"
	d$location <- "Los Ba\u00f1os"
	d$site <- "IRRI"
	d$latitude <- 14.183
	d$longitude <- 121.25
	d$elevation <- 21
	d$geo_from_source <- FALSE
	d$geo_source <- "doi:10.1016/j.fcr.2019.01.010"
	d$geo_uncertainty <- 2000
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}
