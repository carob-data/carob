# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# root_length_density: root length density by soil depth layer in long table (probably cm/cm3)
# leaf_osmotic_potential: flag-leaf osmotic potential (MPa)
# variety_set: genotype group as given in the data (e.g. other breeding lines)


carob_script <- function(path) {

"
Establishment method affects rice root plasticity in response to drought and its relationship with grain yield stability

By responding to the variable soil environments in which they are grown, the roots of rice crops are likely to contribute to yield stability across a range of soil moistures, nutrient levels, and establishment methods. In this study, we explored different approaches to quantification of root plasticity and characterization of its relationship with yield stability. Using four different statistical approaches (plasticity index, slope, AMMI, and factor analytic) on a set of 17 genotypes including several recently-developed breeding lines targeted to dry direct-seeding, we identified only very few direct relationships between root plasticity and yield stability. However, genotypes identified as having combined yield stability and root plasticity showed higher grain yields across trials. Furthermore, root plasticity was expressed to a greater degree in puddled transplanted trials rather than under dry direct-seeding. Significant interactions between nitrogen and water resulted in contrasting relationships between nitrogen-use efficiency and biomass stability between puddled-transplanted and direct-seeded conditions. These results reflect the complex interaction between nitrogen, drought, and even different types of drought (as a result of the establishment method) on rice root growth, and suggest that although rice root plasticity may confer stable yield across a range of environments, it might be necessary to more narrowly define the targeted environments to which it will be most beneficial.
"

	issues <- "
	RLD units are not stated in data (assumed cm/cm3) and depth assignments A-D (0-15 to 45-60 cm) are inferred from Methods.
"

	notes <- "
	Sixteen IRRI rice trials (2016DS-2017DS): 17 genotypes x establishment (PTR vs DSR) x water x N rate (Xie et al. 2021, doi:10.1093/jxb/erab214).
	Yield and biomass g/m2 x 10 -> kg/ha (14% MC); N/P/K, spacing, transplanting dates, and coordinates (geo_from_source = TRUE) from Methods.
	NDVI (with DAS), canopy temperature (year from experiment code), and RLD by depth stored in long; LOP2 merged per plot.
	Trailing non-breaking spaces stripped from genotype names; plots with NDVI/CT but no harvest kept with NA yield; 0 yields (severe drought) kept.
	Missing: Harvest dates not reported.
	Not processed: Shoot N uptake block in XX for slope.csv (unclear 1- vs 4-hill sample basis), 1 unmatched LOP row (16WS_12W plot 21), greenhouse BG02 lysimeter files, supplementary soil PDF.
"

	uri <- "doi:10.7910/DVN/LVYJQG"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "IRRI",
		publication = "doi:10.1093/jxb/erab214",
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "variety;planting_method;N_fertilizer;drought_stress",
		response_vars = "yield;dmy_total;harvest_index", 
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 65,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "XX for slope.csv"]
	f2 <- ff[basename(ff) == "Expt names.xlsx"]
	f3 <- ff[basename(ff) == "NDVI.csv"]
	f4 <- ff[basename(ff) == "CT.csv"]
	f5 <- ff[basename(ff) == "LOP.csv"]

	r1 <- read.csv(f1, check.names=FALSE, fileEncoding="latin1")
	r2 <- carobiner::read.excel(f2, col_names=FALSE, skip=1)
	r3 <- read.csv(f3, check.names=FALSE, fileEncoding="latin1")
	r4 <- read.csv(f4, check.names=FALSE, fileEncoding="latin1")
	r5 <- read.csv(f5, check.names=FALSE, fileEncoding="latin1")

	# the left block of "XX for slope.csv" (first 17 columns) has the harvest data
	r1 <- r1[, 1:17]
	d <- data.frame(
		trial_id = r1$Expt1,
		plot_id = as.character(r1$Plot),
		rep = r1$Rep,
		variety = trimws(r1$Genotype, whitespace="[\\h\\v]"),
		variety_set = r1$Set2,
		yield = r1$GY * 10,
		dmy_total = r1$Biomass * 10,
		harvest_index = r1$HI * 100
	)

	# some plots have NDVI/CT observations but no harvest data
	obs <- unique(rbind(r3[, c("Experiment", "Plot", "Rep", "Genotype")], r4[, c("Experiment", "Plot", "Rep", "Genotype")]))
	obs <- data.frame(
		trial_id = obs$Experiment,
		plot_id = as.character(obs$Plot),
		rep = obs$Rep,
		variety = trimws(obs$Genotype, whitespace="[\\h\\v]")
	)
	obs <- obs[!paste(obs$trial_id, obs$plot_id) %in% paste(d$trial_id, d$plot_id), ]
	d <- carobiner::bindr(d, obs)

	env <- data.frame(
		trial_id = r2[[1]],
		env = r2[[2]],
		planting_date = as.character(as.Date(r2[[3]]))
	)
	d <- merge(d, env, by="trial_id", all.x=TRUE)

	d$season <- ifelse(grepl("DS", d$env), "dry", "wet")
	d$planting_method <- ifelse(grepl("PTR", d$env), "transplanting", "direct seeding")
	d$land_prep_method <- ifelse(grepl("PTR", d$env), "puddled", "ploughing")
	d$drought_stress <- ifelse(grepl("\\(S\\)", d$env), "reproductive stage", "none")
	nlev <- substr(sub(".*_", "", d$env), 1, 2)
	ptr <- grepl("PTR", d$env)
	d$N_fertilizer <- ifelse(nlev == "CN", 100, 
		ifelse(nlev == "LN", ifelse(ptr, 75, 60), ifelse(ptr, 150, 120)))
	d$N_splits <- ifelse(nlev == "CN", 2L, ifelse(ptr, 3L, 4L))
	yr <- substr(d$env, 1, 6)
	P2O5 <- ifelse(yr %in% c("2016DS", "2016WS"), 50, ifelse(ptr, 75, 60))
	d$P_fertilizer <- P2O5 / 2.29
	d$K_fertilizer <- P2O5 / 1.2051
	d$transplanting_date <- ifelse(!ptr, NA, 
		ifelse(yr == "2016DS", "2016-01-05", ifelse(yr == "2016WS", "2016-07-19", "2017-01-10")))
	d$row_spacing <- 25
	d$plant_spacing <- ifelse(ptr, 20, 10)
	d$irrigated <- TRUE
	d$irrigation_method <- ifelse(ptr, NA, "sprinkler")
	d$treatment <- d$env
	d$env <- NULL

	lop <- data.frame(
		trial_id = r5$Experiment,
		plot_id = as.character(r5$Plot),
		leaf_osmotic_potential = r5$LOP2
	)
	d <- merge(d, lop, by=c("trial_id", "plot_id"), all.x=TRUE)

	d$crop <- "rice"
	d$yield_part <- "grain"
	d$yield_moisture <- 14
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$country <- "Philippines"
	d$adm1 <- "Laguna"
	d$location <- "IRRI, Los Banos"
	d$longitude <- 121.26089
	d$latitude <- 14.16995
	d$geo_from_source <- TRUE
	d$record_id <- 1:nrow(d)

	# dates are "dd-Mon" without year; the year is taken from the experiment code
	# DAS in source = days after sowing (for PTR, nursery sowing, matching planting_date)
	ndvi <- data.frame(
		trial_id = r3$Experiment,
		plot_id = as.character(r3$Plot),
		date = as.character(as.Date(paste0("20", substr(r3$Experiment, 1, 2), "-", r3$Date), "%Y-%d-%b")),
		DAP = as.integer(r3$DAS),
		NDVI = r3$NDVI
	)
	ct <- data.frame(
		trial_id = r4$Experiment,
		plot_id = as.character(r4$Plot),
		date = as.character(as.Date(paste0("20", substr(r4$Experiment, 1, 2), "-", r4$Date), "%Y-%d-%b")),
		canopy_temperature = r4$CT
	)
	rld <- data.frame(
		trial_id = rep(r1$Expt1, 4),
		plot_id = rep(as.character(r1$Plot), 4),
		depth_top = rep(c(0, 15, 30, 45), each = nrow(r1)),
		depth_bottom = rep(c(15, 30, 45, 60), each = nrow(r1)),
		root_length_density = c(r1$RLD_A, r1$RLD_B, r1$RLD_C, r1$RLD_D)
	)
	rld <- rld[!is.na(rld$root_length_density), ]
	dlong <- carobiner::bindr(ndvi, ct, rld)
	dlong <- merge(dlong, d[, c("trial_id", "plot_id", "record_id")], by=c("trial_id", "plot_id"))
	dlong$trial_id <- dlong$plot_id <- NULL

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
