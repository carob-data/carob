# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# root_length_density: root length per volume of soil (cm/cm3)
# leaf_osmotic_potential: osmotic potential of the flag leaf (MPa)


carob_script <- function(path) {

"
Establishment method affects rice root plasticity in response to drought and its relationship with grain yield stability

By responding to the variable soil environments in which they are grown, the roots of rice crops are likely to contribute to yield stability across a range of soil moistures, nutrient levels, and establishment methods. In this study, we explored different approaches to quantification of root plasticity and characterization of its relationship with yield stability. Using four different statistical approaches (plasticity index, slope, AMMI, and factor analytic) on a set of 17 genotypes including several recently-developed breeding lines targeted to dry direct-seeding, we identified only very few direct relationships between root plasticity and yield stability. However, genotypes identified as having combined yield stability and root plasticity showed higher grain yields across trials. Furthermore, root plasticity was expressed to a greater degree in puddled transplanted trials rather than under dry direct-seeding. Significant interactions between nitrogen and water resulted in contrasting relationships between nitrogen-use efficiency and biomass stability between puddled-transplanted and direct-seeded conditions. These results reflect the complex interaction between nitrogen, drought, and even different types of drought (as a result of the establishment method) on rice root growth, and suggest that although rice root plasticity may confer stable yield across a range of environments, it might be necessary to more narrowly define the targeted environments to which it will be most beneficial.
"

issues <- "
	16WS_12W plot 23: yield is 2416 kg/ha in the harvest block and 1618 in the nitrogen block of the file.
	2016DS direct-seeded trials: sown 4 February in the data file, 2 February in the paper; data are used.
	The paper gives phosphorus and potassium rates as P2O5 and K2O; the same rate is used for both.
"

notes <- "
	Rice trials at IRRI in 2016 and 2017: 17 genotypes by establishment, water and nitrogen (16 trial codes).
	Fertilizer, spacing, transplanting dates and coordinates are from the paper.
	Pedigrees and soil properties are from the supplement (tables S1 and S2); soil is a mean per establishment method.
	Units of root length density are cm/cm3 (table S3 of the supplement).
	Nitrogen uptake of the shoot at 64 to 75 days after sowing, or at flowering, is in the long table (crop_N).
	Zero yields under severe drought are kept.
	Missing: harvest dates; dates of the root samples.
	NOT PROCESSED: greenhouse lysimeter files (BG02), shoot biomass and nitrogen content at the time of nitrogen uptake.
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
		treatment_vars = "variety;planting_method;N_fertilizer;stress",
		response_vars = "yield;dmy_total;harvest_index",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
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

	# "XX for slope.csv" has two blocks: harvest and roots (columns 1-17), nitrogen uptake (columns 19-34)
	r1b <- r1[!is.na(r1[[20]]), 19:34]
	r1 <- r1[, 1:17]

	d1 <- data.frame(
		trial_id = r1$Expt1,
		plot_id = as.character(r1$Plot),
		rep = r1$Rep,
		variety = trimws(r1$Genotype, whitespace="[\\h\\v]"),
		yield = r1$GY * 10,
		dmy_total = r1$Biomass * 10,
		harvest_index = r1$HI * 100
	)

	# plots with NDVI or canopy temperature, but without harvest data
	d2 <- data.frame(
		trial_id = c(r3$Experiment, r4$Experiment),
		plot_id = as.character(c(r3$Plot, r4$Plot)),
		rep = c(r3$Rep, r4$Rep),
		variety = trimws(c(r3$Genotype, r4$Genotype), whitespace="[\\h\\v]")
	)
	d2 <- unique(d2)
	d2 <- d2[!(paste(d2$trial_id, d2$plot_id) %in% paste(d1$trial_id, d1$plot_id)), ]
	d <- carobiner::bindr(d1, d2)

	env <- data.frame(
		trial_id = r2[[1]],
		treatment = r2[[2]],
		planting_date = as.character(as.Date(r2[[3]]))
	)
	d <- merge(d, env, by="trial_id", all.x=TRUE)

	d$season <- ifelse(grepl("DS_", d$treatment), "dry", "wet")
	d$stress <- ifelse(grepl("(S)", d$treatment, fixed=TRUE), "drought", "none")
	d$drought_stress <- ifelse(d$stress == "drought", "reproductive stage", "none")

	mgmt <- data.frame(
		management = c("2016DS_PTR_CN", "2016WS_PTR_CN", "2017DS_PTR_LN", "2017DS_PTR_HN",
			"2016DS_DSR_CN", "2016WS_DSR_CN", "2017DS_DSR_LN", "2017DS_DSR_HN"),
		planting_method = c("transplanting", "transplanting", "transplanting", "transplanting",
			"direct seeding", "direct seeding", "direct seeding", "direct seeding"),
		land_prep_method = c("puddled", "puddled", "puddled", "puddled",
			"ploughing", "ploughing", "ploughing", "ploughing"),
		transplanting_date = c("2016-01-05", "2016-07-19", "2017-01-10", "2017-01-10", NA, NA, NA, NA),
		N_fertilizer = c(100, 100, 75, 150, 100, 100, 60, 120),
		N_splits = c(2L, 2L, 3L, 3L, 2L, 2L, 4L, 4L),
		# the rate of P2O5 and that of K2O are the same
		P_fertilizer = c(50, 50, 75, 75, 50, 50, 60, 60) / 2.29,
		K_fertilizer = c(50, 50, 75, 75, 50, 50, 60, 60) / 1.2051,
		fertilizer_type = c("NPK;DAS", "NPK;DAS", "DAS;SSP;KCl", "DAS;SSP;KCl",
			"NPK;DAS", "NPK;DAS", "DAS;SSP;KCl", "DAS;SSP;KCl"),
		plant_spacing = c(20, 20, 20, 20, 10, 10, 10, 10),
		irrigation_method = c(NA, NA, NA, NA, "sprinkler", "sprinkler", "sprinkler", "sprinkler"),
		soil_P = c(45.2, 45.2, 45.2, 45.2, 44.8, 44.8, 44.8, 44.8),
		soil_pH = c(6.62, 6.62, 6.62, 6.62, 6.72, 6.72, 6.72, 6.72),
		soil_K_exch = c(1.53, 1.53, 1.53, 1.53, 1.54, 1.54, 1.54, 1.54),
		soil_Mg_exch = c(9.73, 9.73, 9.73, 9.73, 9.55, 9.55, 9.55, 9.55),
		soil_Ca_exch = c(15.5, 15.5, 15.5, 15.5, 16.2, 16.2, 16.2, 16.2),
		# 0.116% and 0.117%
		soil_N_total = c(1160, 1160, 1160, 1160, 1170, 1170, 1170, 1170),
		soil_clay = c(32, 32, 32, 32, 34.2, 34.2, 34.2, 34.2),
		soil_sand = c(18, 18, 18, 18, 17.2, 17.2, 17.2, 17.2),
		soil_silt = c(50, 50, 50, 50, 48.7, 48.7, 48.7, 48.7),
		soil_SOC = c(1.03, 1.03, 1.03, 1.03, 0.98, 0.98, 0.98, 0.98),
		soil_bd = 1.3
	)
	d$management <- gsub("\\(S\\)|\\(W\\)", "", d$treatment)
	d <- merge(d, mgmt, by="management", all.x=TRUE)
	d$management <- NULL
	d$flooded <- d$planting_method == "transplanting" & d$stress == "none"

	pedigree <- data.frame(
		variety = c("IR 115844-B-154", "IR 115844-B-32", "IR 115844-B-332", "IR 115845-B-154", "IR 115845-B-310",
			"IR 115845-B-388", "IR 92801-504-B", "IR 92801-527-B", "IR 94226-B-265", "IR 94226-B-364",
			"IR 94226-B-419", "IR 95783-6-2-2-3", "IR 97041-5-1-1-2", "IR 98976-20-1-2-1"),
		variety_pedigree = c("(NSICRc 222/IR 87707-446-B-B)/(IR 87707-446-B-B/IR 74371-54-1-1)//(VANDANA/KALI AUS)",
			"(NSICRc 222/IR 87707-446-B-B)/(IR 87707-446-B-B/IR 74371-54-1-1)//(VANDANA/KALI AUS)",
			"(NSICRc 222/IR 87707-446-B-B)/(IR 87707-446-B-B/IR 74371-54-1-1)//(VANDANA/KALI AUS)",
			"(Sahbhagi dhan/UPLRI 7)/(F1 PSBRC 82/KALI AUS)//(VANDANA/IR 74371-54-1-1)",
			"(Sahbhagi dhan/UPLRI 7)/(F1 PSBRC 82/KALI AUS)//(VANDANA/IR 74371-54-1-1)",
			"(Sahbhagi dhan/UPLRI 7)/(F1 PSBRC 82/KALI AUS)//(VANDANA/IR 74371-54-1-1)",
			"Kali Aus/2*MTU1010", "Kali Aus/2*MTU1010", "Aus 276/3*MTU1010", "Aus 276/3*MTU1010", "Aus 276/3*MTU1010",
			"IR 83372-B-B-133-2/IR 83894-B-B-46-4", "IR 83383-B-B-140-4/IR 84874-B-29-2-4", "IR 87795-7-1-3-4/SABITRI")
	)
	d <- merge(d, pedigree, by="variety", all.x=TRUE)

	lop <- data.frame(
		trial_id = r5$Experiment,
		plot_id = as.character(r5$Plot),
		leaf_osmotic_potential = r5$LOP2
	)
	d <- merge(d, lop, by=c("trial_id", "plot_id"), all.x=TRUE)

	d$row_spacing <- 25
	d$plot_length <- 3
	d$irrigated <- TRUE
	d$crop <- "rice"
	d$yield_part <- "grain"
	d$yield_moisture <- 14
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$country <- "Philippines"
	d$adm1 <- "Laguna"
	d$adm2 <- "Los Baños"
	d$location <- "IRRI, Los Banos"
	d$longitude <- 121.26089
	d$latitude <- 14.16995
	d$geo_from_source <- TRUE
	d$record_id <- 1:nrow(d)

	## long data. Dates have no year; it is taken from the trial code. DAS is counted from sowing.
	x1 <- data.frame(
		trial_id = r3$Experiment,
		plot_id = as.character(r3$Plot),
		date = as.character(as.Date(paste0("20", substr(r3$Experiment, 1, 2), "-", r3$Date), "%Y-%d-%b")),
		DAP = as.integer(r3$DAS),
		NDVI = r3$NDVI
	)
	x2 <- data.frame(
		trial_id = r4$Experiment,
		plot_id = as.character(r4$Plot),
		date = as.character(as.Date(paste0("20", substr(r4$Experiment, 1, 2), "-", r4$Date), "%Y-%d-%b")),
		canopy_temperature = r4$CT
	)
	x3 <- data.frame(
		trial_id = r1$Expt1,
		plot_id = as.character(r1$Plot),
		depth_top = rep(c(0, 15, 30, 45), each=nrow(r1)),
		depth_bottom = rep(c(15, 30, 45, 60), each=nrow(r1)),
		root_length_density = c(r1$RLD_A, r1$RLD_B, r1$RLD_C, r1$RLD_D)
	)
	x3 <- x3[!is.na(x3$root_length_density), ]
	# g/m2 to kg/ha
	x4 <- data.frame(
		trial_id = r1b$Expt,
		plot_id = as.character(r1b$Plot),
		growth_stage = ifelse(r1b$Stage == "FL", "flowering", NA),
		DAP = as.integer(ifelse(r1b$Stage == "FL", NA, gsub("[^0-9]", "", r1b$Stage))),
		crop_N = r1b[["N Uptake"]] * 10
	)
	dlong <- carobiner::bindr(x1, x2, x3, x4)
	dlong <- merge(dlong, d[, c("trial_id", "plot_id", "record_id")], by=c("trial_id", "plot_id"))
	dlong$trial_id <- dlong$plot_id <- NULL

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
