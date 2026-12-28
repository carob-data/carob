# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# maturity_group: maturity group of the genotypes in a trial (early, medium, late)
# drought_onset: start of the drought treatment (days after sowing)


carob_script <- function(path) {

"
Aus rice root architecture variation contributing to grain yield under drought suggests a key role of nodal root diameter class

The aus rice variety group originated in stress‐prone regions and is a promising source for the development of new stress‐tolerant rice cultivars. In this study, an aus panel (~220 genotypes) was evaluated in field trials under well‐watered and drought conditions and in the greenhouse (basket, herbicide and lysimeter studies) to investigate relationships between grain yield and root architecture, and to identify component root traits behind the composite trait of deep root growth. In the field trials, high and stable grain yield was positively related to high and stable deep root growth (r = 0.16), which may indicate response to within‐season soil moisture fluctuations (i.e., plasticity). When dissecting component traits related to deep root growth (including angle, elongation and branching), the number of nodal roots classified as 'large‐diameter' was positively related to deep root growth (r = 0.24), and showed the highest number of colocated genome‐wide association study (GWAS) peaks with grain yield under drought. The role of large‐diameter nodal roots in deep root growth may be related to their branching potential. Two candidate loci that colocated for yield and root traits were identified that showed distinct haplotype distributions between contrasting yield/stability groups and could be good candidates to contribute to rice improvement.
"

issues <- "
	2018DS fertilizer (100 + 50 kg/ha ammonium sulphate, 50 kg/ha superphosphate) is taken as kg N and kg P2O5.
	2010 to 2012 and 2019: 40-40-40 NPK is taken as N, P2O5 and K2O, and the topdressing of 40 kg/ha as N.
	Trial 15w-18DS is +N+P in table 1 of the paper, and 0N+0P in the data descriptors, which are used.
	Values of 2010 to 2018 are genotype means from a model, so that some are negative.
"

notes <- "
	Aus rice panel (about 220 genotypes) at IRRI: genotype means of 2010 to 2018, and plot data of 2019WS.
	Negative yields and straw, and two canopy temperatures of 59 and 61 C, are set to NA.
	Biomass of 2018DS and 2019WS is straw: harvest index is yield / (yield + biomass).
	Root dry weight per core of 4 cm diameter is converted to kg/ha (long table).
	Management, start of the drought and replicates are from the paper; soil is from table S2 of its supplement.
	Missing: planting and harvest dates (only the year), and the replicate of the 2019WS plots.
	NOT PROCESSED: growth rate, plasticity, reductions (%), 2019WS root sheets (genotype means), greenhouse studies.
"

	uri <- "doi:10.7910/DVN/MCP17S"
	group <- "varieties_other"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "IRRI;HUNAU;UABERDEEN",
		publication = "doi:10.1111/pce.14272",
		project = NA,
		design = "alpha lattice (2019: RCBD); 3 replications",
		data_type = "experiment",
		treatment_vars = "variety;stress;N_fertilizer;P_fertilizer",
		response_vars = "yield;dmy_residue;flowering_days",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 85
	)

	f1 <- ff[basename(ff) == "aus compilation for Dataverse.xlsx"]
	f2 <- ff[basename(ff) == "19WS-Expt.3-data summary.xlsx"]

	r1 <- carobiner::read.excel(f1, sheet="2010DS")
	r2 <- carobiner::read.excel(f1, sheet="2011DS")
	r3 <- carobiner::read.excel(f1, sheet="2012DS_all")
	r4 <- carobiner::read.excel(f1, sheet="2012DS stress early")
	r5 <- carobiner::read.excel(f1, sheet="2012DS stress med")
	r6 <- carobiner::read.excel(f1, sheet="2012DS stress late")
	r7 <- carobiner::read.excel(f1, sheet="2018DS", na=c("", "NA"))
	r8 <- carobiner::read.excel(f2, sheet="harvest", skip=1)

	d1 <- data.frame(
		trial_id = rep(c("2010DS_RS", "2010DS_WW"), each=nrow(r1)),
		variety = trimws(r1$Name),
		variety_alt = trimws(r1$GS_varname),
		variety_code = r1$GS_accno,
		yield = c(r1[["Grain Yield Stress"]], r1[["Grain Yield Control"]]) * 10,
		dmy_residue = c(r1[["Straw mass stress"]], r1[["Straw mass control"]]) * 10,
		flowering_days = c(r1[["DTF stress"]], r1[["DTF control"]]),
		# measured in the drought treatment only
		canopy_temperature = c(r1[["2010 IR ave"]], rep(NA, nrow(r1)))
	)
	d2 <- data.frame(
		trial_id = rep(c("2011DS_RS", "2011DS_WW"), each=nrow(r2)),
		variety = trimws(r2$Genotype),
		variety_alt = trimws(r2$GS_varname),
		variety_code = r2$GS_accno,
		yield = c(r2[["Grain Yield Stress"]], r2[["Grain Yield Control"]]) * 10,
		dmy_residue = c(r2[["Straw mass stress"]], r2[["Straw mass control"]]) * 10,
		flowering_days = c(r2[["DTF stress"]], r2[["DTF control"]]),
		canopy_temperature = c(r2[["2011 IR ave"]], rep(NA, nrow(r2))),
		root_0_15 = c(r2[["Root DW A stress"]], rep(NA, nrow(r2))),
		root_0_30 = c(r2[["Root DW 0-30 stress"]], rep(NA, nrow(r2)))
	)
	d3 <- data.frame(
		trial_id = "2012DS_WW",
		variety = trimws(r3$Genotype),
		variety_alt = trimws(r3$GS_varname),
		variety_code = r3$GS_accno,
		yield = r3[["Grain Yield Control"]] * 10,
		flowering_days = r3[["DTF control"]],
		root_0_15 = r3[["RDW A control"]],
		root_15_30 = r3[["RDW B control"]]
	)
	d4 <- data.frame(
		trial_id = "2012DS_RS_early",
		variety = trimws(r4$Genotype),
		variety_alt = trimws(r4$GS_varname),
		variety_code = r4$GS_accno,
		yield = r4[["Grain Yield Stress"]] * 10,
		dmy_residue = r4[["Straw mass stress"]] * 10,
		flowering_days = r4$DTF,
		canopy_temperature = r4[["IR ave"]],
		root_0_15 = r4[["Root DW 0-15 cm"]],
		root_15_30 = r4[["Root DW 15-30 cm"]]
	)
	d5 <- data.frame(
		trial_id = "2012DS_RS_med",
		variety = trimws(r5$Genotype),
		variety_alt = trimws(r5$GS_varname),
		variety_code = r5$GS_accno,
		yield = r5[["Grain Yield Stress"]] * 10,
		dmy_residue = r5[["Straw mass stress"]] * 10,
		flowering_days = r5$DTF,
		canopy_temperature = r5[["IR ave"]],
		root_0_15 = r5[["Root DW 0-15 cm"]],
		root_15_30 = r5[["Root DW 15-30 cm"]]
	)
	d6 <- data.frame(
		trial_id = "2012DS_RS_late",
		variety = trimws(r6$Name),
		variety_alt = trimws(r6$GS_varname),
		variety_code = r6$GS_accno,
		yield = r6[["Grain Yield Stress"]] * 10,
		dmy_residue = r6[["Straw mass stress"]] * 10,
		flowering_days = r6$DTF,
		canopy_temperature = r6[["IR ave"]],
		root_0_15 = r6[["Root DW 0-15 cm"]],
		root_15_30 = r6[["Root DW 15-30 cm"]]
	)
	d7 <- data.frame(
		trial_id = r7$Expt,
		variety = trimws(r7$Genotype),
		yield = r7[["GY 14"]] * 10,
		dmy_residue = r7$Biomass * 10,
		harvest_index = r7$HI * 100,
		flowering_days = r7$DTF
	)
	d8 <- data.frame(
		trial_id = paste0("2019WS_", r8$Expt),
		variety = trimws(r8$Genotype),
		plot_id = as.character(r8$Plot),
		yield = r8[["grain yield (g/m2)"]] * 10,
		dmy_residue = r8[["Biomass(g/m2)"]] * 10,
		harvest_index = r8$HI * 100,
		sampled_plot_area = r8[["area harvested (m2)"]]
	)

	d <- carobiner::bindr(d1, d2, d3, d4, d5, d6, d7, d8)
	d$variety_code[d$variety_code == "na"] <- NA
	d$yield[which(d$yield < 0)] <- NA
	d$dmy_residue[which(d$dmy_residue < 0)] <- NA
	d$harvest_index[which(d$harvest_index < 0)] <- NA
	d$canopy_temperature[which(d$canopy_temperature > 50)] <- NA
	d$record_id <- 1:nrow(d)

	trials <- data.frame(
		trial_id = c("2010DS_RS", "2010DS_WW", "2011DS_RS", "2011DS_WW", "2012DS_WW", "2012DS_RS_early", "2012DS_RS_med",
			"2012DS_RS_late", "13rs-18DS", "13w-18DS", "14w-18DS", "15w-18DS", "2019WS_3rs", "2019WS_3w"),
		treatment = c("drought", "well-watered", "drought", "well-watered", "well-watered", "drought", "drought",
			"drought", "drought +N+P", "well-watered +N+P", "well-watered +N0P", "well-watered 0N0P", "drought", "well-watered"),
		planting_date = c("2010", "2010", "2011", "2011", "2012", "2012", "2012", "2012", "2018", "2018", "2018", "2018", "2019", "2019"),
		season = c("dry", "dry", "dry", "dry", "dry", "dry", "dry", "dry", "dry", "dry", "dry", "dry", "wet", "wet"),
		maturity_group = c(NA, NA, NA, NA, NA, "early", "medium", "late", NA, NA, NA, NA, NA, NA),
		drought_onset = c(54, NA, 49, NA, NA, 39, 47, 54, 59, NA, NA, NA, 44, NA),
		N_fertilizer = c(80, 80, 80, 80, 80, 80, 80, 80, 150, 150, 150, 0, 80, 80),
		P_fertilizer = c(40, 40, 40, 40, 40, 40, 40, 40, 50, 50, 0, 0, 40, 40) / 2.29,
		# potassium is not mentioned for the fertilized 2018DS trials
		K_fertilizer = c(40, 40, 40, 40, 40, 40, 40, 40, NA, NA, NA, 0, 40, 40) / 1.2051,
		N_splits = c(2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 0L, 2L, 2L),
		fertilizer_type = c("NPK;DAS", "NPK;DAS", "NPK;DAS", "NPK;DAS", "NPK;DAS", "NPK;DAS", "NPK;DAS", "NPK;DAS",
			"DAS;SSP", "DAS;SSP", "DAS", "none", "NPK;DAS", "NPK;DAS"),
		soil_site = c("A", "A", "A", "A", "A", "A", "A", "A", "C", "B", "B", "B", "D", "D")
	)
	d <- merge(d, trials, by="trial_id", all.x=TRUE)

	# table S2: 2010-2012, 2018 well-watered, 2018 drought and 2019
	soil <- data.frame(
		soil_site = c("A", "B", "C", "D"),
		soil_bd = c(1.09, 1.41, 1.41, 1.13),
		soil_clay = c(26, 49, 45, 37),
		soil_sand = c(50, 12, 13, 23),
		soil_silt = c(24, 39, 42, 40),
		soil_P = c(40.3, 12, 26, 68),
		soil_pH = c(7.03, 6, 6.1, 7.45),
		soil_K_exch = c(1.51, 1, 0.975, 1.72),
		soil_Mg_exch = c(9.51, 11, 10.1, 15.2),
		soil_Ca_exch = c(15.2, 20, 18.4, 18.6),
		soil_SOC = c(NA, 2, 1.14, 0.817)
	)
	d <- merge(d, soil, by="soil_site", all.x=TRUE)
	d$soil_site <- NULL

	d$stress <- ifelse(grepl("drought", d$treatment), "drought", "none")
	d$variety_type <- "aus"
	d$crop <- "rice"
	d$yield_part <- "grain"
	d$yield_moisture <- 14
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$irrigated <- TRUE
	d$flooded <- d$stress == "none"
	d$planting_method <- "transplanting"
	d$transplanting_days <- 17
	d$land_prep_method <- "puddled"
	d$row_spacing <- 25
	d$plant_spacing <- 20
	d$plot_length <- 3

	d$country <- "Philippines"
	d$adm1 <- "Laguna"
	d$adm2 <- "Los Baños"
	d$location <- "IRRI, Los Banos"
	d$latitude <- 14.1675
	d$longitude <- 121.2536
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 2000

	# g per core of 4 cm diameter (0.00125664 m2) to kg/ha
	dlong <- data.frame(
		record_id = d$record_id,
		DAP = rep(ifelse(grepl("^2011", d$trial_id), 81L, NA), 3),
		depth_top = rep(c(0, 15, 0), each=nrow(d)),
		depth_bottom = rep(c(15, 30, 30), each=nrow(d)),
		dmy_roots = c(d$root_0_15, d$root_15_30, d$root_0_30) * 10 / 0.00125664
	)
	dlong <- dlong[!is.na(dlong$dmy_roots), ]
	d$root_0_15 <- d$root_15_30 <- d$root_0_30 <- NULL

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
