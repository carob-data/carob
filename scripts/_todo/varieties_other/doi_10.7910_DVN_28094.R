# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# drought_onset: start of the drought treatment (days after sowing)
# panicles_plant: number of panicles (productive tillers) per plant
# spikelets_per_panicle: number of spikelets (filled and empty) per panicle
# root_length_density: root length per volume of soil (cm/cm3)
# root_laterals: root length in lateral roots, diameter below 0.2 mm (% of the total root length)


carob_script <- function(path) {

"
Environmental response and genomic regions correlated with rice root growth and yield under drought in the OryzaSNP panel across multiple study systems

The rapid progress in genotyping of rice must be matched by advances in phenotyping.  A better understanding of the genetic variation in rice for drought response and root  traits as well as practical methods for studying them are needed. In this study, the  OryzaSNP set (a set of 20 diverse genotypes that have been mapped for SNP  markers) was phenotyped in a range of field and container studies to better  characterize the diversity of rice root responses to drought. Of the root traits measured  across more than 20 root experiments, root dry weight showed the most stable  genotypic performance across studies. The environment (E) component had the  strongest effect on yield and root traits. Based on the SNP data, we identified genomic  regions correlated with root dry weight, percent deep roots, maximum root depth, and  grain yield. Two genomic regions were identified as hot spots in which root traits and  grain yield were co-located; on chromosome 1 (39.7 - 40.7 Mb) and on chromosome 8  (20.3-21.9 Mb). Rice root and drought-yield QTL have been previously identified in  these regions. Across experiments, the particular soil type or growth medium used  likely had just as strong of an effect on plant growth as the type of setup and/or  container dimensions. The correlation and co-location of root traits from a range of  study syste ms points to the potential utility of container root study systems to represent  responses in field studies, but the best correlations between field and container studies  were observed when the two setups had some similar properties. Due to the co- location of the identified genomic regions with QTL for a number of previously reported  root and drought traits, these regions are good candidates for detailed characterization  to contribute to understanding rice improvement for response to drought.
"

issues <- "
	TNAU 2010WS: 32 of 90 plots, nearly all drought, have no yield; the reason is not given.
	The paper gives fertilizer as N:P:K; P and K are taken as P2O5 and K2O.
	Fertilizer rates of the three later IRRI trials are not given (only that it was applied).
"

notes <- "
	Six field trials with the 20 genotypes of the OryzaSNP panel, under flooded and drought conditions.
	Variety names are harmonized between the files (e.g. Taichung-67 in TNAU is Tainung 67); GIDs have errors and are not used.
	Treatment vr in 2008DS is drought: the field was drained 4 weeks after transplanting.
	2009WS has no replicate column; it is derived from the plot numbers (20 plots per replicate).
	2008DS, Moroberekan under drought: straw of 30 to 54 t/ha and the harvest index are set to NA.
	TNAU 2010WS: zeros of Nipponbare without plot weights, and one flowering date of 0, are set to NA.
	TNAU 2011WS: yield and straw of two plots harvested on 0.16 m2 (up to 26 t/ha straw) are set to NA.
	TNAU flowering_days are counted from emergence, not from sowing.
	Root dry weight per 20 x 20 cm monolith is converted to kg/ha.
	Management is from the data files; fertilizer, coordinates and sampling days are from the paper.
	Missing: harvest dates of 2008DS, 2009DS, 2009WS and the 2010DS drought trial.
	NOT PROCESSED: Ibadan and Barwale (yield per plant), lysimeter, container and SNP files, TNAU roots.
"

	uri <- "doi:10.7910/DVN/28094"
	group <- "varieties_other"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=0,
		data_organization = "IRRI",
		publication = "doi:10.1371/journal.pone.0124127",
		project = "GCP G3008.06",
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "variety;stress",
		response_vars = "yield;dmy_residue;harvest_index;flowering_days;plant_height",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 80
	)

	f1 <- ff[basename(ff) == "OryzaSNP lowland field 2008DS_MODIFIED BY whe.xls"]
	f2 <- ff[basename(ff) == "OryzaSNP lowland field 2009DS_mod.xls"]
	f3 <- ff[basename(ff) == "OryzaSNP lowland field 2009WS_mod.xls"]
	f4 <- ff[basename(ff) == "OryzaSNP lowland field 2010DS_mod.xls"]
	f5 <- ff[basename(ff) == "TNAU Oryza SNP 2010-2011 Wet season.xls"]
	f6 <- ff[basename(ff) == "TNAU Oryza SNP 2011-2012 Wet season.xls"]

	r1 <- carobiner::read.excel(f1, sheet="Observation")
	r2 <- carobiner::read.excel(f2, sheet="Observation")
	r3 <- carobiner::read.excel(f3, sheet="Observation")
	r4 <- carobiner::read.excel(f4, sheet="Observation")
	r5 <- carobiner::read.excel(f5, sheet="Observation")
	r6 <- carobiner::read.excel(f6, sheet="Observation")

	d1 <- data.frame(
		trial_id = "IRRI_2008DS",
		plot_id = as.character(r1$Plot),
		treatment = r1$Trt,
		rep = as.integer(r1$Rep),
		original_name = trimws(r1$Name),
		yield = r1$yield * 10,
		dmy_residue = r1$strawbiomass * 10,
		harvest_index = r1$HI * 100,
		flowering_days = r1$DTF,
		planting_date = "2008-01-14",
		transplanting_date = "2008-02-07",
		plot_area = 2.25,
		N_fertilizer = 80,
		P_fertilizer = 40 / 2.29,
		K_fertilizer = 40 / 1.2051,
		N_splits = 2L
	)

	d2 <- data.frame(
		trial_id = "IRRI_2009DS",
		plot_id = as.character(r2$plot),
		treatment = r2$trt,
		rep = as.integer(r2$rep),
		original_name = trimws(r2[["entry name"]]),
		yield = r2[["yield (g/m2)"]] * 10,
		harvest_index = r2$HI * 100,
		flowering_days = r2$dtf,
		planting_date = "2008-12-19",
		transplanting_date = "2009-01-20",
		plot_area = 3.75
	)

	d3 <- data.frame(
		trial_id = "IRRI_2009WS",
		plot_id = as.character(r3$PLOTNO),
		treatment = r3$Trt,
		# every 20 plots have each of the 20 genotypes once
		rep = as.integer(ceiling(r3$PLOTNO / 20)),
		original_name = trimws(r3$Designation),
		plant_height = r3[["ave plt ht"]],
		flowering_days = r3$dtf,
		yield = r3[["yield (g/m2)"]] * 10,
		dmy_residue = r3[["straw (g/m2)"]] * 10,
		harvest_index = r3$HI * 100,
		planting_date = "2009-06-22",
		transplanting_date = "2009-07-14",
		plot_area = 3
	)

	d4 <- data.frame(
		trial_id = "IRRI_2010DS",
		plot_id = as.character(r4$Plot),
		treatment = r4$Trt,
		rep = as.integer(r4$REP),
		original_name = trimws(r4$DESIGNATION),
		plant_height = r4[["ave ht"]],
		harvest_date = as.character(as.Date(r4[["harv. Date"]])),
		yield = r4[["yield g/m2"]] * 10,
		dmy_residue = r4[["straw g/m2"]] * 10,
		harvest_index = r4$HI * 100,
		flowering_days = r4$dtf,
		planting_date = "2009-12-18",
		transplanting_date = "2010-01-10",
		plot_area = 3
	)

	d5 <- data.frame(
		trial_id = "TNAU_2010WS",
		plot_id = as.character(r5$PLOT),
		treatment = r5$TRT,
		rep = as.integer(r5$REP),
		original_name = trimws(r5[["ENTRY NAME"]]),
		harvest_date = as.character(as.Date(r5[["Harvest Date"]])),
		flowering_days = r5$DFF,
		plant_height = r5$PH,
		tiller_number = r5$NOT,
		panicles_plant = r5$NPT,
		panicle_length = r5$PL,
		# filled grains + chaff
		spikelets_per_panicle = r5$NOG + r5$NOC,
		grain_fill = r5$SF,
		yield = r5[["Grain yield kg/ha"]],
		dmy_residue = r5[["Straw yield kg/ha"]],
		harvest_index = r5$HI * 100,
		planting_date = "2010-09-17",
		plot_area = 0.8,
		N_fertilizer = ifelse(r5$TRT == "FC", 50, 75),
		P_fertilizer = 25 / 2.29,
		K_fertilizer = ifelse(r5$TRT == "FC", 25, 38) / 1.2051
	)
	d5$flowering_days[d5$flowering_days == 0] <- NA
	# plots 67 and 108 (Nipponbare) have yield = 0 and straw = 0, but no plot weights
	i <- d5$yield == 0
	d5$yield[i] <- d5$dmy_residue[i] <- NA

	d6 <- data.frame(
		trial_id = "TNAU_2011WS",
		plot_id = as.character(r6$Plot),
		treatment = r6$Trt,
		rep = as.integer(r6$REP),
		original_name = trimws(r6[["ENTRY NAME"]]),
		harvest_date = as.character(as.Date(as.character(r6[["Harvest Date"]]), "%Y%m%d")),
		plant_height = r6$PH,
		tiller_number = r6$NOT,
		panicles_plant = r6$NPT,
		panicle_length = r6$PL,
		grain_fill = r6$SF,
		yield = r6[["GY (kg/ha)"]],
		dmy_residue = r6[["SY (kg/ha)"]],
		harvest_index = r6$HI * 100,
		planting_date = "2011-09-21",
		plot_area = 0.8,
		N_fertilizer = ifelse(r6$Trt == "C", 50, 75),
		P_fertilizer = 25 / 2.29,
		K_fertilizer = ifelse(r6$Trt == "C", 25, 38) / 1.2051
	)
	# plots 49 (Pokkali) and 123 (Moroberekan); extrapolated from 0.16 m2
	i <- d6$dmy_residue > 10000
	d6$yield[i] <- d6$dmy_residue[i] <- NA

	d <- carobiner::bindr(d1, d2, d3, d4, d5, d6)

	# Moroberekan in the 2008DS drought treatment
	i <- which(d$dmy_residue > 30000)
	d$dmy_residue[i] <- d$harvest_index[i] <- NA

	vars <- data.frame(
		original_name = c("Aswina", "Azucena", "Cypress", "Dom Sufid", "Dular", "FR13A", "IR 64", "IR64", "LTH",
			"M 202", "M202", "Minghui", "Minghui 63", "Minghui 63 (Mh 63)", "Moroberakan", "Moroberekan", "N22",
			"Nipponbare", "Pokkali", "Rayada", "Sadu Cho", "Saducho", "SHZ 2", "Shan Huang Zhan 2 (Shz 2)",
			"Swarna", "Taichung-67", "Tainung 67", "Tainung 67 (Tng 67)", "Zhenshan", "Zhenshan 973", "Zhenshan 97B"),
		variety = c("Aswina", "Azucena", "Cypress", "Dom Sufid", "Dular", "FR13A", "IR64", "IR64", "LTH",
			"M202", "M202", "Minghui 63", "Minghui 63", "Minghui 63", "Moroberekan", "Moroberekan", "N22",
			"Nipponbare", "Pokkali", "Rayada", "Sadu Cho", "Sadu Cho", "Shan Huang Zhan 2", "Shan Huang Zhan 2",
			"Swarna", "Tainung 67", "Tainung 67", "Tainung 67", "Zhenshan 97B", "Zhenshan 97B", "Zhenshan 97B")
	)
	d <- merge(d, vars, by="original_name", all.x=TRUE)
	d$original_name <- NULL

	trials <- data.frame(
		trial_id = c("IRRI_2008DS", "IRRI_2009DS", "IRRI_2009WS", "IRRI_2010DS", "TNAU_2010WS", "TNAU_2011WS"),
		season = c("dry", "dry", "wet", "dry", "wet", "wet"),
		# IRRI: drained 4 weeks after transplanting
		drought_onset = c(52, 60, 50, 51, NA, NA),
		planting_method = c("transplanting", "transplanting", "transplanting", "transplanting", "direct seeding", "direct seeding"),
		row_spacing = c(25, 25, 25, 25, NA, NA),
		yield_moisture = 14,
		country = c("Philippines", "Philippines", "Philippines", "Philippines", "India", "India"),
		adm1 = c("Laguna", "Laguna", "Laguna", "Laguna", "Tamil Nadu", "Tamil Nadu"),
		adm2 = c("Los Baños", "Los Baños", "Los Baños", "Los Baños", "Ramanathapuram", "Ramanathapuram"),
		location = c("IRRI, Los Banos", "IRRI, Los Banos", "IRRI, Los Banos", "IRRI, Los Banos", "ARS Paramakudi", "ARS Paramakudi"),
		# from the paper: 14°10'N, 121°15'E and 9°33'N, 78°35'E
		latitude = c(14.1667, 14.1667, 14.1667, 14.1667, 9.55, 9.55),
		longitude = c(121.25, 121.25, 121.25, 121.25, 78.5833, 78.5833)
	)
	d <- merge(d, trials, by="trial_id", all.x=TRUE)

	d$stress <- ifelse(tolower(d$treatment) %in% c("c", "control", "fc"), "none", "drought")
	d$drought_onset[d$stress == "none"] <- NA
	d$flooded <- d$stress == "none"
	d$irrigated <- TRUE
	d$geo_from_source <- TRUE
	d$geo_uncertainty <- 2000
	d$crop <- "rice"
	d$yield_part <- "grain"
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$record_id <- 1:nrow(d)

	## root traits by soil layer. The monolith is 20 x 20 cm; 1 g is 250 kg/ha
	x1 <- data.frame(
		trial_id = "IRRI_2008DS",
		plot_id = as.character(r1$Plot),
		treatment = r1$Trt,
		DAP = 72L,
		depth_top = rep(c(0, 10, 20, 30), each=nrow(r1)),
		depth_bottom = rep(c(10, 20, 30, 45), each=nrow(r1)),
		root_length_density = c(r1[["RLD0-10"]], r1[["RLD10-20"]], r1[["RLD20-30"]], r1[["RLD30-45"]]),
		dmy_roots = c(r1[["RDW0-10"]], r1[["RDW10-20"]], r1[["RDW20-30"]], r1[["RDW30-45"]]) * 250
	)
	x2 <- data.frame(
		trial_id = "IRRI_2009DS",
		plot_id = as.character(r2$plot),
		treatment = r2$trt,
		DAP = 92L,
		depth_top = rep(c(0, 15, 30), each=nrow(r2)),
		depth_bottom = rep(c(15, 30, 45), each=nrow(r2)),
		root_length_density = c(r2[["RLD 0-15"]], r2[["RLD 15-30"]], r2[["RLD 30-45"]])
	)
	x3 <- data.frame(
		trial_id = "IRRI_2009WS",
		plot_id = as.character(r3$PLOTNO),
		treatment = r3$Trt,
		DAP = 94L,
		depth_top = rep(c(0, 15, 30, 45), each=nrow(r3)),
		depth_bottom = rep(c(15, 30, 45, 60), each=nrow(r3)),
		root_length_density = c(r3[["RLD 0-15"]], r3[["RLD 15-30"]], r3[["RLD 30-45"]], r3[["RLD 45-60"]]),
		root_laterals = c(r3[["% laterals 0-15"]], r3[["% laterals 15-30"]], r3[["% laterals 30-45"]], r3[["% laterals 45-60"]])
	)
	x4 <- data.frame(
		trial_id = "IRRI_2010DS",
		plot_id = as.character(r4$Plot),
		treatment = r4$Trt,
		DAP = 83L,
		depth_top = rep(c(0, 15, 30), each=nrow(r4)),
		depth_bottom = rep(c(15, 30, 45), each=nrow(r4)),
		root_length_density = c(r4[["RLD 0-15"]], r4[["RLD 15-30"]], r4[["RLD 30-45"]])
	)
	x5 <- data.frame(
		trial_id = "IRRI_2009WS",
		plot_id = as.character(r3$PLOTNO),
		treatment = r3$Trt,
		date = "2009-09-18",
		canopy_temperature = r3[["canopy temp 9.18.09"]]
	)
	dlong <- carobiner::bindr(x1, x2, x3, x4, x5)
	dlong <- dlong[!(is.na(dlong$root_length_density) & is.na(dlong$dmy_roots) & is.na(dlong$canopy_temperature)), ]
	dlong <- merge(dlong, d[, c("trial_id", "plot_id", "treatment", "record_id")], by=c("trial_id", "plot_id", "treatment"))
	dlong$trial_id <- dlong$plot_id <- dlong$treatment <- NULL

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
