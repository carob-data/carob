# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Effect of Climate-Smart Agriculture Practices on Climate Change Adaptation, Greenhouse Gas Mitigation and Economic Efficiency of Rice-Wheat System in India

Conventional rice–wheat (RW) rotation in the Indo-Gangetic Plains (IGP)  of South Asia is tillage, water, energy, and capital intensive. Coupled with these, crop residue burning contributes significantly to greenhouse gas (GHG) emission and environmental pollution. So, to evaluate the GHG mitigation potential of various climate-smart agricultural practices (CSAPs), an on-farm research trial was conducted during 2014–2017 in Karnal, India. Six management scenarios (portfolios of practices), namely, Sc1—business as usual (BAU)/conventional tillage (CT) without residue, Sc2—CT with residue, Sc3—reduced tillage (RT)with residue + recommended dose of fertilizer (RDF), —RT/zero tillage (ZT) with residue + RDF, Sc5—ZT with residue + RDF + GreenSeeker + Tensiometer, and Sc6—Sc5 + nutrient-expert tool, were included. The global warming potential (GWP) of the RW system under CSAPs (Sc4, Sc5, and Sc6) and the improved BAU (Sc2 and Sc3) were 33–40% and 4–26% lower than BAU (7653 kg CO2 eq./ha/year), respectively. This reflects that CSAPs have the potential to mitigate GWP by ~387 metric tons (Mt) CO2 eq./year from the 13.5 Mha RW system of South Asia. 
Lower GWP under CSAPs resulted in 36–44% lower emission intensity (383 kg CO2 eq./Mg/year) compared to BAU (642 kg CO2 eq./Mg/year). Meanwhile, the N-factor productivity and eco-efficiency of the RW system under CSAPs were 32–57% and 70–105% higher than BAU, respectively, which reflects that CSAPs are more economically and environmentally sustainable than BAU. The wheat yield obtained under various CSAPs was 0.62 Mg/ha and 0.84 Mg/ha higher than BAU during normal and bad years (extreme weather events), respectively. Thus, it is evident that CSAPs can cope better with climatic extremes than BAU. Therefore, a portfolio of CSAPs should be promoted in RWbelts for more adaptation and climate change mitigation. (2021-12-14)
"

issues <- "
	Control (0-N omission) plots are not described in doi:10.3390/agriculture11121269; P_fertilizer and K_fertilizer are assumed equal to the host scenario, and shared control yields within each trial_id x rep are deduplicated.
	2016-17 rice 0-N control yields equal 2014-15 values minus 0.07 t/ha across all scenarios and reps.
	2016-17 rice N uptake columns contain control-yield values and wheat N uptake is blank; set grain_N, residue_N, crop_N to NA for 2016-17.
	2016-17 wheat straw yield equals REY in reps 1-2 and ~12.5 t/ha in rep 3; kept as reported.
	Replications 1-3 correspond to villages Anjanthali, Birnarayana, and Chandsamand, but village-to-rep mapping is not given.
"

notes <- "
	Processed all three trial years (2014-15, 2015-16, 2016-17) for both rice and wheat from Excel workbook.
	Paired 0-N omission control plot yields (used for agronomic N efficiency in the workbook) were added as separate N_fertilizer = 0 rows (deduplicated within trial_id x rep) with host scenario P and K rates.
	P2O5/K2O rates (converted to elemental P/K), tillage, planting method, residue management, seed rate, and plot area from Table 1 and Methods of doi:10.3390/agriculture11121269.
	2014-15 and 2015-16 grain and straw N uptake (kg/ha) converted to grain_N and residue_N (mg/g) and summed to crop_N (kg/ha).
	Georeferenced to Karnal district (geo_from_source = FALSE).
	MISSING: exact planting/harvest dates, yield moisture, and village-level coordinates.
	NOT PROCESSED: Pooled_3 years, PCA, PCA_HID*: multi-year averages and PCA outputs derived from annual sheets.
	NOT PROCESSED: System rows, REY, WUE, energy, and modelled CCAFS-MOT GHG columns: derived or modelled values.
"

	uri <- "hdl:11529/10548753"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		project = NA,
		publication = "doi:10.3390/agriculture11121269",
		data_organization = "HAU;ICAR;CIMMYT",
		data_type = "on-farm experiment",
		treatment_vars = "treatment;land_prep_method;planting_method;previous_crop_residue_management;N_fertilizer;P_fertilizer;K_fertilizer",
		response_vars = "yield;y_residue",
		carob_contributor = "Shumirai Manzvera",
		carob_effort = NA,
		carob_date = "2023-12-12"
	)

	f <- ff[basename(ff) == "Agriculture_11-0-1269_Kakraliya et al 2021.xlsx"]

	r14r <- carobiner::read.excel(f, sheet="2014-15", skip=1, n_max=18)
	r14w <- carobiner::read.excel(f, sheet="2014-15", skip=22, n_max=18)
	r15r <- carobiner::read.excel(f, sheet="2015-16", skip=1, n_max=18)
	r15w <- carobiner::read.excel(f, sheet="2015-16", skip=22, n_max=18)
	r16r <- carobiner::read.excel(f, sheet="2016-17", skip=1, n_max=18)
	r16w <- carobiner::read.excel(f, sheet="2016-17", skip=22, n_max=18)

	# Extract standardized rice or wheat block from an annual sheet
	extract_block <- function(r, crop, yr, has_n_uptake) {
		n_col <- grep("Nitrogen|Applied N|^\\.\\.\\.3$", names(r))[1]
		y_col <- grep("grain yield$", names(r))[1]
		irr_col <- grep("^irrigation", names(r), ignore.case=TRUE)[1]
		rain_col <- grep("^Rainfall", names(r), ignore.case=TRUE)[1]
		yld <- as.numeric(r[[y_col]]) * 1000
		strw <- as.numeric(r[["straw yield (t/ha)"]]) * 1000
		nu_g <- if (has_n_uptake) as.numeric(r[["N uptake grain"]]) else rep(NA_real_, nrow(r))
		nu_s <- if (has_n_uptake) as.numeric(r[["N uptake straw"]]) else rep(NA_real_, nrow(r))
		data.frame(
			year = yr,
			crop = crop,
			sc = as.integer(r[["Scenario"]]),
			rep = as.integer(r[["Replication"]]),
			N_fertilizer = as.numeric(r[[n_col]]),
			yield = yld,
			y_residue = strw,
			control_yield = as.numeric(r[["grain yield in control plot"]]) * 1000,
			# Convert N uptake (kg/ha) to tissue concentration (mg/g) and total aboveground uptake (kg/ha)
			grain_N = nu_g / yld * 1000,
			residue_N = nu_s / strw * 1000,
			crop_N = nu_g + nu_s,
			variable_cost = as.numeric(r[["total cost (USD/ha)"]]),
			net_benefit = as.numeric(r[["Net Return (USD/ha)"]]),
			irrigation_amount = as.numeric(r[[irr_col]]),
			rain = as.numeric(r[[rain_col]])
		)
	}

	d <- rbind(
		extract_block(r14r, "rice",  1L, TRUE),
		extract_block(r14w, "wheat", 1L, TRUE),
		extract_block(r15r, "rice",  2L, TRUE),
		extract_block(r15w, "wheat", 2L, TRUE),
		extract_block(r16r, "rice",  3L, FALSE),
		extract_block(r16w, "wheat", 3L, FALSE)
	)

	# Treatment management details from Table 1 and Section 2.5 of doi:10.3390/agriculture11121269
	sc_labels <- c(
		"Sc1: CT, residue removed",
		"Sc2: CT, residue incorporated",
		"Sc3: RT, residue incorporated + RDF",
		"Sc4: RT rice / ZT wheat, residue retained + RDF",
		"Sc5: ZT, residue retained + RDF + GreenSeeker + tensiometer",
		"Sc6: ZT, residue retained + Nutrient Expert + GreenSeeker + tensiometer"
	)
	d$treatment <- sc_labels[d$sc]
	d$land_prep_method <- ifelse(
		d$crop == "rice",
		c("puddled", "puddled", "reduced tillage", "reduced tillage", "none", "none")[d$sc],
		c("conventional", "conventional", "reduced tillage", "none", "none", "none")[d$sc]
	)
	d$planting_method <- ifelse(
		d$crop == "rice",
		c("transplanting", "transplanting", "direct seeding", "direct seeding", "direct seeding", "direct seeding")[d$sc],
		c("broadcasting", "broadcasting", "drilling", "drilling", "drilling", "drilling")[d$sc]
	)
	d$previous_crop_residue_management <- c("removed", "incorporated", "incorporated", "retained", "retained", "retained")[d$sc]
	d$seed_rate <- ifelse(d$crop == "rice", c(12.5, 12.5, 20, 20, 20, 20)[d$sc], 100)
	d$fertilizer_type <- ifelse(d$sc %in% 1:2, "DAP;urea;ZnSO4", "DAP;KCl;urea;ZnSO4")
	d$N_splits <- 4L

	# P2O5 and K2O rates (kg/ha) by scenario, crop, and year from Table 1
	p2o5 <- ifelse(d$sc %in% 1:2, 58, ifelse(d$sc %in% 3:5, 60,
		ifelse(d$crop == "rice", c(39, 42, 44)[d$year], c(62, 58, 56)[d$year])))
	k2o <- ifelse(d$sc %in% 1:2, 0, ifelse(d$sc %in% 3:5, 60,
		ifelse(d$crop == "rice", c(70, 57, 57)[d$year], c(60, 55, 55)[d$year])))
	d$P_fertilizer <- p2o5 / 2.29
	d$K_fertilizer <- k2o / 1.2051

	# Rice planted in kharif (2014, 2015, 2016) and wheat in rabi (2014, 2015, 2016)
	d$planting_date <- c("2014", "2015", "2016")[d$year]
	d$season <- ifelse(d$crop == "rice", "kharif", "rabi")
	d$trial_id <- paste("Karnal", c("2014-15", "2015-16", "2016-17")[d$year], d$crop, sep="_")
	d$sc <- d$year <- NULL

	d$country <- "India"
	d$adm1 <- "Haryana"
	d$adm2 <- "Karnal"
	d$location <- "Karnal"
	d$longitude <- 76.990547
	d$latitude <- 29.685629
	d$geo_from_source <- FALSE

	d$plot_area <- 1000
	d$currency <- "USD"
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$irrigated <- TRUE
	d$yield_part <- "grain"
	d$yield_isfresh <- NA

	# Add deduplicated 0-N omission control plot records with host scenario P and K
	dc <- d
	dc$treatment <- paste0(dc$treatment, " (0-N control)")
	dc$N_fertilizer <- 0
	dc$N_splits <- 0L
	dc$fertilizer_type <- NA
	dc$yield <- dc$control_yield
	dc$y_residue <- NA
	dc$grain_N <- NA
	dc$residue_N <- NA
	dc$crop_N <- NA
	dc$variable_cost <- NA
	dc$net_benefit <- NA
	dc$plot_area <- NA
	dc <- dc[!duplicated(dc[, c("trial_id", "rep", "yield")]), ]

	d$control_yield <- NULL
	dc$control_yield <- NULL
	d <- rbind(d, dc)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
