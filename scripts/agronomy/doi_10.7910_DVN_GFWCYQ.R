# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Yield stability assessment -- Rice and Pearl millet data

1. Sadoré , Niger: Data are from field experiments carried out at ICRISAT research station (13.25°N, 2.283°E, 240 m above sea level) under rainfed conditions. Experimental design: factorial combination of two plant densities [10,000 pockets ha–1 (PDENS1) and 15,000 pockets ha–1 (PDENS2)] with three levels of fertilization [control (no fertilizer), one microdose of 2 g diammonium phosphate (DAP), and one microdose of 6 g of 15-15-15 NPK per planting hole] and two levels of crop residue (CR) management (with and without CR retention). For each level of CR management, the treatments were organized in a randomized complete block design with three replications (individual plot size of 7 m × 7 m). The pearl millet variety grown was Haïni Kirey Précoce.

 2. Ndiaye, Senegal: Data are from field experiments established at the AfricaRice research station (16.219°N, 16.278°W, 12 m above sea level) as a continuous double cropping system during the wet season and the hot dry season. Experimental design: randomized complete block design with six treatments and four replications (individual plot size of 5 m × 5 m). Fertilizer treatments included (T1) 0–0–0 kg NPK/ha, (T2) 60-26-50 kg NPK/ha, (T5 120-26-50 kg NPK/ha, and (T6) 180-26-50 kg NPK/ha. Inorganic fertilizers used were urea (46 % N), DAP (46 % P), and potassium chloride (KCI, 51 % K). All treatments were fully irrigated from transplanting until 14 days prior to maturity. The rice variety grown was Sahel 108 (IR 13240–108-2-2-3).
"

notes <- "
	Two long-term research station trials from Kouadio et al. (2025, doi:10.1371/journal.pone.0317170): rice at Ndiaye, Senegal (2015-2022) and pearl millet at Sadoré, Niger (2011-2018).
	Sadoré microdose nutrient rates (T1 = 2 g DAP + 1 g urea/pocket; T2 = 6 g NPK 15-15-15/pocket), sowing dates, residue rates (0.8 / 1.4 t/ha), and plant densities (2 plants/pocket -> 20,000 and 30,000 plants/ha) are from paper Table 1.
	Ndiaye transplanting density (25 hills/m2 x 2 seedlings/hill = 500,000 plants/ha), puddled land prep, 3 N splits, and residue removal are from paper Section 2.1.2 and Table 2.
	Topsoil properties (Sadoré 5-10 cm; Ndiaye 0-21 cm) are from paper Table 3, with SOM/SOC converted from g/kg to % and total N from g/kg to mg/kg.
	Yield and biomass are treatment means across replicates; SD Observed Yield stored in uncertainty (uncertainty_type = 'SD'); biomass moisture basis is unstated so stored as y_total.
	Missing: harvest_date, yield_moisture.
	NOT PROCESSED
	data_NDiaye_Senegal.xlsx and data_Sadore_Niger.xlsx: Simulated Yield, Simulated Aboveground Biomass (modeled APSIM outputs), and SD Observed Biomass.
	dictionary.xlsx: variable list only.
"

	uri <- "doi:10.7910/DVN/GFWCYQ"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "ICRISAT;AfricaRice",
		publication = "doi:10.1371/journal.pone.0317170",
		project = NA,
		carob_effort = NA,
		carob_date = "2025-08-20",
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "N_fertilizer;P_fertilizer;K_fertilizer;plant_density;residue_prevcrop_used",
		response_vars = "yield;y_total",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 100
	)

	f1 <- ff[basename(ff) == "data_NDiaye_Senegal.xlsx"]
	f2 <- ff[basename(ff) == "data_Sadore_Niger.xlsx"]

	r1 <- carobiner::read.excel(f1, fix_names=TRUE)
	r2 <- carobiner::read.excel(f2, fix_names=TRUE)

	# 1. Ndiaye, Senegal (rice, 2015-2022)
	n1 <- ifelse(grepl("T2", r1$Fertilizer.treatment), 60,
		ifelse(grepl("T5", r1$Fertilizer.treatment), 120,
		ifelse(grepl("T6", r1$Fertilizer.treatment), 180, 0)))
	p1 <- ifelse(grepl("T2|T5|T6", r1$Fertilizer.treatment), 26, 0)
	k1 <- ifelse(grepl("T2|T5|T6", r1$Fertilizer.treatment), 50, 0)

	d1 <- data.frame(
		trial_id = "Ndiaye",
		country = "Senegal",
		location = "Ndiaye",
		longitude = -16.278,
		latitude = 16.219,
		elevation = 12,
		geo_from_source = TRUE,
		planting_date = as.character(r1$Year),
		season = ifelse(grepl("Dry", r1$Cropping.season), "dry", "wet"),
		crop = "rice",
		variety = "Sahel 108",
		plot_area = 25, # 5 m x 5 m
		land_prep_method = "puddled",
		planting_method = "transplanting",
		# Paper Table 2: 25 hills/m2 x 2 seedlings/hill = 500,000 plants/ha
		plant_density = 500000,
		residue_prevcrop_used = FALSE,
		residue_prevcrop = 0,
		treatment = ifelse(n1 > 0, paste0("N", n1, "P", p1, "K", k1), "control"),
		N_fertilizer = n1,
		P_fertilizer = p1,
		K_fertilizer = k1,
		N_splits = ifelse(n1 > 0, 3L, 0L),
		fertilizer_type = ifelse(n1 > 0, "DAP; KCl; urea", "none"),
		y_total = r1$Avg.Observed.Aboveground.Biomass.t.ha * 1000,
		yield = r1$Avg.Observed.Yield.t.ha * 1000,
		uncertainty = r1$SD.Observed.Yield.t.ha * 1000,
		uncertainty_type = "SD",
		yield_part = "grain",
		yield_isfresh = NA,
		irrigated = TRUE,
		on_farm = FALSE,
		is_survey = FALSE
	)

	# 2. Sadoré, Niger (pearl millet, 2011-2018)
	# Paper Table 1: T1 = 2 g DAP + 1 g urea/pocket (0.82 g N, 0.402 g P/pocket);
	# T2 = 6 g NPK 15-15-15/pocket (0.90 g N, 0.393 g P, 0.747 g K/pocket).
	# PDENS_1 = 10,000 pockets/ha (20,000 plants/ha); PDENS_2 = 15,000 pockets/ha (30,000 plants/ha).
	pockets <- ifelse(grepl("PDENS_1", r2$Plant.density), 10000, 15000)
	ftrt2 <- trimws(r2$Fertilizer.treatment)
	cr_used <- grepl("Yes", r2$Crop.residue.retention)
	sow_dates <- c(
		"2011"="2011-06-20", "2012"="2012-06-12", "2013"="2013-07-02", "2014"="2014-06-01",
		"2015"="2015-07-09", "2016"="2016-06-15", "2017"="2017-06-14", "2018"="2018-06-24"
	)

	d2 <- data.frame(
		trial_id = "Sadore",
		country = "Niger",
		location = "Sadoré",
		longitude = 2.283,
		latitude = 13.25,
		elevation = 240,
		geo_from_source = TRUE,
		planting_date = unname(sow_dates[as.character(r2$Year)]),
		crop = tolower(r2$Crop),
		variety = "Haïni Kirey Précoce",
		plot_area = 49, # 7 m x 7 m
		plant_density = pockets * 2,
		residue_prevcrop_used = cr_used,
		# Paper Section 2.1.2 & Table 1: 0.8 t/ha in T0, 1.4 t/ha in fertilized microdose plots
		residue_prevcrop = ifelse(!cr_used, 0, ifelse(ftrt2 == "T0", 800, 1400)),
		treatment = ifelse(ftrt2 == "T0", "control", ftrt2),
		N_fertilizer = ifelse(ftrt2 == "T0", 0, ifelse(ftrt2 == "T1", 0.00082 * pockets, 0.00090 * pockets)),
		P_fertilizer = ifelse(ftrt2 == "T0", 0, ifelse(ftrt2 == "T1", 0.000402 * pockets, 0.000393 * pockets)),
		K_fertilizer = ifelse(ftrt2 == "T2", 0.000747 * pockets, 0),
		fertilizer_type = ifelse(ftrt2 == "T0", "none", ifelse(ftrt2 == "T1", "DAP; urea", "NPK")),
		y_total = r2$Avg.Observed.Aboveground.Biomass.t.ha * 1000,
		yield = r2$Avg.Observed.Yield.t.ha * 1000,
		uncertainty = r2$SD.Observed.Yield.t.ha * 1000,
		uncertainty_type = "SD",
		yield_part = "grain",
		yield_isfresh = NA,
		irrigated = FALSE,
		on_farm = FALSE,
		is_survey = FALSE
	)

	d <- carobiner::bindr(d1, d2)

	# Topsoil properties from Kouadio et al. (2025) Table 3 (g/kg -> % for SOM/SOC; g/kg -> mg/kg for N)
	soil <- data.frame(
		location = c("Sadoré", "Ndiaye"),
		depth_top = c(5, 0),
		depth_bottom = c(10, 21),
		soil_bd = c(1.55, 1.50),
		soil_clay = c(9.1, 40.0),
		soil_sand = c(85.5, 16.0),
		soil_texture = c("loamy sand", "silty clay"),
		soil_SOM = c(NA_real_, 1.6),
		soil_SOC = c(0.26, 0.93),
		soil_N = c(200, 1000)
	)
	d <- merge(d, soil, by="location", all.x=TRUE)

	carobiner::write_files(path, meta, d, notes=notes)
}

