# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Information is scarce for maize (Zea mays L.) response to nutrient application for many production areas in tropical Africa. Research was conducted to determine macronutrient response functions and to diagnose Mg-S-Zn-B deficiencies. Site-year x N-rate interactions within countries often accounted for little variation in yield relative to the N-rate effect. Country mean grain yield responses to N-rate were curvilinear to plateau, but linear in Malawi. Although mean yields differed, the response to N was similar for Kenya, Tanzania, and Zambia with a mean yield increase of 0.94 Mg ha-1 due to 50 kg ha-1 N compared with 1.59 Mg ha-1 for Malawi and Rwanda. Response to N was related to yield with no fertilizer applied (r = 0.40). Only Rwanda had mean responses to P and K with respective yield increases of 0.99 and 0.22 Mg ha-1 due to 15 kg ha-1. Application of Mg-S-Zn-B caused a mean yield increase of 0.73 Mg ha-1 in Rwanda but had no effect in other countries. Application of affordable fertilizer to twice as much land at 50% compared with 100% of the economically optimum rate results in mean gains of 50% for production and agronomic efficiency and 72% for profit/cost ratio. Soil test results were not related to response to applied nutrients but historical yield appears to be weakly predictive of N response. The determined country-level P and K response functions can be widely applied, except for Kenya, in consideration of other available information. The response to Mg-S-Zn-B in Rwanda needs further investigation.

Wortmann, C., C. Senkoro, A.R. Cyamweshi, C. Kibunja, D. Nkonde, M. Munthali, P. Nalivata, L.N. Nabahungu, K. Kaizzi. 2018. Maize-nutrient response functions for Eastern and Southern Africa. Agron. J. 110:2070-2079. doi:10.2134/agronj2018.04.0268

Also see: doi:10.21955/gatesopenres.1115299.1"

issues <- "
	Zambia 2015 trials leave column D blank for T = 16 (90N-15P-20K); assumed Diagnostic package (10 Mg, 15 S, 2.5 Zn, 0.5 B kg/ha) matching 2013-2014 T = 16.
	Kenya manure treatments without numeric rates (\"m\", \"Manure\") have OM_used = TRUE and OM_amount = NA; \"-int\" treatments indicate intercropping with unspecified companion crop.
	Zambia variety codes \"1\" and \"2\" are unlabelled in the workbook; kept as reported.
"

notes <- "
	Site coordinates, elevation, dates, and soil properties (Mehlich-3 available P mapped to soil_P) are extracted from Wortmann et al. (2018) (geo_from_source = FALSE).
	Diagnostic package rates (10 Mg, 15 S, 2.5 Zn, 0.5 B kg/ha; and 90 N, 15 P, 20 K where text-coded in Rwanda/Tanzania) follow Wortmann et al. (2018) and companion script doi:10.5061/dryad.3692hh9; non-diagnostic plots set to 0.
	Fixed Tanzania Daredo T = 12 rep 2 cell \"22.5     0\" to P = 22.5 and K = 0, Uyole 16 T = 14 rep 2 P = 14 to 15, and Mlingano 14 rep 2 T = 16 missing variety to \"Staha\" (all other Mlingano 14 rows are Staha).
	Fixed Malawi site codes (BDF15/BDFS15 -> Bunda, SLS15 -> Salima) and one spurious Malawi 100-kernel weight outlier (34210 -> 342.1 g/1000 seeds).
	MISSING: yield_moisture; variety in Malawi sheet (144 rows).
	NOT PROCESSED: Figures sheet (response-curve summary tables), Rainfall sheet (monthly totals for selected Tanzania/Zambia site-years), and per-plot Plant/PlantCount without harvest plot area.
	duplicate_in: 1026 records from Kenya are also in doi:10.7910/DVN/OTFXKE, a compilation that took 1026 records from this dataset.
"

	uri <- "doi:10.5061/dryad.fg15tg2"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=NA,
		related_to = "overlaps:doi_10.7910_DVN_OTFXKE",
		project = "Optimization of Fertilizer Recommendations in Africa",
		publication = "doi:10.2134/agronj2018.04.0268",
		data_organization = "UNL;TARI;RAB;ZARI;CARS;LUANAR;IITA;NARL",
		carob_contributor = "Effie Ochieng';Rachel Mukami",
		carob_effort = NA,
		carob_date = "2023-03-20",
		data_type = "experiment",
		response_vars = "yield",
		treatment_vars = "N_fertilizer;P_fertilizer;K_fertilizer;Mg_fertilizer;S_fertilizer;Zn_fertilizer;B_fertilizer;variety"
	)

	f <- ff[basename(ff) == "ESA Maize Fertilizer Response Data.xlsx"][1]

	r0 <- carobiner::read.excel(f, sheet = "Kenya")
	r1 <- carobiner::read.excel(f, sheet = "Malawi")
	r2 <- carobiner::read.excel(f, sheet = "Rwanda")
	r3 <- carobiner::read.excel(f, sheet = "Tanzania")
	r4 <- carobiner::read.excel(f, sheet = "Zambia")

## Kenya
	is_diag0 <- grepl("diag|15S", r0$Trt, ignore.case = TRUE) | grepl("diag", r0$Manure, ignore.case = TRUE)
	om_used0 <- grepl("man", r0$Trt, ignore.case = TRUE) | r0$Manure %in% c("2.5", "5", "m", "Manure", "manure 5t/ha")
	om_amt0 <- ifelse(!om_used0, 0,
		ifelse(r0$Manure == "2.5", 2500,
			ifelse(r0$Manure %in% c("5", "manure 5t/ha") | grepl("5t|5T", r0$Trt), 5000, NA_real_)))

	d0 <- data.frame(
		country = "Kenya",
		adm3 = carobiner::replace_values(trimws(sub("[0-9].*", "", r0$SY1)),
			c("Embu ATC", "EmbuKPS"), c("Embu", "Embu")),
		rep = as.integer(r0$R),
		treatment = ifelse(is.na(r0$Trt), paste0("T", r0$t), r0$Trt),
		N_fertilizer = as.numeric(r0$N),
		P_fertilizer = as.numeric(r0$P),
		K_fertilizer = as.numeric(r0$K),
		Mg_fertilizer = ifelse(is_diag0, 10, 0),
		S_fertilizer = ifelse(is_diag0, 15, 0),
		Zn_fertilizer = ifelse(is_diag0, 2.5, 0),
		B_fertilizer = ifelse(is_diag0, 0.5, 0),
		OM_used = om_used0,
		OM_type = ifelse(om_used0, "farmyard manure", "none"),
		OM_amount = om_amt0,
		variety = r0$Variety,
		yield = as.numeric(r0$GrainYld) * 1000,
		trial_id = r0$SY1
	)

	geo0 <- data.frame(
		adm3 = c("Eldoret", "Embu", "Kandara", "Kisii", "Kitale", "Machakos", "Njoro"),
		latitude = c(0.569, -0.494, -0.465, -0.682, 1.000, -1.539, -0.344),
		longitude = c(35.308, 37.452, 37.719, 34.766, 34.992, 37.252, 35.946),
		elevation = c(2150, 1500, 1125, 1450, 1863, 1585, 2170),
		soil_pH = c(5.0, 6.2, 5.6, 6.0, 5.4, 6.2, 5.7),
		soil_P = c(22.9, 15.6, 64.9, 144.1, 15.2, 14.6, 7.6),
		soil_K = c(569, 261, 281, 421, 239, 314, 768)
	)
	d0 <- merge(d0, geo0, by = "adm3", all.x = TRUE)

	dd0 <- data.frame(
		trial_id = c("Eldoret14", "Embu ATC15", "EmbuKPS15", "Kandara14", "Kandara15SR", "Kisii14", "Kitale15", "Machakos", "Njoro14"),
		planting_date = c("2014-06-19", "2015-03-31", "2015-03-31", "2014-03-27", "2015-10-02", "2014-04-03", "2015-04-28", "2015-04-08", "2014-04-23"),
		harvest_date = c("2014", "2015-07-10", "2015-07-10", "2014-07-15", "2016-01-27", "2014", "2015", "2015-07-12", "2014-11-14")
	)
	d0 <- merge(d0, dd0, by = "trial_id", all.x = TRUE)

## Malawi
	d1 <- data.frame(
		country = "Malawi",
		location = ifelse(grepl("^BDF", r1$L), "Bunda", "Salima"),
		adm1 = ifelse(grepl("^BDF", r1$L), "Lilongwe", "Salima"),
		rep = as.integer(r1$r),
		treatment = paste0("T", r1$t),
		N_fertilizer = as.numeric(r1$N),
		P_fertilizer = as.numeric(r1$P),
		K_fertilizer = as.numeric(r1$K),
		Mg_fertilizer = 0,
		S_fertilizer = 0,
		Zn_fertilizer = 0,
		B_fertilizer = 0,
		OM_used = FALSE,
		OM_type = "none",
		OM_amount = 0,
		seed_weight = as.numeric(r1[["100-kernel wt"]]) * 10,
		yield = as.numeric(r1$GrainYld) * 1000,
		trial_id = r1$L
	)

	dd1 <- data.frame(
		trial_id = c("BDF15", "BDFS15", "SLS15"),
		planting_date = c("2015-01-05", "2015-01-05", "2015-01-25"),
		harvest_date = c("2015-04-25", "2015-04-25", "2015-05-12")
	)
	d1 <- merge(d1, dd1, by = "trial_id", all.x = TRUE)

	geo1 <- data.frame(
		location = c("Bunda", "Salima"),
		soil_pH = c(5.6, 6.4),
		soil_P = c(13.3, 10.7),
		soil_K = c(113, 156),
		latitude = c(-14.170, -14.054),
		longitude = c(33.740, 33.740),
		elevation = c(1150, 1240)
	)
	d1 <- merge(d1, geo1, by = "location", all.x = TRUE)

## Rwanda
	is_diag2 <- r2$K == "D" | r2$Treatment == "Diagnostic"
	k2 <- r2$K
	k2[k2 == "D"] <- "20"

	d2 <- data.frame(
		country = "Rwanda",
		adm2 = carobiner::fix_name(r2$District, "title"),
		variety = r2$Variety,
		rep = as.integer(r2$Rep),
		treatment = r2$Treatment,
		N_fertilizer = as.numeric(r2$N),
		P_fertilizer = as.numeric(r2$P),
		K_fertilizer = as.numeric(k2),
		Mg_fertilizer = ifelse(is_diag2, 10, 0),
		S_fertilizer = ifelse(is_diag2, 15, 0),
		Zn_fertilizer = ifelse(is_diag2, 2.5, 0),
		B_fertilizer = ifelse(is_diag2, 0.5, 0),
		OM_used = FALSE,
		OM_type = "none",
		OM_amount = 0,
		yield = as.numeric(r2$GrainYld) * 1000
	)
	d2$season_dist <- trimws(paste(r2$Season, d2$adm2))
	# distinguish multiple on-farm trials per district-season anonymously (no farmer PII)
	farm_num <- as.integer(factor(paste(r2$Sy, r2$Sector, r2[["Farmer name"]])))
	d2$trial_id <- paste0(d2$season_dist, "_F", farm_num)

	dd2 <- data.frame(
		season_dist = c("2014B Ngoma", "2014B Nyagatare", "2015 B Ngoma", "2015 B Nyagatare", "2015 B Musanze", "2015A Bugesera", "2015A Ngoma", "2015A Nyagatare", "2015A Burera", "2015A Musanze", "2015A Huye"),
		planting_date = c("2014-03-09", "2013-11-03", "2015-02-27", "2015-02-24", "2015-02-10", "2014-03-10", "2014-09-26", "2014-09-22", "2014-09-18", "2014-10-09", "2015-03-04"),
		harvest_date = c("2014-07-29", "2014-07-24", "2015-07-16", "2015-07-21", "2015-08-11", "2015-02-06", "2015-02-10", "2015-02-03", "2015-02-26", "2015-03-02", "2015-07-23")
	)
	d2 <- merge(d2, dd2, by = "season_dist", all.x = TRUE)
	d2$season_dist <- NULL

	geo2 <- data.frame(
		adm2 = c("Ngoma", "Nyagatare", "Musanze", "Bugesera", "Burera", "Huye"),
		latitude = c(-2.227, -1.516, -1.513, -2.239, -1.491, -2.539),
		longitude = c(30.417, 30.284, 29.597, 30.067, 29.877, 29.741),
		elevation = c(1458, 1500, 1930, 1369, 2096, 1630),
		soil_P = c(6.4, 9.5, 28.6, 11.1, NA, 6.4),
		soil_K = c(114, 114, 225, 119, NA, 114)
	)
	d2 <- merge(d2, geo2, by = "adm2", all.x = TRUE)

## Tanzania
	is_diag3 <- r3$N %in% c("Diagnostic package", "Diagnostic") | r3$P %in% c("Diagnostic", "Diagnostic package")
	n3 <- ifelse(is_diag3, "90", r3$N)
	p3 <- ifelse(is_diag3, "15", r3$P)
	k3 <- ifelse(is_diag3, "20", r3$K)
	# Daredo 15 & 16 rep 2 T=12 have "22.5     0" in P and NA in K (reps 1 & 3 are P = 22.5, K = 0)
	merged_pk <- !is.na(p3) & p3 == "22.5     0"
	p3[merged_pk] <- "22.5"
	k3[merged_pk] <- "0"
	# Uyole 16 rep 2 T=14 has P = 14 (typo for 15 matching reps 1 & 3)
	p3[!is.na(p3) & p3 == "14" & r3$S == "Uyole" & r3$Y == 16 & r3$T == 14] <- "15"
	# Mlingano 14 rep 2 T=16 has NA variety; all other 47 rows of Mlingano 14 are Staha
	v3 <- r3$Variety
	v3[is.na(v3) & r3$S == "Mlingano" & r3$Y == 14] <- "Staha"

	d3 <- data.frame(
		country = "Tanzania",
		adm3 = carobiner::replace_values(r3$S, c("Mav", "Daredo"), c("Mavamizi", "Dareda")),
		rep = as.integer(r3$R),
		treatment = ifelse(is_diag3, "Diagnostic", paste0("T", r3$T)),
		variety = v3,
		N_fertilizer = as.numeric(n3),
		P_fertilizer = as.numeric(p3),
		K_fertilizer = as.numeric(k3),
		Mg_fertilizer = ifelse(is_diag3, 10, 0),
		S_fertilizer = ifelse(is_diag3, 15, 0),
		Zn_fertilizer = ifelse(is_diag3, 2.5, 0),
		B_fertilizer = ifelse(is_diag3, 0.5, 0),
		OM_used = FALSE,
		OM_type = "none",
		OM_amount = 0,
		yield = as.numeric(r3$GrainYld) * 1000
	)
	d3$trial_id <- trimws(paste(d3$adm3, r3$Y))

	geo3 <- data.frame(
		adm3 = c("Ilonga", "Mavamizi", "Mlingano", "Selian", "Muheza", "Dareda", "Kwedizinga", "Uyole"),
		latitude = c(-6.783, -5.138, -5.138, -3.366, -5.166, -5.418, -5.418, -8.918),
		longitude = c(37.037, 38.852, 38.852, 36.632, 38.783, 35.524, 38.516, 33.517),
		elevation = c(490, 190, 80, 1410, NA, 1635, 350, 1783),
		soil_pH = c(6.7, 6.6, 5.9, 7.4, NA, 7.3, 6.9, 7.7),
		soil_P = c(14.0, 7.8, 7.4, 37.9, NA, 7.3, 12.7, 11),
		soil_K = c(316, 402, 339, 2133, NA, 343, 277, 1108)
	)
	d3 <- merge(d3, geo3, by = "adm3", all.x = TRUE)

	dd3 <- data.frame(
		trial_id = c("Dareda 15", "Dareda 16", "Ilonga 14", "Ilonga 15", "Kwedizinga 16", "Kwedizinga 15", "Mavamizi 14", "Mlingano 14", "Mlingano 15", "Muheza 15", "Selian 14", "Selian 15", "Uyole 15", "Uyole 16"),
		planting_date = c("2015-05-01", "2016-01-01", "2014-02-21", "2015-03-04", "2016-04-04", "2015-03-21", "2014-03-17", "2014-03-10", "2015-03-24", "2015-03-19", "2014-03-20", "2015-04-03", "2014-12-12", "2015-12-24"),
		harvest_date = c("2015-07-15", "2016-07-28", "2014-07-10", "2015-07-14", "2016-07-26", "2015-07-20", "2014-07-18", "2014-07-18", "2015-08-13", "2015-09-14", "2014-09-14", "2015-09-11", "2015-08-11", "2016-07-05")
	)
	d3 <- merge(d3, dd3, by = "trial_id", all.x = TRUE)

## Zambia
	is_diag4 <- r4$T == 16
	loc4 <- carobiner::replace_values(r4$S,
		c("Masekera", "MtMukulu", "Chomo", "Choma Mochipapa", "Chitapa"),
		c("Msekera", "Mt. Makulu", "Choma", "Choma", "Msekera"))

	d4 <- data.frame(
		country = "Zambia",
		location = loc4,
		variety = as.character(r4$Variety),
		rep = as.integer(r4$R),
		treatment = ifelse(is_diag4, "Diagnostic", paste0("T", r4$T)),
		N_fertilizer = as.numeric(r4$N),
		P_fertilizer = as.numeric(r4$P),
		K_fertilizer = as.numeric(r4$K),
		Mg_fertilizer = ifelse(is_diag4, 10, 0),
		S_fertilizer = ifelse(is_diag4, 15, 0),
		Zn_fertilizer = ifelse(is_diag4, 2.5, 0),
		B_fertilizer = ifelse(is_diag4, 0.5, 0),
		OM_used = FALSE,
		OM_type = "none",
		OM_amount = 0,
		yield = as.numeric(r4$GrainYld) * 1000,
		trial_id = paste("ZM", loc4, r4$Y, sep = "_")
	)

	geo4 <- data.frame(
		location = c("Mt. Makulu", "Msekera", "Choma", "Kasama"),
		latitude = c(-15.548, -13.640, -16.829, -10.171),
		longitude = c(28.251, 32.555, 27.063, 31.226),
		elevation = c(1220, 1224, 1290, 1230),
		soil_pH = c(7.3, 6.2, 5.7, 5.1),
		soil_P = c(28.1, 11.9, 26.2, 37.7),
		soil_K = c(295, 204, 72, 79)
	)
	d4 <- merge(d4, geo4, by = "location", all.x = TRUE)

	dd4 <- data.frame(
		trial_id = c("ZM_Choma_2014", "ZM_Choma_2015", "ZM_Kasama_2014", "ZM_Msekera_2014", "ZM_Msekera_2015", "ZM_Mt. Makulu_2013", "ZM_Mt. Makulu_2014", "ZM_Mt. Makulu_2015"),
		planting_date = c("2014-12-08", "2015-12-13", "2014-12-06", "2014-12-13", "2015-12-18", "2013-12-12", "2014-12-12", "2015-12-01"),
		harvest_date = c("2015-05-18", "2016-05-17", "2015-05-14", "2015-05-22", "2016-05-22", "2014-05-05", "2015-05-05", "2016-05-06")
	)
	d4 <- merge(d4, dd4, by = "trial_id", all.x = TRUE)

	d <- carobiner::bindr(d0, d1, d2, d3, d4)

	d$crop <- "maize"
	d$yield_part <- "grain"
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$irrigated <- FALSE
	d$geo_from_source <- FALSE
	d$row_spacing <- 75
	d$plant_spacing <- 25
	d$fertilizer_type <- "unknown"

	# one spurious outlier in Malawi 100-kernel weight
	d$seed_weight[d$seed_weight == 34210] <- 342.1

	d$yield_isfresh <- NA

	# the records from Kenya are also in the compilation OTFXKE, that was partly made from Carob
	d$duplicate_in <- ifelse(d$country %in% "Kenya", "doi_10.7910_DVN_OTFXKE", NA)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
