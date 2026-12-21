# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Gudeta W. Sileshi, Festus K. Akinnifesi, Oluyede C. Ajayi, Bart Muys, 2011. Integration of legume trees in maize-based cropping systems improves rain use efficiency and yield stability under rain-fed agriculture, Agricultural Water Management 98: 1364-1372

Water availability is a major constraint to crop production in sub-Saharan Africa (SSA) where agriculture is predominantly rain-fed. This study aimed to investigate the effect of the nitrogen-fixing legume tree Leucaena (Leucaena leucocephala) and ino rganic fertilizer on rain use efficiency (RUE), a robust measure of productivity and land degradation, in three long-term (11–12 years) experiments conducted in Zambia and Nigeria. On the two Zambian sites, sole maize (Zea mays) grown continuously (for 11–12 years) with the recommended fertilizer achieved the highest RUE (3.9–4.6 kg ha−1 mm−1) followed by maize intercropped with Leucaena (2.5–3.4 kg ha−1 mm−1). This translated to 192–383% increase in RUE over the control (maize grown without nutrient inputs), which is the de facto resource-poor farmers’ practice. RUE was more stable in fully fertilized sole maize on the first Zambian site and not statistically different from the maize–Leucaena associations on the second site. On the Nigerian site, RUE was higher in maize planted between Leucaena hedgerows supplemented with 50% of the recommended fertilizer (3.9 kg ha−1 mm−1), maize grown between Leucaena hedgerows without fertilizer (3.0 kg ha−1 mm−1) and sole maize receiving the recommended fertilizer (2.8 kg ha−1 mm−1), which translated to increases in RUE of 202%, 139% and 85%, respectively, over the control. RUE was more stable in the maize grown between Leucaena hedgerows than in the fully fertilized maize. On all sites RUE was least stable in the control. Yield stability in the maize–Leucaena association was not significantly different from the fully fertilized maize on the Zambian sites. On the Nigerian site, maize yields were more stable in maize grown in Leucaena hedgerows than in fully fertilized sole maize. Supplementation of maize grown in Leucaena hedgerows with 50% of the recommended fertilizers resulted in greater yield stability. It is concluded that intercropping cereals with legume trees and supplementation with inorganic fertilizer can increase rain use efficiency and yield stability in rain-fed agriculture in SSA. (2011-07)"

notes <- "
	Station coordinates converted from DMS reported in Sileshi et al. 2011 (Ibadan: 7°30' N, 3°54' E; Msekera: 13°39' S, 32°34' E).
	Msekera soil organic carbon (10.2 g/kg in paper) converted to 1.02%; Msekera Stover mapped to dmy_residue.
	Leucaena hedgerow intercropping is mapped to intercrops (leucaena vs none).
	yield_moisture is not reported in the dataset.
	NOT PROCESSED: seasonal weather summary columns in Ibadan data.xls, Core/RUE/RUEtotbiom in Msekera data.xls, Rainfall onset data.xls, and duplicate *data&figures.xls / Msekera data.tsv files.
"

	uri <- "doi:10.34725/DVN/FUZDMU"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=4, minor=0,
		publication = "doi:10.1016/j.agwat.2011.04.002",
		carob_contributor = "Camila Bonilla",
		carob_effort = NA,
		carob_date="2021-06-01",
		data_type = "experiment",
		data_organization ="ICRAF;KEU",
		project=NA,
		response_vars= "yield;dmy_residue;dmy_total",
		treatment_vars="N_fertilizer;P_fertilizer;K_fertilizer;intercrops"
	)

	f1 <- ff[basename(ff) == "Ibadan data.xls"]
	f2 <- ff[basename(ff) == "Msekera data.xls"]

	r1 <- carobiner::read.excel(f1)
	r2 <- carobiner::read.excel(f2, na = ".")

	r1a <- r1[1:12, 1:16]
	r1b <- r1[16:27, ]
	colnames(r1b) <- r1[15, ]
	r12 <- cbind(r1a, r1b[, -1])

	d1 <- r12[, c("Year", "TotalRF", "GRLL50F", "GRLL", "GRFert", "GRNofert")]
	d1 <- reshape(d1, varying = c("GRLL50F", "GRLL", "GRFert", "GRNofert"),
		timevar = "treatment", direction="long", v.names = "yield",
		times = c("GRLL50F", "GRLL", "GRFert", "GRNofert"))
	d1$id <- NULL
	colnames(d1) <- c("planting_date", "rain", "treatment", "yield")

	# Information from the paper
	d1$soil_type <- "Ferric luvisol"
	d1$N_fertilizer <- 0
	d1$P_fertilizer <- 0
	d1$K_fertilizer <- 0
	d1$N_fertilizer[d1$treatment == "GRFert"] <- 90
	d1$P_fertilizer[d1$treatment == "GRFert"] <- 40
	d1$K_fertilizer[d1$treatment == "GRFert"] <- 40
	d1$N_fertilizer[d1$treatment == "GRLL50F"] <- 45
	d1$P_fertilizer[d1$treatment == "GRLL50F"] <- 20
	d1$K_fertilizer[d1$treatment == "GRLL50F"] <- 20
	i1 <- grepl("GRLL", d1$treatment)
	d1$treatment <- ifelse(i1, "Leucaena", "no Leucaena")
	d1$intercrops <- ifelse(i1, "leucaena", "none")
	d1$longitude <- carobiner::dms_to_dd(3, 54, 0, "E") # 3°54' E (Sileshi et al. 2011)
	d1$latitude <- carobiner::dms_to_dd(7, 30, 0, "N")  # 7°30' N (Sileshi et al. 2011)
	d1$location <- "Ibadan"
	d1$country <- "Nigeria"
	d1$adm1 <- "Oyo"
	d1$variety <- "MM604"
	d1$variety_type <- "hybrid"
	d1$harvest_date <- paste0(d1$planting_date, "-10")
	d1$planting_date <- paste0(d1$planting_date, "-04")
	d1$rain <- as.numeric(d1$rain)
	d1$yield <- as.numeric(d1$yield) * 1000
	d1$rep <- NA_integer_
	d1$dmy_residue <- NA_real_
	d1$dmy_total <- NA_real_
	d1$soil_sand <- NA_real_
	d1$soil_clay <- NA_real_
	d1$soil_SOC <- NA_real_
	d1$soil_P_total <- NA_real_
	d1$soil_N <- NA_real_
	d1$soil_K <- NA_real_
	d1$soil_pH <- NA_real_

	yr2 <- as.integer(r2$Year) + 1994L
	i2_fert <- r2$Treat == "Fertilized maize"
	i2_leuc <- r2$Treat == "Leucaena"
	d2 <- data.frame(
		planting_date = paste0(yr2, "-11"),
		harvest_date = paste0(yr2 + 1L, "-04"),
		rep = as.integer(r2$Replication),
		treatment = ifelse(i2_leuc, "Leucaena", "no Leucaena"),
		intercrops = ifelse(i2_leuc, "leucaena", "none"),
		yield = as.numeric(r2$Grain) * 1000,
		dmy_residue = as.numeric(r2$Stover) * 1000,
		dmy_total = as.numeric(r2$Total) * 1000,
		rain = as.numeric(r2$Rainfall),
		longitude = carobiner::dms_to_dd(32, 34, 0, "E"), # 32°34' E (Sileshi et al. 2011)
		latitude = carobiner::dms_to_dd(13, 39, 0, "S"),  # 13°39' S (Sileshi et al. 2011)
		location = "Msekera",
		country = "Zambia",
		adm1 = "Eastern",
		soil_type = "Ferric luvisol",
		soil_sand = 61,
		soil_clay = 28,
		soil_SOC = 1.02,          # 10.2 g/kg -> % (Sileshi et al. 2011)
		soil_P_total = 2.02,      # mg/kg
		soil_N = 1000 * 0.70,     # g/kg -> mg/kg
		soil_K = 390 * 1.47,      # cmolc/kg -> mg/kg
		soil_pH = 5.3,
		N_fertilizer = ifelse(i2_fert, 20 + 92, 0),
		P_fertilizer = ifelse(i2_fert, 18, 0),
		K_fertilizer = ifelse(i2_fert, 16, 0),
		variety = NA_character_,
		variety_type = NA_character_
	)

	d <- carobiner::bindr(d1, d2)

	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$irrigated <- FALSE
	d$geo_from_source <- TRUE
	d$crop <- "maize"
	d$yield_part <- "grain"
	d$yield_isfresh <- NA
	d$fertilizer_type <- ifelse(d$N_fertilizer > 0, "urea;NPK", "none")
	d$trial_id <- as.character(as.integer(as.factor(paste(d$location, d$planting_date))))

	carobiner::write_files(path, meta, d, notes=notes)
}




