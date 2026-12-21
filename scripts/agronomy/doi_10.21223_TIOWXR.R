# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# fungicide_dss_used: whether the "Juego de Ruedas" decision support disc was used for fungicide application (logical)

carob_script <- function(path) {

"
Dataset for: Organic agriculture trial in the locality of La Soledad, Chugay district, La Libertad - Peru (Second season 2023-2024)

An experimental potato trial based on organic agriculture in the second season (October 25th, 2023 to April 16th, 2024) was conducted in a total area of 987 m2 with the support of the 'Asociación de Productores Agropecuarios y Semilleristas La Poderosa' of the locality of La Soledad, Chugay district, province of Sánchez Carrión, La Libertad. This trial, the improved potato variety INIA-325 Poderosa was used with a split-plit plot design considering three factors: crop intercropping (intercropping with faba bean, variety Señorita and no intercropping), use of a decision support system for fungicide application or 'Juego de Ruedas' (Disc and no disc) and the application of organic amendments (1, 2 and 4 t ha-1 of poultry manure). The combination of these factors generated a total of 12 treatments; and an additional control treatment (conventional practices in the study zone). Four replicates were established, with a total of 52 plots of 3x4 m2 each (distance between plant and furrow of 0.3 m and 1 m, respectively). The variables evaluated were: fresh tuber yield (t ha-1), dry matter content of tubers (%), cost-benefit ratio, carbon footprint (kg CO2e Total) and soil analysis.
"

issues <- "
	Conventional control practices (mineral fertilizer, fungicide schedule) are undescribed; N, P, K set to NA for control and 0 for organic treatments.
	Soil K is labelled meq/100g in the dictionary, but values (68-190) are typical INIA LabSAF available K in mg/kg (K+ is 0.10-0.32 meq/100g); mapped to soil_K.
	Total N by depth (0.01-0.08 mg/g; one \"<0,01\") is implausibly low for 6-10% OM soils; omitted.
	Plants harvested (nPha) should be at most 16 inner plants, but plot 20 has 19; kept as reported.
	FTY includes damaged tubers (MTW + NoMTW + WDT) / 4.8 m2 despite the dictionary formula omitting WDT; FTY kept as reported.
	Faba bean yield (FFBY, fresh kg/ha) does not state the harvested plant part; mapped to yield_part = \"seed\".
"

notes <- "
	Split-split plot (4 blocks) on farmers' fields (on_farm = TRUE) with potato cv. INIA 325 Poderosa: intercropping with faba bean cv. Senorita, Juego de Ruedas fungicide DSS (Disc/No disc), and poultry manure (1, 2, 4 t/ha) plus conventional control.
	Intercropped plots are split into potato and faba bean records sharing plot_id; potato yield_moisture = 100 - DMCt (%).
	Base saturation (Bsat) is labelled meq/100g in the dictionary, but values equal 100 * Sbas / CEC (%); mapped to soil_BS.
	Soil organic and total C at 0-24 and 24-36 cm (g/kg -> %) are stored in long; other plot-level soil properties have no depth stated.
	Coordinates and elevation of La Soledad (8 01' 31\" S, 77 28' 33\" W; 3027 m) were provided by the contributor (geo_from_source = FALSE).
	MISSING: irrigated.
	NOT PROCESSED: TEY and MEY (price-derived equivalent yields), CP, GR, BCR, Cool Farm Tool carbon footprint (CF, CF_ha, CF_ton), tuber uniformity, OM2 by depth (= 1.72 * OC), and Nlevel A/B (implausible values).
"

	uri <- "doi:10.21223/TIOWXR"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = "split-split plot",
		data_type = "on-farm experiment",
		treatment_vars = "intercrops;OM_amount;fungicide_dss_used",
		response_vars = "yield;yield_marketable",
		carob_contributor = "Vilma Hualla",
		carob_LLM = "Claude Opus 5.5",
		carob_date = "2026-11-05",
		carob_completion = 85,
		carob_effort = 2
	)

	f1 <- ff[basename(ff) == "1_Harvest LS2.xlsx"]
	f2 <- ff[basename(ff) == "2_Yield-BCR-CF LS2.xlsx"]
	f3 <- ff[basename(ff) == "3_Dry matter of tuber LS2.xlsx"]
	f4 <- ff[basename(ff) == "4_Soil analysis LS2.xlsx"]

	r1 <- carobiner::read.excel(f1)
	r2 <- carobiner::read.excel(f2)
	r3 <- carobiner::read.excel(f3)
	r4 <- carobiner::read.excel(f4, na=c("", "<0,01"))

	# "Block " has a trailing space in the column names
	names(r1) <- trimws(names(r1))
	names(r2) <- trimws(names(r2))
	names(r4) <- trimws(names(r4))
	# all files have the same 52 plots in the same order
	stopifnot(all(r1$ID == r2$ID), all(r1$ID == r3$ID), all(r1$ID == r4$ID))

	om <- unname(c("0"=0, "1 t ha-1"=1000, "2 t ha-1"=2000, "4 t ha-1"=4000)[as.character(r2$OA_f3)])
	inter <- r2$CI_f1 == "Intercropping"
	ctrl <- r2$Code == "Control"
	harea <- 2.4 * 2  # harvested area (m2): 16 inner plants

	d <- data.frame(
		trial_id = "LaSoledad_2023-2024",
		plot_id = as.character(r2[["Sub-Sub-Plot"]]),
		rep = as.integer(r2[["Block"]]),
		treatment = r2$Code,
		crop = "potato",
		variety = "INIA 325 Poderosa",
		intercropped = inter,
		intercrops = ifelse(inter, "faba bean", "none"),
		fungicide_dss_used = r2$DSSF_f2 == "Disc",
		country = "Peru",
		adm1 = "La Libertad",
		adm2 = "Sánchez Carrión",
		adm3 = "Chugay",
		location = "La Soledad",
		on_farm = TRUE,
		is_survey = FALSE,
		planting_date = "2023-10-25",
		harvest_date = "2024-04-16",
		plot_area = 12,
		row_spacing = 100,
		plant_spacing = 30,
		seed_density = 10000 / (1 * 0.3),
		plant_density = r1$nPha * 10000 / harea,
		tuber_density = (r1$nMTW + r1$nNoMTW + r1$nWDT) * 10000 / harea,
		OM_used = om > 0,
		OM_type = ifelse(om > 0, "poultry manure", "none"),
		OM_amount = om,
		N_fertilizer = ifelse(ctrl, NA, 0),
		P_fertilizer = ifelse(ctrl, NA, 0),
		K_fertilizer = ifelse(ctrl, NA, 0),
		yield_part = "tubers",
		yield = r2$FTY * 1000,
		yield_marketable = r2$MTY * 1000,
		yield_isfresh = NA,
		yield_moisture = 100 - r3$DMCt
	)

	## faba bean records for the intercropped plots
	fb <- d[inter, ]
	fb$crop <- "faba bean"
	fb$variety <- "Señorita"
	fb$intercrops <- "potato"
	fb$yield_part <- "seed"
	fb$yield <- r2$FFBY[inter]
	fb$yield_isfresh <- TRUE
	fb[, c("yield_marketable", "yield_moisture", "plant_density", "tuber_density", "seed_density",
		"plant_spacing", "row_spacing")] <- NA
	d <- rbind(d, fb)

	## soil, per plot
	texture <- c("Fr."="loam", "Fr.L."="silty loam", "Fr.A."="sandy loam")
	s <- data.frame(
		plot_id = as.character(r4[["Sub-Sub-Plot"]]),
		soil_pH = r4$pH,
		soil_EC = r4$EC,  # dS/m = mS/cm
		soil_CaCO3 = r4$CaCO3 * 10,  # % to g/kg
		soil_SOM = r4$OM1,
		soil_P = r4$P,  # ug/g = mg/kg
		soil_K = r4$K,  # labelled meq/100g in dictionary, but values 68-190 are mg/kg (INIA LabSAF)
		soil_sand = r4$Sand,
		soil_silt = r4$Silt,
		soil_clay = r4$Clay,
		soil_texture = unname(texture[r4$TC]),
		soil_CEC = r4$CEC,  # meq/100g = cmol(+)/kg
		soil_Ca_exch = r4[["Ca2+"]],
		soil_Mg_exch = r4[["Mg2+"]],
		soil_K_exch = r4[["K+"]],
		soil_Na_exch = r4[["Na+"]],
		soil_ex_acidity = r4[["Al+3 + H+3"]],
		soil_BS = r4$Bsat,  # equals 100 * Sbas / CEC (%) despite dictionary saying meq/100g
		soil_bd = r4$BD
	)
	d <- merge(d, s, by="plot_id", all.x=TRUE)

	## soil carbon by depth (0-24 and 24-36 cm); g/kg to %
	long <- data.frame(
		trial_id = "LaSoledad_2023-2024",
		plot_id = rep(s$plot_id, 2),
		depth_top = rep(c(0, 24), each=nrow(r4)),
		depth_bottom = rep(c(24, 36), each=nrow(r4)),
		soil_C_total = c(r4[["Clevel A"]], r4[["Clevel B"]]) / 10,
		soil_SOC = c(r4[["OClevel A"]], r4[["OClevel B"]]) / 10
	)

	## La Soledad, Chugay: coordinates and elevation provided by the contributor (8 01' 31" S, 77 28' 33" W; ~3027 m)
	d$longitude <- -77.47575
	d$latitude <- -8.025389
	d$elevation <- 3027
	d$geo_from_source <- FALSE

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
