# R script for "carob"
# license: GPL (>=3)

## Treatment
# 1- CT: control with no banded starter fertilizer
# 2- SN: 15-0-2 sodium nitrate applied at 28 kg N/ha (186.67 kg product/ha)
# 3- PL: 5-4-3 poultry litter applied at 28 kg N/ha (560 kg product/ha)
# 4- FM: 8-2-2 feather meal applied at 28 kg N/ha (350 kg product/ha)

carob_script <- function(path) {

"
No yield benefit from starter fertilizer in soybean no-till planted into rolled-crimped cereal rye

No-till planting organic soybean (Glycine max [L.] Merr.) into rolled-crimped cereal rye (Secale cereale L.) can improve soil health while decreasing labor and fuel costs but yield declines from tillage-based production hinder wider adoption. In addition to soil moisture depletion, nitrogen (N) tie-up in cereal rye biomass and cool soil temperatures under mulches may contribute to yield differences by decreasing N availability early in the production system before the onset of biological N fixation. A field experiment was conducted to determine if starter fertilizers could increase early-season soybean growth and subsequent yields. Over five site-years in New York and Wisconsin on organically managed land, soybeans were no-till planted into rolled-crimped cereal rye and four treatments were applied in a randomized complete block design: feather meal (FM), poultry litter (PL), and sodium nitrate (SN) starter fertilizer treatments supplied at 28 kg N ha-1 and a zero fertilizer control. Early-season growth, weed biomass, soybean biomass, soybean density, and soybean yield were compared among treatments. The relationships between soybean yield and these other variables were also explored. Some differences among treatments were observed in early-season growth, but the results were inconsistent and only found in two site-years. Soybean yield did not differ between the control (2664 kg ha-1) and any treatment (FM: 2760, PL: 2812, and SN: 2769 kg ha-1), though greater cereal rye biomass and soybean density were associated with higher yield. The results suggest that soybeans in organic cover crop-based no-till production do not consistently respond to starter fertilizer.
"

notes <- "
	Yield is adjusted to 13% moisture per README.md (yield_moisture = 13).
	Weekly SPAD, plant_height, and growth_stage (AllenEtal.StarterN.SPAD_height_gs.csv) are linked to the 88 unique plot records in d via record_id without duplicating plot yields.
	Starter treatments applied at 28 kg N/ha: SN (15-0-2 NaNO3 -> 28 kg N/ha, 3.10 kg K/ha mineral), PL (5-4-3 poultry litter -> 560 kg/ha, 28 N, 9.78 P, 13.94 K organic), FM (8-2-2 feather meal -> 350 kg/ha, 28 N, 3.06 P, 5.81 K organic).
	Morgan soil_P and soil_K reported in kg/ha were converted to mg/kg by dividing by 2.24 (standard 15 cm plow-layer conversion).
	Sites are university research farms (Aurora, NY and Arlington, WI; on_farm = FALSE); exact planting/harvest dates and irrigation status are not reported.
	Not processed: avg.gs.6wk and gs_num (ordinal numerical growth stage codes).
"

	uri <- "doi:10.5061/dryad.xksn02vn6"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=NA,
		data_organization = "CU; UWM",
		publication = "doi:10.1002/agg2.20434",
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "N_fertilizer;K_fertilizer;N_organic;P_organic;K_organic;OM_type;fertilizer_type",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_date = "2026-07-20",
		carob_completion = 100,
		carob_effort = 1
	)

	f1 <- ff[basename(ff) == "AllenEtal.StarterN.allplots.csv"]
	f2 <- ff[basename(ff) == "AllenEtal.StarterN.blocklevel.csv"]
	f3 <- ff[basename(ff) == "AllenEtal.StarterN.SPAD_height_gs.csv"]

	r1 <- read.csv(f1)
	r2 <- read.csv(f2)
	r3 <- read.csv(f3)

	d1 <- data.frame(
		year = r1$siteyr,
		rep = as.integer(r1$block),
		treatment = r1$treatment,
		weed_biomass = r1$weed.bm.kgha,
		plant_density = r1$soy.stand.ha,
		dmy_total = r1$soy.bm.kgha,
		yield = r1$yield.kgha,
		crop = "soybean",
		country = "United States"
	)

	# README: Morgan soil P and K in kg/ha -> mg/kg (ppm) dividing by 2.24
	d2 <- data.frame(
		year = r2$siteyr,
		soil_P = r2$Soil_P / 2.24,
		soil_K = r2$Soil_K / 2.24,
		soil_SOM = r2$SOM,
		soil_pH = r2$Soil_pH,
		previous_crop = "rye",
		residue_prevcrop = r2$Rye_bm
	)
	agg <- aggregate(. ~ year + previous_crop, d2, mean, na.rm=TRUE)
	d <- merge(d1, agg, by="year", all.x=TRUE)
	d$record_id <- seq_len(nrow(d))

	# Link weekly SPAD/height/growth_stage measurements to unique plot records
	d3 <- data.frame(
		year = r3$siteyr,
		DAP = as.integer(r3$week * 7),
		rep = as.integer(r3$block),
		treatment = r3$treatment,
		growth_stage = r3$gs_cat,
		plant_height = r3$height,
		SPAD = r3$spad
	)
	d_long <- merge(d3, d[, c("year", "rep", "treatment", "record_id")], by=c("year", "rep", "treatment"), all.x=TRUE)
	d_long <- d_long[, c("record_id", "DAP", "growth_stage", "plant_height", "SPAD")]

	is_ny <- grepl("NY", d$year)
	d$adm1 <- ifelse(is_ny, "New York", "Wisconsin")
	d$location <- ifelse(is_ny, "Aurora", "Arlington")
	d$longitude <- ifelse(is_ny, -76.6511, -89.34537)
	d$latitude <- ifelse(is_ny, 42.73633, 43.30263)
	d$planting_date <- ifelse(grepl("20", d$year), "2020",
		ifelse(grepl("21", d$year), "2021", "2022"))

	# Mineral starter: 15-0-2 NaNO3 at 28 kg N/ha (186.67 kg/ha)
	d$N_fertilizer <- ifelse(d$treatment == "SN", 28, 0)
	d$P_fertilizer <- 0
	d$K_fertilizer <- ifelse(d$treatment == "SN", round(28 / 0.15 * 0.02 / 1.2051, 2), 0)
	d$fertilizer_type <- ifelse(d$treatment == "SN", "NaNO3", "none")

	# Organic starters: PL (5-4-3, 560 kg/ha) and FM (8-2-2, 350 kg/ha) at 28 kg N/ha
	d$OM_used <- d$treatment %in% c("PL", "FM")
	d$OM_type <- ifelse(d$treatment == "PL", "poultry litter",
		ifelse(d$treatment == "FM", "feather meal", "none"))
	d$OM_amount <- ifelse(d$treatment == "PL", 560,
		ifelse(d$treatment == "FM", 350, 0))
	d$N_organic <- ifelse(d$OM_used, 28, 0)
	d$P_organic <- ifelse(d$treatment == "PL", round(560 * 0.04 / 2.29, 2),
		ifelse(d$treatment == "FM", round(350 * 0.02 / 2.29, 2), 0))
	d$K_organic <- ifelse(d$treatment == "PL", round(560 * 0.03 / 1.2051, 2),
		ifelse(d$treatment == "FM", round(350 * 0.02 / 1.2051, 2), 0))

	d$is_survey <- FALSE
	d$on_farm <- FALSE
	d$trial_id <- as.character(d$year)
	d$yield_moisture <- 13
	d$yield_part <- "seed"
	d$geo_from_source <- TRUE # from publication
	d$year <- NULL

	soilmeta <- data.frame(variable = "soil_P", method = "Morgan")

	carobiner::write_files(path, meta, d, long=d_long, var_meta=soilmeta, notes=notes)
}
