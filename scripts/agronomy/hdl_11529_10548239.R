# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Nutrient Omission Trials (NOTs) conducted in two zones (West Showa and Jimma) in Ethiopia in 2015 and 2016. Trials comprise six nutrient management treatments, namely Control (zero fertilizer), PK, NK, PK, NPK, NPK+Ca+Mg+Zn+B. Trials were conducted on-farm with six plots per farm. Observations include soil analysis (0-20cm), biomass and grain yields (2016)"

issues <- "
	Bulbula site has one farm at latitude 7.01568 (all other Bulbula farms are 7.715-7.722); kept as reported.
	Variables sheet mentions Bray method for soil P, while the raw data header explicitly states Meh.P.ppm (mapped as Mehlich).
	Dates, yield moisture and soil values differ from those of the same plots in hdl:11529/11015.
"

notes <- "
	Swapped inverted longitude/latitude for Hawassa, Adami Tullu, and Bulbula (longitude < 10); assigned district centroids for three farms missing coordinates (geo_from_source = FALSE).
	Added S_fertilizer (20 kg/ha) for NPK+Ca+Mg+Zn+B from the Fertilizer rates & variety sheet.
	Grain yield is adjusted to 12.5% moisture (Variables sheet); set yield_moisture = 12.5 and yield_isfresh = FALSE.
	Planting dates missing exact day/month (all 2015 and most 2016 rows) are filled with experiment year.
	MISSING: irrigated is not reported.
	duplicate_in: 402 records with variety BH661 are also in hdl:11529/11015, with the same yields.
"

	uri <- "hdl:11529/10548239"
	group <- "agronomy"

	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIMMYT",
		publication = NA,
		related_to = "overlaps:hdl_11529_11015",
		project = "TAMASA",
		data_type = "on-farm experiment",
		response_vars = "yield",
		treatment_vars = "N_fertilizer;P_fertilizer;K_fertilizer;S_fertilizer;Ca_fertilizer;Mg_fertilizer;Zn_fertilizer;B_fertilizer",
		carob_contributor = "Shumirai Manzvera",
		carob_effort = NA,
		carob_date = "2024-05-16"
	)

	f <- ff[basename(ff) == "TAMASA_NOTs_Database_Ethiopia_2015_2016.xlsx"]
	r1 <- carobiner::read.excel.hdr(f, sheet = "Raw_data Harvest parameters", skip = 1, hdr = 1)

	reg <- carobiner::fix_name(r1$Region, "title")
	dist <- carobiner::fix_name(r1$District, "title")

	d <- data.frame(
		crop = "maize",
		country = r1$Site.location.information_Country,
		# Source "Region" column lists hubs/towns (Hawassa in Sidama; Jimma, Bako, Adami Tullu, Bulbula in Oromia)
		adm1 = ifelse(reg == "Hawassa", "Sidama", "Oromia"),
		adm3 = dist,
		location = carobiner::fix_name(r1$Peasant.Association, "title"),
		latitude = r1$Latitude.Decimal.Degrees,
		longitude = r1$Longitude.Decimal.Degrees,
		geo_from_source = TRUE,
		elevation = r1$Altitude.m.a.s.l,
		trial_id = as.character(r1$Experiment.site.code),
		treatment = r1$Experimental.design_Treatment,
		plot_area = 64, # 8 m x 8 m from Treatment_description sheet
		plant_density = r1$Stover.grain.yield_Crop.Stand.Number.18m2 / 18 * 10000,
		yield = r1$Grain.Yield.kg.ha,
		fwy_residue = r1$Stover.yield.kg.ha,
		variety = r1$Maize.variety.name.MVnam,
		variety_type = tolower(r1$Maize.variety.type),
		planting_date = as.character(r1$Agronomic.management_Planting.date.PLNdat),
		harvest_date = as.character(r1$Harvest.date.HDATE),
		depth_top = 0,
		depth_bottom = 20,
		soil_pH = r1$Initial.characterization.of.soils_pH.H2O,
		soil_SOC = r1$OC.pct,
		soil_sand = r1$pctSAND,
		soil_silt = r1$pctSILT,
		soil_clay = r1$pctCLAY,
		soil_ex_acidity = r1$Exch.Acidity.cmol.kg,
		soil_ECEC = r1$ECEC.cmol.kg,
		soil_N_total = r1$N.pct * 10000, # % -> mg/kg
		soil_P = r1$Meh.P.ppm,
		soil_K = r1$K.ppm,
		soil_K_exch = r1$K.cmol.kg,
		soil_Ca = r1$Ca.ppm,
		soil_Ca_exch = r1$Ca.cmol.kg,
		soil_Mg = r1$Mg.ppm,
		soil_Mg_exch = r1$Mg.cmol.kg,
		soil_Na_exch = r1$Na.cmol.kg,
		soil_Zn = r1$Zn.ppm,
		soil_Cu = r1$Cu.ppm,
		soil_Mn = r1$Mn.ppm,
		soil_Fe = r1$Fe.ppm,
		leaf_N = r1$Ear_leaf_analysis_pct.N * 10, # % -> mg/g
		leaf_P = r1$pct.P * 10,
		leaf_K = r1$pct.K * 10,
		leaf_Ca = r1$pct.Ca * 10,
		leaf_Mg = r1$pct.Mg * 10,
		leaf_Zn = r1$ppm.Zn / 1000, # ppm -> mg/g
		residue_N = r1$Stover_analysis_pct.N * 10,
		residue_P = r1$pct.P.1 * 10,
		grain_N = r1$Grain_analysis_pct.N * 10,
		grain_P = r1$pct.P.2 * 10,
		grain_K = r1$pct.K.1 * 10
	)

	for (i in 2:nrow(d)) {
		if (is.na(d$trial_id[i])) d$trial_id[i] <- d$trial_id[i - 1]
	}

	# Swap inverted lon/lat (Hawassa, Adami Tullu, Bulbula)
	i <- which(d$longitude < 10)
	lat <- d$longitude[i]
	d$longitude[i] <- d$latitude[i]
	d$latitude[i] <- lat

	i <- is.na(d$latitude) | is.na(d$longitude)
	d$geo_from_source[i] <- FALSE
	d$latitude[i & d$adm3 == "Hawassa"] <- 7.04878
	d$longitude[i & d$adm3 == "Hawassa"] <- 38.49796
	d$latitude[i & d$adm3 == "Adami Tullu"] <- 7.86474
	d$longitude[i & d$adm3 == "Adami Tullu"] <- 38.70719

	# Fertilizer rates from "Fertilizer rates & variety" sheet
	d$N_fertilizer <- d$P_fertilizer <- d$K_fertilizer <- 0
	d$S_fertilizer <- d$Ca_fertilizer <- d$Mg_fertilizer <- d$Zn_fertilizer <- d$B_fertilizer <- 0

	trts <- sapply(strsplit(d$treatment, " "), \(x) x[1])
	d$N_fertilizer[grep("N", trts)] <- 120
	d$P_fertilizer[grep("P", trts)] <- 40 / 2.29
	d$K_fertilizer[grep("K", trts)] <- 40 / 1.2051

	d$fertilizer_type <- ""
	d$fertilizer_type[grep("N", trts)] <- "urea"
	d$fertilizer_type[grep("P", trts)] <- paste0(d$fertilizer_type[grep("P", trts)], ";TSP")
	d$fertilizer_type[grep("K", trts)] <- paste0(d$fertilizer_type[grep("K", trts)], ";KCl")
	i <- trts == "NPK+Ca+Mg+Zn+B"
	d$S_fertilizer[i] <- 20
	d$Ca_fertilizer[i] <- d$Mg_fertilizer[i] <- 10
	d$Zn_fertilizer[i] <- d$B_fertilizer[i] <- 5
	d$fertilizer_type[i] <- paste0(d$fertilizer_type[i], ";gypsum;MgSO4;ZnSO4;Borax")
	i <- grep("^;", d$fertilizer_type)
	d$fertilizer_type[i] <- substr(d$fertilizer_type[i], 2, 100)
	d$fertilizer_type[d$fertilizer_type == ""] <- "none"

	# Parse mixed Excel serial and dd/mm/yyyy dates
	d$planting_date[d$planting_date == "2/6//2016"] <- "2/6/2016"
	d$planting_date[d$planting_date == "30/52016"] <- "30/5/2016"
	ip <- !is.na(d$planting_date) & grepl("^[0-9]+$", d$planting_date)
	d$planting_date[ip] <- as.character(as.Date(as.numeric(d$planting_date[ip]), origin = "1899-12-30"))
	sp <- !is.na(d$planting_date) & !ip
	d$planting_date[sp] <- as.character(as.Date(d$planting_date[sp], format = "%d/%m/%Y"))
	d$planting_date[is.na(d$planting_date)] <- as.character(r1$Time.of.experimentation_Year[is.na(d$planting_date)])

	ih <- !is.na(d$harvest_date) & grepl("^[0-9]+$", d$harvest_date)
	d$harvest_date[ih] <- as.character(as.Date(as.numeric(d$harvest_date[ih]), origin = "1899-12-30"))
	sh <- !is.na(d$harvest_date) & !ih
	d$harvest_date[sh] <- as.character(as.Date(d$harvest_date[sh], format = "%d/%m/%Y"))

	d$yield_part <- "grain"
	d$yield_moisture <- 12.5
	d$yield_isfresh <- FALSE
	d$on_farm <- TRUE
	d$is_survey <- FALSE

	soilmeta <- data.frame(variable = "soil_P", method = "Mehlich")

	# the plots with variety BH661 in 2015, and in four districts in 2016; found by yield, location and year
	bh661 <- (d$variety %in% "BH661") & (grepl("2015", d$planting_date) | (d$adm3 %in% c("Kersa", "Omo Nada", "Sekoru", "Tiro Afeta")))
	d$duplicate_in <- ifelse(bh661, "hdl_11529_11015", NA)

	carobiner::write_files(path, meta, d, var_meta=soilmeta, issues=issues, notes=notes)
}
