# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# reducing_sugar: tuber glucose/reducing sugar concentration (Prom_AGLU, mg/dL).
# pvs_rank_sum: Friedman sum of farmer preference ranks in PVS plot evaluation (higher = more preferred).

carob_script <- function(path) {

"
Dataset for: Potential new varieties of biofortified potato with high iron and zinc content, to contribute to food and nutritional security in high Andean family farming.

In total 30 tetraploid BIOT clones and 4 commercial varieties were evaluated in multi-location trials in nine field experiments, in five departments of Peru using participatory varietal selection. Trials were planted according to local practices using 40 plants per plot with a randomized complete block design with 3 replications at each location. The plot size was 9.72m2, with 4 rows of 2.7m long and 0.9m between rows. Nitrogen, Phosphorus, Potassium (NPK) (180-180-160) and organic amendment ('guano de corral') was applied before planting. Soil samples of 1 kg each were collected before planting and sent to the agricultural chemistry laboratory Valle Grande – Cañete for soil, salinity and micronutrient content analysis. Participatory varietal selection (PVS) evaluations were conducted following the protocol 'Participatory Varietal Selection of Potato Using the Mother & Baby Trial Design: A Gender-responsive Trainer's Guide'. The data was collected using Highly Interactive Data Analysis Platform, i.e. HIDAP, software. Evaluations at the flowering, harvest and post-harvest (storage) phase were performed. Farmers identified and ranked characteristics of potato that they considered important, and afterwards they selected the genotype they preferred. Each farmer's varietal selection and the criteria for selection were recorded.
"

issues <- "
	Yield, dry matter, Fe, Zn, vitamin C, chipping color, glycoalkaloids, and reducing sugar (Tabla 12) are only reported as pooled multi-location genotype means across trials (trial_id = PVS_sierra), not per site; the 9 per-site trial blocks carry per-site soil, dates, coordinates, and PVS farmer preference rankings (in long) with yield = NA.
	Mean_FLABOIL (26.2-33.3), Mean_TEXTABL (18.3-31.9), Mean_DAR (2.5-9.6) and Mean_STFLA (15.7-19.0) are outside the 1-7, 1-6, 1-5 and 1-5 scales given in the Dictionary sheet, so they are not processed.
	High soil_P values in Tabla 01a at Chugay (964.8 mg/kg) and Cutervo (297.0 mg/kg) exceed the terminag bound; kept as reported.
"

notes <- "
	NPK 180-180-160 from the description is converted assuming oxide basis for P2O5 and K2O (180 kg N/ha, 180/2.29 kg P/ha, 160/1.2051 kg K/ha); organic amendment ('guano de corral') is recorded as OM_used = TRUE, OM_type = farmyard manure (rate unreported).
	Per-site trials (9 sites x 34 genotypes) combine Tabla 01a (soil means and elevation), Tabla 03 (planting, flowering evaluation, and harvest dates), and Tabla 06/08 (flowering and harvest PVS preference rank sums in long, converted to 1-34 rank_score per site).
	Tabla 03 lists planting dates 2019-11-17 (Apacheta) and 2019-11-24 (Leocpata) alongside March 2019 flowering and May 2019 harvest dates; treated as 1-year typos and corrected to 2018-11-17 and 2018-11-24. Tabla 03 also lists a 10th site (Canchan, Huanuco) with no soil, flowering, or harvest data (not included).
	Site coordinates are georeferenced from locality/village names and verified against GADM Peru level 3 (geo_from_source = FALSE); CIP Estacion Experimental La Victoria uses station coordinates (San Agustin, Huancayo) with on_farm = FALSE.
	Below-detection soil values (< 0.01% CaCO3, < 0.01 mEq/100g Al+H, < 0.1% / < 0.07% PAI) are set to NA; soil_N_total converted from % to mg/kg (* 10000) and soil_CaCO3 from % to g/kg (* 10).
	Plant spacing (27 cm) and seed_density (41152 plants/ha) are derived from 40 plants across 4 rows x 2.7 m in 9.72 m2 plots.
	Not processed: Tabla 12_data: n/Sd/Min/Max summary statistics, Tuber_Size (g), Tuber_Apper, PGLU, FLABOIL, TEXTABL, DAR, STFLA.
	Not processed: Tabla 01a: standard deviation (_sd) columns, soluble saturation-extract ions (Cl, SO4, NO3, CO3, HCO3, Ca, Mg, Na, K, B in mg/L or mEq/L), ESP, and lab measurement temperatures.
	Not processed: Tabla 01, 02, 04, 05, 07, 09, 10, 11, 13, 14, 15, 16: sample lists, monitoring organigram, kit lists, PVS selection criteria votes, blank organoleptic forms, shipping schedule, correlations, ANOVA, and 12-clone subset.
"

	uri <- "doi:10.21223/N11QJS"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP",
		publication = "doi:10.4160/9789290605935",
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;yield_moisture;tuber_Fe;tuber_Zn;vitamin_C;chipping_color;glycoalkaloids;reducing_sugar;rank_score",
		carob_contributor = "Maryam Yahya",
		carob_date = "2026-12-21",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90
	)

	f1a <- ff[basename(ff) == "Tabla 01a.- Análisis de suelos de 9 localidades del Perú.xlsx"]
	f3 <- ff[basename(ff) == "Tabla 03  Fechas de siembra, aporque  y evaluaciones realizadas en los experimetos de campo instalados en 10 localidades de la Sierra del Perú.xlsx"]
	f6 <- ff[basename(ff) == "Tabla 06 Selección de los clones preferidos por parcela en la etapa de la floración.xlsx"]
	f8 <- ff[basename(ff) == "Tabla 08 Selección de los clones preferidos por parcela en la etapa de cosecha..xlsx"]
	f12 <- ff[basename(ff) == "Tabla 12 Los resultados del porcentaje de materia seca, color de hojuelas, contenido de azúcares, análisis organolépticos en laboratorio.xlsx"]

	r1a <- carobiner::read.excel(f1a, sheet="Tabla1a", na=c("", "NA", "*"), col_types="text")          # per-site soil analyses and altitude (9 sites)
	r3 <- carobiner::read.excel(f3, sheet="Tabla 3", skip=1, na=c("", "NA", "*****", "---"), col_types="text")  # per-site planting, flowering, harvest dates
	r6 <- carobiner::read.excel(f6, sheet="Tabla 6", skip=5, na=c("", "NA", "*"), col_types="text")    # per-site PVS clone preference sum of ranks at flowering
	r8 <- carobiner::read.excel(f8, sheet="Tabla 8", skip=5, na=c("", "NA", "*"), col_types="text")    # per-site PVS clone preference sum of ranks at harvest
	r12 <- carobiner::read.excel(f12, sheet="Tabla 12_data", na=c("", "NA"))                           # multi-location genotype means (34 clones)

	## Genotypes and pooled multi-location outcomes from Tabla 12
	r12 <- r12[!is.na(r12$INSTN) & nzchar(trimws(as.character(r12$INSTN))), ]
	variety <- trimws(as.character(r12$BREEDERCODE))
	variety[variety == "Canchan-INIA"] <- "Canchan"
	variety[variety == "INIA 309;SERRANITA"] <- "Serranita"
	instn <- trimws(as.character(r12$INSTN))
	code <- ifelse(grepl("^CIP", instn), instn, NA_character_)

	geno <- data.frame(
		instn = instn,
		variety_code = code,
		variety = variety,
		treatment = variety,
		female_parent = sub("^([0-9.]+)$", "CIP\\1", trimws(as.character(r12$Female))),
		male_parent = sub("^([0-9.]+)$", "CIP\\1", trimws(as.character(r12$Male)))
	)

	d12 <- data.frame(
		variety_code = geno$variety_code,
		variety = geno$variety,
		treatment = geno$treatment,
		female_parent = geno$female_parent,
		male_parent = geno$male_parent,
		yield = as.numeric(r12$Mean_TTYNA) * 1000,
		yield_moisture = 100 - as.numeric(r12$Mean_DM),
		tuber_Fe = as.numeric(r12$Mean_FEDW) / 1000,    # mg/kg -> mg/g
		tuber_Zn = as.numeric(r12$Mean_ZNDW) / 1000,    # mg/kg -> mg/g
		vitamin_C = as.numeric(r12$Mean_ASC_FW),        # mg/100g FW
		chipping_color = as.numeric(r12$Mean_CHIPPING),
		glycoalkaloids = as.numeric(r12$Mean_Tgly_FW),  # mg/100g FW
		reducing_sugar = as.numeric(r12$Prom_AGLU),     # mg/dL
		location = "multi-location",
		planting_date = "2018-11",
		harvest_date = "2019",
		trial_id = "PVS_sierra",
		on_farm = TRUE
	)

	## Per-site soil properties from Tabla 01a (9 sites)
	# Below-detection values ("< 0.01", "<0.01", "< 0.1", "<0.07") are set to NA before numeric coercion
	caco3_raw <- trimws(r1a[["CaCO3_%_mean"]])
	caco3_raw[grepl("^<", caco3_raw)] <- NA_character_
	pai_raw <- trimws(r1a[["P.A.I. (Porcentaje de acidez intercambiable)_%_mean"]])
	pai_raw[grepl("^<", pai_raw)] <- NA_character_
	alh_raw <- trimws(r1a[["Aluminium + hidrogenum_mEq / 100 g_mean"]])
	alh_raw[grepl("^<", alh_raw)] <- NA_character_

	tex_map <- c(
		"FRANCO" = "loam",
		"FRANCO ARCILLOSO" = "clay loam",
		"FRANCO ARENOSO" = "sandy loam",
		"FRANCO LIMOSA" = "silty loam",
		"ARCILLOSO" = "clay"
	)

	d1a <- data.frame(
		location = trimws(r1a$Locality),
		elevation = as.numeric(r1a$Altitude),
		soil_sand = as.numeric(r1a[["Sand_%_mean"]]),
		soil_silt = as.numeric(r1a[["Silt_%_mean"]]),
		soil_clay = as.numeric(r1a[["Clay_%_mean"]]),
		soil_texture = unname(tex_map[trimws(r1a[["Soil texture"]])]),
		soil_SP = as.numeric(r1a[["Percentage of water saturation_%_mean"]]),
		soil_CaCO3 = as.numeric(caco3_raw) * 10,        # % -> g/kg
		soil_EC = as.numeric(r1a[["Soil Electrical conductivity (E.S)_dS/m_mean"]]),  # dS/m = mS/cm
		soil_pH = as.numeric(r1a[["Soil pH__mean"]]),
		soil_P = as.numeric(r1a[["Phosphorus_ppm_mean"]]),
		soil_SOM = as.numeric(r1a[["Organic matter_%_mean"]]),
		soil_N_total = as.numeric(r1a[["Nitrogen total_%_mean"]]) * 10000,            # % -> mg/kg
		soil_K = as.numeric(r1a[["Potassium_ppm_mean"]]),
		soil_Ca_exch = as.numeric(r1a[["Exchangeable Calcium_mEq / 100 g_mean"]]),    # mEq/100g = cmol(+)/kg
		soil_Mg_exch = as.numeric(r1a[["Exchangeable Magnesium_mEq / 100 g_mean"]]),
		soil_Na_exch = as.numeric(r1a[["Exchangeable Sodium_mEq / 100 g_mean"]]),
		soil_K_exch = as.numeric(r1a[["Exchangeable Potassium_mEq / 100 g_mean"]]),
		soil_acidity_sat = as.numeric(pai_raw),
		soil_ECEC = as.numeric(r1a[["Efective Cation Exchange Capacity_mEq / 100 g_mean"]]),
		soil_B = as.numeric(r1a[["Boron_ppm_mean"]]),
		soil_Cu = as.numeric(r1a[["Copper_ppm_mean"]]),
		soil_Zn = as.numeric(r1a[["Zinc_ppm_mean"]]),
		soil_Mn = as.numeric(r1a[["Manganese_ppm_mean"]]),
		soil_Fe = as.numeric(r1a[["Iron_ppm_mean"]]),
		soil_ex_acidity = as.numeric(alh_raw)
	)

	## Per-site trial dates from Tabla 03 (drop row 1 sub-header and Canchan which has no harvest/soil data)
	g3 <- r3[2:10, ]
	pdate <- carobiner::parse_dates(g3[[4]])
	# Apacheta (2019-11-17) and Leocpata (2019-11-24) have 1-year typos (flowering in March 2019, harvest in May 2019)
	pdate[trimws(g3[[3]]) %in% c("Apacheta", "Leocpata")] <- sub("^2019-", "2018-", pdate[trimws(g3[[3]]) %in% c("Apacheta", "Leocpata")])
	fdate <- carobiner::parse_dates(g3[[8]])
	hraw <- trimws(g3[[10]])
	hraw <- sub(" de Abril$", "-04-2019", hraw)
	hraw <- sub(" de Mayo$", "-05-2019", hraw)
	hraw <- sub(" de Junio$", "-06-2019", hraw)
	hdate <- as.character(as.Date(hraw, format = "%d-%m-%Y"))

	d3 <- data.frame(
		location = trimws(g3[[3]]),
		planting_date = pdate,
		flowering_eval_date = fdate,
		harvest_date = hdate
	)

	## Georeferenced site coordinates (verified against GADM Peru level 3; sub-localities from Tabla 01)
	geo <- data.frame(
		location = c("Chota", "Cutervo", "Chugay", "Pataz", "Chulec", "La Victoria", "Paucara", "Apacheta", "Leocpata"),
		adm1 = c("Cajamarca", "Cajamarca", "La Libertad", "La Libertad", "Junín", "Junín", "Huancavelica", "Cusco", "Cusco"),
		adm2 = c("Chota", "Cutervo", "Sánchez Carrión", "Pataz", "Jauja", "Huancayo", "Acobamba", "Cusco", "Cusco"),
		adm3 = c("Chota", "Cutervo", "Chugay", "Pataz", "Ricran", "San Agustin", "Paucara", "Ccorca", "Ccorca"),
		site = c("Choctapata", "Urcume", "La Soledad", "Alisos", NA, "CIP Estacion Experimental La Victoria", "Pucasaygua", NA, NA),
		longitude = c(-78.5987, -78.8553, -77.8680, -77.5575, -75.5074, -75.2449, -74.6710, -72.0300, -72.0350),
		latitude = c(-6.5525, -6.3932, -7.7774, -7.7669, -11.5368, -12.0264, -12.7296, -13.5700, -13.5750),
		geo_from_source = FALSE,
		geo_uncertainty = c(5000, 5000, 10000, 10000, 10000, 1000, 10000, 15000, 15000),
		geo_source = c(
			"Geonames (Choctapata)", "Geonames (Urcurume)", "Geonames (Chugay)", "Mapcarta (Los Alisos)",
			"CIP/Mapcarta (Chulec, Ricran)", "CIP station record (La Victoria, San Agustin)",
			"Geonames (Paucara)", "CIP Cusco Ccorca highland zone", "CIP Cusco Ccorca highland zone"
		),
		on_farm = c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, TRUE, TRUE, TRUE)
	)

	sites <- merge(geo, d1a, by = "location", all.x = TRUE)
	sites <- merge(sites, d3, by = "location", all.x = TRUE)
	sites$trial_id <- sites$location

	## Per-site PVS farmer preference sums of ranks from Tabla 06 (flowering) and Tabla 08 (harvest)
	site_order <- c("Cutervo", "Chota", "Chugay", "Pataz", "Chulec", "La Victoria", "Paucara", "Leocpata", "Apacheta")
	rank_cols <- seq(3, 19, by = 2)

	# Reshape 34-clone x 9-site Friedman rank-sum tables into long per-site rows
	read_pvs_ranks <- function(r_tab, rvar) {
		out <- vector("list", length(site_order))
		for (i in seq_along(site_order)) {
			rs <- as.numeric(r_tab[[rank_cols[i]]])
			# Higher sum of ranks = more preferred; rank 1 = most preferred within site
			rk <- rep(NA_integer_, length(rs))
			ok <- !is.na(rs)
			rk[ok] <- as.integer(rank(-rs[ok], ties.method = "min"))
			out[[i]] <- data.frame(
				instn = trimws(as.character(r_tab[[1]])),
				location = site_order[i],
				rank_variable = rvar,
				rank_score = rk,
				pvs_rank_sum = rs
			)
		}
		res <- do.call(rbind, out)
		res[!is.na(res$pvs_rank_sum), ]
	}

	d6 <- read_pvs_ranks(r6, "flowering_preference")
	d8 <- read_pvs_ranks(r8, "harvest_preference")

	## Build per-site wide rows (9 sites x 34 genotypes)
	dsite <- merge(sites, geno, by = NULL)
	dsite$flowering_eval_date <- NULL

	## Assemble wide d (per-site trials + pooled multi-location summary)
	d <- carobiner::bindr(dsite, d12)
	d$record_id <- seq_len(nrow(d))

	## Link PVS flowering & harvest preference ranks to per-site record_id in long
	key_site <- d[!is.na(d$instn), c("record_id", "location", "instn")]
	d6 <- merge(d6, key_site, by = c("location", "instn"))
	d6 <- merge(d6, d3[, c("location", "flowering_eval_date")], by = "location", all.x = TRUE)
	d6$date <- d6$flowering_eval_date
	d6$flowering_eval_date <- NULL

	d8 <- merge(d8, key_site, by = c("location", "instn"))
	d8 <- merge(d8, d3[, c("location", "harvest_date")], by = "location", all.x = TRUE)
	d8$date <- d8$harvest_date
	d8$harvest_date <- NULL

	dlong <- rbind(
		d6[, c("record_id", "date", "rank_variable", "rank_score", "pvs_rank_sum")],
		d8[, c("record_id", "date", "rank_variable", "rank_score", "pvs_rank_sum")]
	)
	dlong <- dlong[order(dlong$record_id, dlong$rank_variable), ]
	rownames(dlong) <- NULL

	d$instn <- NULL
	d$crop <- "potato"
	d$country <- "Peru"
	d$yield_part <- "tubers"
	d$is_survey <- FALSE
	# Management from abstract: 40 plants in 4 rows x 2.7 m, 0.9 m between rows (9.72 m2)
	d$plot_area <- 9.72
	d$row_spacing <- 90
	d$plant_spacing <- 27
	d$seed_density <- 40 / 9.72 * 10000
	# NPK 180-180-160 assuming P2O5 and K2O oxides, plus 'guano de corral' before planting
	d$N_fertilizer <- 180
	d$P_fertilizer <- 180 / 2.29
	d$K_fertilizer <- 160 / 1.2051
	d$OM_used <- TRUE
	d$OM_type <- "farmyard manure"

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}
