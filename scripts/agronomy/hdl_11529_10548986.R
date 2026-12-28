# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# prior_yield: farmer-reported grain yield in the previous year (kg/ha)


carob_script <- function(path) {

"
The integrated BEM and e-Agrology dataset encompasses historical data from 2012 to 2022, compiled in Mexico. This dataset contains detailed information on farmers' field data, plots, and specific details of plots related to various crops grouped in nearly five hundred variables, covering different stages of the agronomic cycle. By sharing it with the community, invaluable insights can be extracted, aiding in the dissemination of knowledge. Additionally, it supports farmers in improving their production practices
"

issues <- "
	Six physically impossible yields (> 150,000 kg/ha, likely kg/ha entered with unit TON: quinoa 600 t/ha, chickpea 400 t/ha, pumpkin seed 400 t/ha, maize forage 480 and 350 t/ha, jack bean seed 170 t/ha) were set to NA.
	Negative crop durations (harvest_date before planting_date) were set to NA on harvest_date; remaining short (< 45 d) and long (> 366 d) durations are kept as reported.
	Some irrigated/intensive plots report high total N (> 500 kg/ha, up to 756 kg/ha) or K (> 300 kg/ha, up to 329 kg/ha); kept as reported.
	For 5,402 e-Agrology rows (2019-2022) lacking LOGBOOK.ID and INNOVATION/CONVENTIONAL_PRACTICES_ID, plot-level fertilizer applications from file 4 cannot be uniquely joined and coordinates are filled from municipality means where adm2 is known (96 rows without adm2 have NA coordinates).
	All 19 aloe vera records report yield = 0, and amaranth reports very low yields (0-60 kg/ha); kept as reported.
	"

notes <- "
	BEM and e-Agrology farmer-plot logbook survey across Mexico (2012-2022).
	Joined file 1 (farmer/plot metadata) and file 4 (inorganic/foliar fertilizer applications in kg/ha) to file 2 (sowing, harvest, yields) on INNOVATION/CONVENTIONAL_PRACTICES_ID rather than (FARMER ID, LOGBOOK ID) to avoid Cartesian row multiplication across paired innovation/conventional plots and missing logbook IDs.
	PHOSPHORUS (P) and POTASSIUM (K) percentages in file 4 are P2O5 and K2O (e.g., DAP 18-46-00, KCl 0-0-60) and are converted to elemental P (/ 2.29) and K (/ 1.2051).
	PRODUCT.OBTAINED is mapped to yield_part; where a plot-crop reports both GRAIN and FORAGE (kg or ton), FORAGE is stored as y_residue on the grain row, and forage-only maize is mapped to 'forage maize'.
	Yields reported in non-mass units (BALE, PIECE, OTHER) are set to NA.
	Local/commercial fertilizer product names not in terminag are mapped to NPK/NP/unknown based on their reported N-P-K content while retaining exact elemental N/P/K amounts.
	Missing coordinates are filled from municipality means of other source plots or Wikipedia municipality centroids (geo_from_source = FALSE).
	NOT PROCESSED: file 3 (labor/tillage/harvest operations), file 4 sheets 'Organic Fertilization' and 'Products applied to the seed' and non-fertilizer/liquid applications, file 5 (irrigation details), file 6 (costs and revenues), file 7 (glossary), and additional plot/socioeconomic columns in files 1 and 2.
	duplicate_in: 5095 records of rainfed maize in Chiapas (2012 to 2018) were used for hdl:11529/10548624, that has 4585 of them.
"

	uri <- "hdl:11529/10548986"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=6, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		related_to = "overlaps:hdl_11529_10548624",
		project = NA,
		carob_effort = NA,
		carob_date = "2025-06-27",
		design = "unitOfAnalysis: Plot",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = "Robert Hijmans",
		carob_completion = 25
	)

	f1 <- ff[basename(ff) == "1.-Farmer_Plot_Logbook_2012-2022_03.xlsx"]
	f2 <- ff[basename(ff) == "2.-Sowing_harvest_yields_2012-2022_02.xlsx"]
	f4 <- ff[basename(ff) == "4.-Agricultural supplies_2012-2022_01.xlsx"]

	r1 <- suppressWarnings(carobiner::read.excel(f1))
	r2 <- suppressWarnings(carobiner::read.excel(f2))
	r4a <- suppressWarnings(carobiner::read.excel(f4, sheet = "Agricultural supplies"))

	d1 <- data.frame(
		hhid = as.character(r1[["FARMER ID"]]),
		practice_id = as.character(r1[["INNOVATION/CONVENTIONAL_PRACTICES_ID"]]),
		adm1 = carobiner::fix_name(r1[["STATE WHERE THE FARMER LIVES"]], "title"),
		adm2 = carobiner::fix_name(r1[["MUNICIPALITY WHERE THE FARMER LIVES"]], "title"),
		farmland = r1[["TOTAL AREA OF THE PLOTS SOWN BY PRODUCER (HA)"]],
		latitude = r1[["LATITUDE N"]],
		longitude = r1[["LONGITUDE W"]],
		prior_yield = r1[["GRAIN YIELD IN THE PREVIOUS YEAR"]] * 1000
	)

	d2 <- data.frame(
		hhid = as.character(r2[["FARMER.ID"]]),
		practice_id = as.character(r2[["INNOVATION/CONVENTIONAL_PRACTICES_ID"]]),
		logbook = as.character(r2[["LOGBOOK.ID"]]),
		plot_id = as.character(r2[["PLOT.ID"]]),
		treatment = tolower(trimws(r2[["PRACTICES_TYPE"]])),
		adm1_r2 = carobiner::fix_name(r2[["STATE"]], "title"),
		adm2_r2 = carobiner::fix_name(r2[["MUNICIPALITY"]], "title"),
		field_size = r2[["TOTAL.PLOT.AREA.(HA).DATA.OBTAINED.BY.SURVEY.WITH.THE.FARMER"]],
		survey_year = as.integer(r2[["YEAR"]]),
		crop = tolower(trimws(r2[["CROP"]])),
		product = r2[["PRODUCT.OBTAINED"]],
		planting_date = r2[["CROP.SOWING.DATE"]],
		variety = r2[["VARIETY"]],
		yield = r2[["ACTUAL.YIELD.(UNIT/HA)"]],
		unit = r2[["UNIT.OF.MEASURE/HA"]],
		irrigated = r2$HYDRIC.REGIME == "IRRIGATION",
		harvest_date = r2[["HARVEST.DATE.(FIRST.ACTIVITY.IN.THE.PLOT.BY.PRODUCTION.CYCLE)"]]
	)

	# Keep mass-unit yields (KG, TON -> kg/ha); set non-mass units and impossible > 150 t/ha typos to NA
	d2$yield[!(d2$unit %in% c("KG", "TON"))] <- NA
	d2$yield <- ifelse(d2$unit == "TON", d2$yield * 1000, d2$yield)
	d2$yield[d2$yield > 150000] <- NA
	d2$unit <- NULL

	yp_map <- c(
		GRAIN = "grain",
		FORAGE = "aboveground biomass",
		FRUIT = "fruit",
		SEED = "seed",
		BLOSSOM = "flowers"
	)
	## not reliable e.g. garlic is fruit and grain, common bean the first four
	#d2$yield_part <- unname(yp_map[d2$product])
	#d2$yield_part[d2$crop == "fodder oats"] <- "aboveground biomass"

	d2$crop <- gsub("\\+|,", ";", d2$crop)
	d2$crop <- gsub("mix . \\(|)", "", d2$crop)
	d2$crop <- gsub("canola", "rapeseed", d2$crop)
	d2$crop <- gsub("hyacinth bean", "lablab", d2$crop)
	d2$crop <- gsub(" *; *", ";", d2$crop)

	cropnms <- data.frame(
		from = c("agave maguey", "alfalfa", "bean", "borla", "canavalia", "chili", "fava bean", "fodder oats", "forage", "grass", "habanero pepper", "husk tomato", "mucuna", "mungbean", "peanut", "potatoe", "soy", "sugar cane"),
		to = c("agave", "lucerne", "common bean", "cockscomb", "jack bean", "chili pepper", "faba bean", "oats", "forage crop", "pasture", "chili pepper", "tomatillo", "velvet bean", "mung bean", "groundnut", "potato", "soybean", "sugarcane")
	)
	d2$crop <- carobiner::replace_values(d2$crop, cropnms$from, cropnms$to)
	d2$intercrop_type <- ifelse(grepl(";", d2$crop), "mixed", NA_character_)

	# Where the same plot-crop has both GRAIN and FORAGE (kg/ton), fold FORAGE into y_residue on the grain row
	d2$y_residue <- NA_real_
	has_pid <- !is.na(d2$practice_id)
	pk <- paste(d2$practice_id, d2$crop)
	gr_keys <- unique(pk[has_pid & !is.na(d2$product) & d2$product == "GRAIN"])
	is_stover <- has_pid & !is.na(d2$product) & d2$product == "FORAGE" & (pk %in% gr_keys)
	stov <- d2[is_stover & !is.na(d2$yield), c("practice_id", "crop", "yield")]
	if (nrow(stov) > 0) {
		stov <- aggregate(yield ~ practice_id + crop, data = stov, FUN = sum)
		names(stov)[3] <- "y_res_add"
		d2 <- d2[!is_stover, ]
		d2 <- merge(d2, stov, by = c("practice_id", "crop"), all.x = TRUE)
		g_row <- !is.na(d2$product) & d2$product == "GRAIN"
		d2$y_residue[g_row] <- d2$y_res_add[g_row]
		d2$y_res_add <- NULL
	}
	# Forage-only maize -> "forage maize"
	d2$crop[d2$crop == "maize" & !is.na(d2$yield_part) & d2$yield_part == "aboveground biomass"] <- "forage maize"
	d2$product <- NULL

	i <- grepl("/", d2$planting_date)
	d2$planting_date[i] <- as.character(as.Date(d2$planting_date[i], "%d/%m/%Y"))
	bad <- c("2055-05-30", "2222-06-23", "2323-06-06", "0221-07-06", "1899-12-31", "1980-04-10", "201-07-18")
	d2$planting_date[d2$planting_date %in% bad] <- NA

	i <- !is.na(d2$harvest_date) & !grepl("-", d2$harvest_date)
	d2$harvest_date[i] <- as.character(as.Date("1900-01-01") - 2 + as.numeric(d2$harvest_date[i]))
	# Remove impossible negative crop durations (harvest before planting)
	span <- as.numeric(as.Date(d2$harvest_date) - as.Date(d2$planting_date))
	d2$harvest_date[!is.na(span) & span < 0] <- NA

	d2$trial_id <- ifelse(!is.na(d2$logbook), d2$logbook, paste0(d2$hhid, "_", d2$survey_year))
	d2$logbook <- NULL

	# Fertilizer applications (file 4, inorganic and foliar fertilizers in kg/ha)
	d4a <- data.frame(
		practice_id = as.character(r4a[["INNOVATION/CONVENTIONAL_PRACTICES_ID"]]),
		category = r4a[["PRODUCT CATEGORY"]],
		N_pct = r4a[["NITROGEN (N)"]],
		P_pct = r4a[["PHOSPHORUS (P)"]],
		K_pct = r4a[["POTASSIUM (K)"]],
		other = r4a[["OTHER NUTRIENTS (OPTIONAL)"]],
		amount = r4a[["AMOUNT OF PRODUCT APPLIED"]],
		units = r4a[["UNITS/HA"]],
		fertilization_method = r4a[["PLACE OF APPLICATION"]],
		fertilizer_date = r4a[["APPLICATION DATE"]],
		fertilizer_type = toupper(trimws(as.character(r4a[["PRODUCT NAME APPLIED"]])))
	)

	i <- !is.na(d4a$fertilizer_date) & grepl("/", d4a$fertilizer_date)
	d4a$fertilizer_date[i] <- as.character(as.Date(d4a$fertilizer_date[i], "%d/%m/%Y"))
	d4a$fertilizer_date[d4a$fertilizer_date == "213-05-28"] <- "2013-05-28"

	keep_f <- !is.na(d4a$practice_id) &
		d4a$category %in% c("FERTILIZER", "FOLIAR FERTILIZER") &
		d4a$units == "KG_HA" &
		rowSums(is.na(d4a[, c("N_pct", "P_pct", "K_pct", "other")])) < 4
	f <- d4a[keep_f, ]

	ft <- gsub("  +", " ", f$fertilizer_type)
	ft <- gsub("MEZLA|MEZLCA|MECLA|ME\\.CLA|MEZCAL", "MEZCLA", ft)

	# Standardize common Spanish/commercial product names to terminag fertilizer_type values
	ft <- gsub("UREA DE LENTA LIBERACION|UREA RECUBIERTA COLANTA GRADO|UREA ESN", "SR-urea", ft)
	ft <- gsub("UREA 46.00.00|UREA PRILADA|UREA ESTABILIZADA|UREA MINERALIZADA", "urea", ft)
	ft <- gsub("^UREA$", "urea", ft)
	ft <- gsub("CLORURO DE ZINC", "ZnCl2", ft)
	ft <- gsub("CLORURO DE CALCIO", "CaCl2", ft)
	ft <- gsub("CLORURO DE AMONIO", "NH4Cl", ft)
	ft <- gsub("CLORURO DE POTA.IO|^KCL$|^KCL SOLUBLE$", "KCl", ft)
	ft <- gsub("SULFATO DE AMONIO|SULF..O DE AMONIO|^DAS PREMIUM$", "DAS", ft)
	ft <- gsub("SU.FATO.*IN.|SULFATO DE ZN|ZNSO4|ZINC", "ZnSO4", ft)
	ft <- gsub("SULFATO FERRO.O|SULFATO FERRROSO|SULFATO FEROSO|SULFATO DE FERROSO|SULFATO DE FIERRO|FE SO4", "FeSO4", ft)
	ft <- gsub("SULFATO TRIBASICO DE COBRE", "Copper sulfate tribasic", ft)
	ft <- gsub("SUL..TO DE COBRE", "CuSO4", ft)
	ft <- gsub("SULFATO DE MAGNE.IO|SULMAG", "MgSO4", ft)
	ft <- gsub("SULFATO DE POTASIO", "SOP", ft)
	ft <- gsub("TIOSULFURO DE AMONIO", "ATS", ft)
	ft <- gsub("FOSFATO DIAMONICO \\(DAP\\)|FOSFATO DIAMONICO|^DAP 18-46-00$|^18 ?-?46-00$", "DAP", ft)
	ft <- gsub("FOSFATO MONOAMONICO|^MAP TECNICO$|^11-52-00$", "MAP", ft)
	ft <- gsub("SUPERFOSFATO SIMPLE|SUPER FOSFATO DE CALCIO SIMPLE", "SSP", ft)
	ft <- gsub("SUPERFOSFATO TRIPLE|SUPER FOSFATO DE CALCIO TRIPLE", "TSP", ft)
	ft <- gsub("FOSFONITRATO", "NP", ft)
	ft <- gsub("ACIDO FOSFORICO", "PA", ft)
	ft <- gsub("AMONIACO ANHIDRO", "NH3", ft)
	ft <- gsub("AGUA AMONIACAL", "Aqua ammonia", ft)
	ft <- gsub("NITRATO DE AMONIO", "AN", ft)
	ft <- gsub("NITRATO DE POTASIO", "KNO", ft)
	ft <- gsub("NITRATO DE CALCIO", "CN", ft)
	ft <- gsub("^CAN ?27|^CAM 27|^CAN-27|^SUPER CAN 27|NITROGENO CON CALCIO", "CAN", ft)
	ft <- gsub("^UAN-?32$", "UAN", ft)
	ft <- gsub("NITROSULFATO|^ASN$|^ENTEC 26.*", "Ammonium nitrate sulfate", ft)
	ft <- gsub("POLIFOSFATO AMONICO", "Ammonium polyphosphate", ft)
	ft <- gsub("ACIDO BORICO", "H3BO3", ft)
	ft <- gsub("^BORAX$", "Borax", ft)
	ft <- gsub("^AZUFRE.*$", "S", ft)
	ft <- gsub("K-MAG|^KMAG$", "KMgS", ft)
	ft[grep("YARA.*TAR|YA.*ST|STAR YARA|SATR YARA", ft)] <- "NPKMgSZn"
	ft[grep("YARA.*AC|YARA.*21|^ACT.VA|^ACTIUVA|^ACTICA", ft)] <- "NPKMgSZn"
	ft[grep("YARA.*H.DRAN", ft)] <- "NPKBMgSZn"
	ft[grep("YARA.*COMPLEX", ft)] <- "NPKBFeMgMnSZn"
	ft[grep("YARA.*NITRO|^NITROMAG|^NITRO MAG", ft)] <- "NCaMg"
	ft[grep("^(NINGUNO|NO APLICA|NO APLICO)$", ft)] <- "none"
	ft[grep("^(TRIPLE |NPK|MEZCLA|FORMULA|BLAUKORN|NITROFOS[KC]A|POL[IY]FEED|ENTEC 20|UNIK|CANERO|COMPLEJO)", ft)] <- "NPK"
	ft[grep("^ZnSO4", ft)] <- "ZnSO4"
	ft[grep("^FeSO4", ft)] <- "FeSO4"
	ft[grep("^MgSO4", ft)] <- "MgSO4"

	# Map remaining local/proprietary brand names via reported N-P-K content so only valid terminag codes remain
	valid_ft <- c(
		"urea", "SR-urea", "DAP", "MAP", "DAS", "SSP", "TSP", "KCl", "SOP", "AN", "CAN", "CN", "KNO",
		"NH3", "NH4Cl", "Aqua ammonia", "UAN", "PA", "ATS", "KMgS", "S", "Borax", "H3BO3", "ZnSO4",
		"FeSO4", "MgSO4", "CuSO4", "Copper sulfate tribasic", "ZnCl2", "CaCl2", "NCaMg",
		"Ammonium nitrate sulfate", "Ammonium polyphosphate",
		"NPK", "NP", "NPKMgSZn", "NPKBMgSZn", "NPKBFeMgMnSZn", "none", "unknown"
	)
	unmatched <- !(ft %in% valid_ft)
	has_n <- !is.na(f$N_pct) & f$N_pct > 0
	has_p <- !is.na(f$P_pct) & f$P_pct > 0
	has_k <- !is.na(f$K_pct) & f$K_pct > 0
	ft[unmatched & has_n & has_p & has_k] <- "NPK"
	ft[unmatched & has_n & has_p & !has_k] <- "NP"
	ft[!(ft %in% valid_ft)] <- "unknown"
	f$fertilizer_type <- ft

	fm_map <- c(
		"A LA SEMILLA" = "seed treatment",
		"BURIED IN THE SOIL" = "incorporated",
		"FOLIAR" = "foliar",
		"IN IRRIGATION / LIQUIDS" = "fertigation",
		"INYECTADO" = "injected",
		"INYECTADO (FERTILIZANTES LIQUIDOS)" = "injected",
		"ON THE SURFACE" = "broadcast",
		"SUELO" = "soil"
	)
	f$fertilization_method <- unname(fm_map[f$fertilization_method])

	# Convert P2O5 -> P (/ 2.29) and K2O -> K (/ 1.2051)
	f$N_fertilizer <- f$amount * f$N_pct / 100
	f$P_fertilizer <- f$amount * f$P_pct / 100 / 2.29
	f$K_fertilizer <- f$amount * f$K_pct / 100 / 1.2051

	f_amount <- aggregate(f[, c("N_fertilizer", "P_fertilizer", "K_fertilizer")], list(practice_id = f$practice_id), sum, na.rm = TRUE)
	f_amount$N_fertilizer <- round(f_amount$N_fertilizer, 2)
	f_amount$P_fertilizer <- round(f_amount$P_fertilizer, 2)
	f_amount$K_fertilizer <- round(f_amount$K_fertilizer, 2)
	f_splits <- aggregate(f$N_fertilizer, list(practice_id = f$practice_id), function(x) sum(!is.na(x) & x > 0))
	names(f_splits)[2] <- "N_splits"
	f_str <- aggregate(f[, c("fertilizer_date", "fertilizer_type", "fertilization_method")], list(practice_id = f$practice_id), function(x) {
		x <- unique(x[!is.na(x) & nzchar(x)])
		if (length(x) == 0) NA_character_ else paste(x, collapse = "; ")
	})
	fert <- merge(f_amount, f_splits, by = "practice_id")
	fert <- merge(fert, f_str, by = "practice_id")

	# Merge d1 (plot-level via practice_id; farmer-level fallback for e-Agrology rows with NA practice_id)
	d1_plot <- d1[!is.na(d1$practice_id), ]
	d1_plot$hhid <- NULL
	d <- merge(d2, d1_plot, by = "practice_id", all.x = TRUE)

	# Fill adm1/adm2 from r2 where missing (e.g. e-Agrology rows with NA practice_id)
	d$adm1[is.na(d$adm1)] <- d$adm1_r2[is.na(d$adm1)]
	d$adm2[is.na(d$adm2)] <- d$adm2_r2[is.na(d$adm2)]
	d$adm1_r2 <- d$adm2_r2 <- NULL

	d <- merge(d, fert, by = "practice_id", all.x = TRUE)
	d$practice_id <- NULL

	d$country <- "Mexico"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$geo_from_source <- TRUE
	d$yield_isfresh <- NA

	# fill coordinates with the mean of other samples in the same group
	fill_geo <- function(d, grp) {
		ok <- complete.cases(d[grp])
		key <- do.call(paste, c(d[grp], sep = "|"))
		mlon <- tapply(d$longitude[ok], key[ok], mean, na.rm = TRUE)
		mlat <- tapply(d$latitude[ok], key[ok], mean, na.rm = TRUE)
		j <- ok & is.na(d$longitude); d$longitude[j] <- as.vector(mlon[key[j]])
		j <- ok & is.na(d$latitude); d$latitude[j] <- as.vector(mlat[key[j]])
		d$longitude[is.nan(d$longitude)] <- NA
		d$latitude[is.nan(d$latitude)] <- NA
		d
	}

	# accent/case-insensitive names for matching
	norm <- function(x) gsub("[^a-z]", "", tolower(iconv(x, "UTF-8", "ASCII//TRANSLIT")))

	# adm1 harmonization
	d$adm1[d$adm1 %in% "Coahuila"] <- "Coahuila De Zaragoza"
	d$adm1[d$adm1 %in% "Distrito Federal"] <- "Ciudad De Mexico"
	d$adm1[is.na(d$adm1) & d$adm2 %in% "Tepeapulco"] <- "Hidalgo"

	d$geo_source <- NA_character_
	d$geo_uncertainty <- NA_real_

	# Cardenas, Tabasco: household 41306 has coordinates in Hidalgo;
	# replaced with the mean of the other Cardenas source points
	i <- d$adm1 %in% "Tabasco" & d$adm2 %in% "Cárdenas"
	bad <- i & !is.na(d$longitude) & d$longitude < -95
	ok <- i & !bad & !is.na(d$longitude) & !is.na(d$latitude)
	d$longitude[bad] <- mean(d$longitude[ok])
	d$latitude[bad] <- mean(d$latitude[ok])
	d$geo_from_source[bad] <- FALSE
	d$geo_source[bad] <- "municipality mean"
	d$geo_uncertainty[bad] <- 15000

	# missing coordinates: mean of other samples in the same municipality
	miss <- is.na(d$longitude) | is.na(d$latitude)
	d$k1 <- norm(d$adm1)
	d$k2 <- norm(d$adm2)
	d <- fill_geo(d, c("country", "k1", "k2"))
	d$k1 <- d$k2 <- NULL
	filled_mean <- miss & !is.na(d$longitude) & !is.na(d$latitude)
	d$geo_source[filled_mean] <- "municipality mean"
	d$geo_uncertainty[filled_mean] <- 15000

	# municipalities with no coordinates anywhere in the data:
	# municipal seat / municipality coordinates from Wikipedia
	geo <- data.frame(
		adm1 = c("Mexico", "Tlaxcala", "Veracruz De Ignacio De La Llave", "Yucatan",
			"Yucatan", "San Luis Potosi", "Mexico", "Chihuahua"),
		adm2 = c("Ecatepec De Morelos", "San Francisco Tetlanohcan", "Huiloapan De Cuauhtémoc",
			"Mérida", "Kantunil", "Axtla De Terrazas", "Ixtapaluca", "Aquiles Serdán"),
		lon = c(-99.0600, -98.1640, -97.1500, -89.6236, -89.0347, -98.8722, -98.8822, -105.8906),
		lat = c(19.6097, 19.2600, 18.8167, 20.9672, 20.7958, 21.4394, 19.3186, 28.5944)
	)
	# Sources:
	# https://en.wikipedia.org/wiki/Ecatepec_de_Morelos
	# https://en.wikipedia.org/wiki/San_Francisco_Tetlanohcan
	# https://es.wikipedia.org/wiki/Municipio_de_Huiloapan_de_Cuauhtémoc (18°49'N, 97°9'W)
	# https://en.wikipedia.org/wiki/Mérida,_Yucatán
	# https://en.wikipedia.org/wiki/Kantunil_Municipality
	# https://en.wikipedia.org/wiki/Axtla_de_Terrazas
	# https://en.wikipedia.org/wiki/Ixtapaluca
	# https://en.wikipedia.org/wiki/Aquiles_Serd%C3%A1n_Municipality

	m <- match(paste(norm(d$adm1), norm(d$adm2)), paste(norm(geo$adm1), norm(geo$adm2)))
	j <- (is.na(d$longitude) | is.na(d$latitude)) & !is.na(m)
	d$longitude[j] <- geo$lon[m[j]]
	d$latitude[j] <- geo$lat[m[j]]
	d$geo_source[j] <- "Wikipedia"
	d$geo_uncertainty[j] <- 15000

	d$geo_from_source[miss] <- FALSE
	d <- unique(d)

	# the rainfed maize in Chiapas, except records with very high yields, that are not in 10548624
	chiapas <- (d$adm1 %in% "Chiapas") & (d$crop %in% "maize") & (!d$irrigated) & (d$yield <= 9800) &
		(substr(d$planting_date, 1, 4) %in% 2012:2018)
	d$duplicate_in <- ifelse(chiapas, "hdl_11529_10548624", NA)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
