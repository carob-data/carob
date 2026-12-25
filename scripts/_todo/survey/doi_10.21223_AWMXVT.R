# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# decision_support (logical): did the farmer use the decision support tool (HAD) for late blight management?

## NEW VALUES
# crop_rotation: ulluco
# pest_species: slug
# disease: bacterial rot, dry rot, nematodes

carob_script <- function(path) {

"
Dataset for: Value food looses at production level in potato value chain of Carchi-Ecuador

La medición de las pérdidas de alimentos (cantidad y valor) y sus causas a lo largo de la cadena de valor puede proporcionar información para mejorar su eficiencia mediante el diseño y la implementación de cambios tecnológicos / institucionales. Esto podría apoyar el aumento de la disponibilidad de alimentos al reducir las pérdidas y desperdicio en los puntos críticos donde ocurren, y así reducir el uso de insumos agrícolas y la presión sobre la tierra. En la cadena de valor de la papa de Ecuador, con origen en la zona de producción de la provincia de Carchi, y cuya producción de papa fresca sirve a los consumidores finales de la ciudad de Quito y a las empresas de transformación, el CIP realizó un estudio en el año 2016. Este estudio fue liderado por el programa PIM (Política, Institución y Mercados), cuyo propósito era desarrollar un marco metodológico para medir las pérdidas de valor y sus causas a lo largo de cadenas alimentarias en los países en desarrollo mediante la prueba de diferentes modelos. Un hallazgo importante del caso de estudio particular de Ecuador mostró que las pérdidas en esta cadena alimentaria son absorbidas principalmente por los productores en etapas previas a la cosecha, siendo una de las principales causas de riesgo de pérdida el ataque del tizón tardío de la papa. Estos resultados, finalmente motivaron la implementación de un estudio piloto (Randomized Control Trial) en el año 2018 con la misma muestra de productores que fueron estudiados el 2016, para investigar el efecto de la implementación de la 'Herramienta de apoyo a la decisión (HAD) para el manejo integrado del tizón tardío de la papa'. Esta base de datos muestra los datos recopilados utilizando la misma encuesta que se aplicó inicialmente en el año 2016, aplicada en 2018 a la muestra de productores que participaron en el estudio piloto de uso de la HDA. La encuesta incluye cinco secciones que recogieron los siguientes datos: i) Caracterización de la muestra de productores en términos de variables socioeconómicas y geográficas básicas ii) Opciones agronómicas en etapas previas a la cosecha en términos de tipos de insumos y su valor, iii) La cantidad total de papa producida y su calidad en términos de categorías de mercado y daños a la calidad; Registros de producción de papa en la misma parcela y la misma variedad: peor y mejor campaña; el destino final del producto (consumo doméstico, mercado, alimento para animales, semilla) y las pérdidas en la negociación del mercado debido a brechas en la calidad, iv) Pérdidas reportadas en términos de desperdicio (pérdida total) o pérdida de valor de mercado (pérdida de calidad) en los procesos agrícolas precosecha-cosecha-postcosecha. v) Una evaluación cualitativa del paquete tecnológico utilizado por el grupo de tratamiento de productores.
"

	issues <- "
	Yields are high for Ecuador (median 50 t/ha); the plots are small (300 m2) and their size was estimated by the farmer.
	The composition of Fertipapa (used by most farmers) is not given; N, P and K are NA if it was used.
	The production is in quintales. It is assumed to be the quintal of 100 pounds (45.36 kg) that is used in Ecuador.
"

	notes <- "
	Randomized trial with 131 farmers that used a decision support tool for late blight, and 134 that did not.
	One plot for each farmer, all with the variety Superchola, planted in January to July 2018.
	The conversion factor for pounds in the source (0.01) confirms that a quintal is 100 pounds.
	Yields above 120 t/ha are NA (8 records).
	Marketable yield is the sum of the tubers in the classes above 4 cm (categories 1, 2, 3 and seed).
	Elevation was only recorded for 65 plots; values above 3800 m are NA.
	Diseases were only asked if fungicides were used, and insect pests if insecticides were used.
	Costs are for the whole plot in the source and were divided by the area.
	NOT PROCESSED: doses of pesticides, damage and losses, labour, buyers, assets, evaluation of the tool.
	NOT PROCESSED: best and worst harvest that the farmer remembers for the same plot.
"

	uri <- "doi:10.21223/AWMXVT"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP; OAGRO",
		publication = NA,
		project = "PIM",
		design = "randomized controlled trial; farmers are the replicates",
		data_type = "survey",
		treatment_vars = "decision_support",
		response_vars = "yield;yield_marketable",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 75
	)

	## the name of the file has an accent
	f <- ff[grep("^01_DataSet", basename(ff))]
	## P and F are used for questions that were not asked
	nas <- c("", "NA", "P", "F")
	r1 <- carobiner::read.excel(f, sheet="1. DATOS PRODUCTOR", na=nas)
	r2 <- carobiner::read.excel(f, sheet="2. DATOS AGRONOMICOS PARCELA", na=nas)
	r3 <- carobiner::read.excel(f, sheet="3. DATOS PRODUCCION Y CALIDAD", na=nas)
	r4 <- carobiner::read.excel(f, sheet="4. DATOS PERCEPCION PERDIDA", na=nas)

	quintal <- 45.36

	d1 <- data.frame(
		hhid = as.character(r1$unique_id),
		country = "Ecuador",
		adm1 = r1$provincia,
		adm2 = ifelse(r1$canton == "Huaca", "San Pedro de Huaca", r1$canton),
		adm3 = gsub("La  Libertad", "La Libertad", sub(" \\(Cabecera [cC]antonal\\)", "", r1$parroquia)),
		location = r1$recinto,
		elevation = r1[["gps-Altitude"]],
		decision_support = r1$tratamiento == 1,
		sex = c("male", "female")[r1$M01_03],
		age = r1$M01_04,
		education = c("none", "kindergarten", "primary", "secondary", "primary", "high school", "university", "university", "postgraduate")[r1$nivel_estudios],
		farming_experience = r1$M02_01a
	)
	d1$elevation[d1$elevation > 3800] <- NA

	seed <- c("own, positive selection", "own", "INIAP, certified", "INIAP, registered", "commercial", "farmers association, certified", "other farmer")
	rotation <- paste0(
		ifelse(r2$M02_05a_1_1 %in% 1, "pasture;", ""), ifelse(r2$M02_05a_2_1 %in% 1, "maize;", ""), ifelse(r2$M02_05a_3_1 %in% 1, "onion;", ""),
		ifelse(r2$M02_05a_4_1 %in% 1, "carrot;", ""), ifelse(r2$M02_05a_5_1 %in% 1, "ulluco;", ""), ifelse(r2$M02_05a_6_1 %in% 1, "faba bean;", ""),
		ifelse(r2$M02_05a_7_1 %in% 1, "pea;", ""), ifelse(r2$M02_05a_8_1 %in% 1, "quinoa;", ""), ifelse(r2$M02_05a_10_1 %in% 1, "common bean;", ""),
		ifelse(r2$M02_05a_11_1 %in% 1, "barley;", ""), ifelse(r2$M02_05a_o_1 %in% "Avena", "oats;", ""), ifelse(r2$M02_05a_o_1 %in% "Chocho", "lupin;", ""))
	diseases <- paste0(
		ifelse(r2$enfermedades_1_1 %in% 1, "potato late blight;", ""), ifelse(r2$enfermedades_2_1 %in% 1, "black scurf;", ""),
		ifelse(r2$enfermedades_4_1 %in% 1, "potato yellow vein virus;", ""), ifelse(r2$enfermedades_6_1 %in% 1, "bacterial rot;", ""),
		ifelse(r2$enfermedades_7_1 %in% 1, "dry rot;", ""), ifelse(r2$enfermedades_9_1 %in% 1, "rust;", ""), ifelse(r2$enfermedades_10_1 %in% 1, "septoria;", ""),
		ifelse(r2$enfermedades_11_1 %in% 1, "early blight;", ""), ifelse(r2$enfermedades_14_1 %in% 1, "nematodes;", ""))
	pests <- paste0(
		ifelse(r2$insectos_1_1 %in% 1, "Andean potato weevil;", ""), ifelse(r2$insectos_2_1 %in% 1, "Tecia solanivora;", ""), ifelse(r2$insectos_3_1 %in% 1, "flea beetle;", ""),
		ifelse(r2$insectos_4_1 %in% 1, "thrips;", ""), ifelse(r2$insectos_5_1 %in% 1, "leafminer;", ""), ifelse(r2$insectos_9_1 %in% 1, "aphid;", ""),
		ifelse(r2$insectos_10_1 %in% 1, "slug;", ""))

	## up to nine products: the first application had 1 to 5 products, the second 1 to 3, and the third 1
	i <- c("1_1_1", "1_1_2", "1_1_3", "1_1_4", "1_1_5", "1_2_1", "1_2_2", "1_2_3", "1_3_1")
	fert <- data.frame(
		hhid = rep(as.character(r2$unique_id), length(i)),
		product = unlist(r2[paste0("calc_var61_", i)]),
		kg = unlist(r2[paste0("quant_kg_M02_10_c_", i)]),
		cost = unlist(r2[paste0("M02_10_p_", i)]),
		row.names = NULL
	)
	fert <- fert[!is.na(fert$product), ]
	products <- data.frame(
		product = c("18 - 46 - 0 (Fosfato diamonico)", "Superfosfato Triple (0-46-0)", "Muriato de Potasio", "Sulfato de amonio", "Fertilizante 10 - 30 -10",
			"Fertilizante 8 - 20 - 20", "Fertilizante 15 - 15 -15", "12-32-12", "Ecoabonaza"),
		fertilizer_type = c("DAP", "TSP", "KCl", "DAS", "NPK", "NPK", "NPK", "NPK", "none"),
		N = c(18, 0, 0, 21, 10, 8, 15, 12, 0),
		P2O5 = c(46, 46, 0, 0, 30, 20, 15, 32, 0),
		K2O = c(0, 0, 60, 0, 10, 20, 15, 12, 0)
	)
	fert <- merge(fert, products, by="product", all.x=TRUE)
	## Fertipapa and other brand names of compound fertilizers for potato
	fert$fertilizer_type[is.na(fert$fertilizer_type)] <- "unknown"
	## Ecoabonaza is composted poultry manure
	fert$OM_amount <- ifelse(fert$product == "Ecoabonaza", fert$kg, 0)
	fert$fertilizer_amount <- ifelse(fert$product == "Ecoabonaza", 0, fert$kg)
	fert$N_fertilizer <- fert$kg * fert$N / 100
	fert$P_fertilizer <- fert$kg * fert$P2O5 / 229
	fert$K_fertilizer <- fert$kg * fert$K2O / 120.51
	fert$fertilizer_cost <- fert$cost
	totals <- aggregate(fert[c("fertilizer_amount", "OM_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer", "fertilizer_cost")], fert["hhid"], sum)
	types <- aggregate(fert["fertilizer_type"], fert["hhid"], \(x) paste(unique(x[x != "none"]), collapse=";"))

	d2 <- data.frame(
		hhid = as.character(r2$unique_id),
		variety = "Superchola",
		seed_rate = r2$quant_quint_M02_03_4_1 * quintal,
		seed_cost = r2$M02_03_4p_1,
		seed_source = seed[r2$M02_03_5_1],
		row_spacing = r2$quant_cm_M02_03_6_1,
		plant_spacing = r2$quant_cm_M02_03_7_1,
		crop_rotation = ifelse(r2$M02_04_1 == 2, NA, sub(";$", "", rotation)),
		hired_labour = r2$M02_07a_1 == 1,
		irrigated = r2$M2_07_1 == 1,
		irrigation_method = ifelse(r2$M2_07_1 == 2, "none", ifelse(r2$M2_08_2_1 %in% 1, "sprinkler", "surface")),
		fungicide_used = r2$problemas_2_1 == 1 & !(r2$fungicida_35_1 %in% 1),
		insecticide_used = r2$problemas_1_1 == 1 & !(r2$insecticida_20_1 %in% 1),
		herbicide_used = (r2$herbicida_1_1 %in% 1) | (r2$herbicida_2_1 %in% 1) | (r2$herbicida_3_1 %in% 1),
		disease = ifelse(r2$problemas_2_1 == 0, NA, sub(";$", "", diseases)),
		pest_species = ifelse(r2$problemas_1_1 == 0, NA, sub(";$", "", pests))
	)
	d2$crop_rotation[d2$crop_rotation == ""] <- NA
	d2$disease[d2$disease == ""] <- NA
	d2$pest_species[d2$pest_species == ""] <- NA

	d3 <- data.frame(
		hhid = as.character(r3$unique_id),
		field_size = r3$quant_ha_M03_01_3_1,
		planting_date = as.character(as.Date(r3$M3a_01A1_1, "%b %d %Y")),
		yield = r3$quant_quint_M3a_01A7_1 * quintal / r3$quant_ha_M03_01_3_1,
		yield_marketable = (r3$M3a_01A13_1 + r3$M3a_01A14_1 + r3$M3a_01A15_1 + r3$M3a_01A17_1) * quintal / r3$quant_ha_M03_01_3_1,
		percentage_sold = 100 * r3$quant_quint_M4a_05B1_1 / r3$quant_quint_M3a_01A7_1,
		crop_price = r3$price_per_quintal_M4a_05B2_1 / quintal
	)
	d3$yield_marketable[d3$yield > 120000] <- NA
	d3$yield[d3$yield > 120000] <- NA

	d4 <- data.frame(
		hhid = as.character(r4$unique_id),
		harvest_date = as.character(as.Date(r4$M4a_01A2_m_1, "%b %d %Y"))
	)

	d <- merge(d1, d2, by="hhid", all.x=TRUE)
	d <- merge(d, totals, by="hhid", all.x=TRUE)
	d <- merge(d, types, by="hhid", all.x=TRUE)
	d <- merge(d, d3, by="hhid", all.x=TRUE)
	d <- merge(d, d4, by="hhid", all.x=TRUE)

	v <- c("seed_rate", "seed_cost", "fertilizer_amount", "OM_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer", "fertilizer_cost")
	d[v] <- d[v] / d$field_size
	d$OM_used <- d$OM_amount > 0
	d$OM_type <- ifelse(d$OM_used, "poultry manure", "none")
	d$currency <- "USD"
	d$crop <- "potato"
	d$yield_part <- "tubers"
	d$yield_isfresh <- TRUE
	d$yield_moisture <- as.numeric(NA)
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	geo <- data.frame(
		adm2 = c("Bolivar", "Espejo", "San Pedro de Huaca", "Mira", "Montufar", "Tulcan"),
		latitude = c(0.500, 0.620, 0.633, 0.550, 0.594, 0.812),
		longitude = c(-77.900, -77.930, -77.727, -78.033, -77.833, -77.717)
	)
	d <- merge(d, geo, by="adm2", all.x=TRUE)
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 15000
	d$geo_source <- "LLM memory"

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
