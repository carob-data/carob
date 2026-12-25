# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# cooperative_member: logical, is the respondent a member of a farmer association?
# crop_amount_consumed: kg of the harvest used for home consumption
# crop_amount_lost: kg of the harvest that was lost or had another use
# crop_amount_seed: kg of the harvest kept as seed
# crop_income_share: % of the household income that comes from selling yam
# land_rent: cost of renting land (currency/ha)
# project_participant: logical, is the household in the target group of the project (TRUE) or in the control group (FALSE)?
# seed_size: weight of a seed piece (g)
# slope_class: flat, gentle slope, or moderate slope
# stake_cost: cost of the stakes used to support the vines (currency/ha)

carob_script <- function(path) {

"
Dataset for: Metodología del Enfoque Participativo de Cadenas Productivas (EPCP) en Colombia: Caso Ñame, 2008.

El presente informe tiene como objetivo principal describir la situación inicial de la población objetivo y control previo a la implementación de la metodología participativa “Enfoque Participativo de Cadenas Productivas (EPCP)” ejecutado por la Corporación PBA y en el marco del proyecto de Cambio Andino, 2007-2010. El ámbito de la intervención fue la zona atlántica de Colombia, en los Municipios de Ovejas, Sampues, San Jacinto, Toluviejo, Los Palmitos, El Carmen, en los departamentos de Sucre y Bolívar. La población objetivo fueron los productores que conforman cinco asociaciones: APROS, ASOPROMAPES, ASOMUDEPAS, ASOPROYUS Y NAPOLES VENECIA y como grupo control otras asociaciones que no forman parte del proyecto del EPC. En el primer caso se aplicó un cuestionario de preguntas cerradas y fue aplicado a los jefes de familia pertenecientes a las asociaciones del grupo objetivo y a los jefes de familias de otras asociaciones del grupo control. En total se realizaron 71 encuestas al grupo objetivo y 35 al grupo control, en el año 2008.
"

	issues <- "
		Harvest was estimated by the farmers. The report says that it may be overestimated in Napoles Venecia.
		The unit of the sale prices is not given; pesos per kg fits the values and the report.
		Seed and stakes that were not bought may be included in the costs.
	"

	notes <- "
		One record for each yam type (Espino, Criollo, Diamante) or other crop of a household.
		The data are for the 2007 harvest, asked in August 2008. Farmers reported many areas as number of plants.
		Yield is the harvest (kg) divided by the area as converted to ha by the authors.
		Yield is NA for areas of 0.03 ha or less (3 records; 50,000 to 100,000 kg/ha).
		The total yield by group is the same as in the report (13.9 and 13.6 t/ha).
		Costs and labour were asked for the main yam type only. They are not used for the other types.
		Three costs of household 1008 are corrected: the total was multiplied by the number of days twice.
		Seed cost per ha is corrected for households 3015 and 5003 (calculation errors).
		Three sale prices of 3000 pesos or more, and prices of zero, are set to NA.
		Coordinates are of the town of the municipality. They match the municipalities of GADM 4.1 (Los Palmitos is 200 m outside).
		Bocashi, worm compost, biol and mycorrhiza are in OM_type; the doses are per household and converted to ha.
		NOT PROCESSED
		Problems in production, harvest and storage; processing; buyers and markets; training and information.
		Questions on associations, trust and collective action; household expenses and housing.
		Age, sex and education of other household members.
	"

	uri <- "doi:10.21223/P3_AZZZRF"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 60
	)

	f <- ff[basename(ff) == "01_DataBase Name Colombia.xlsx"]
	r <- carobiner::read.excel(f, na=c("", "NA"))

	# households. Household member 01 is the respondent
	d1 <- data.frame(
		hhid = as.character(r$NroEnc),
		# one date has year 2088 instead of 2008
		date = as.character(as.Date(sub("2088$", "2008", r$FecApl), "%d%m%Y")),
		project_participant = r$Grupo == 0,
		adm1 = r$"2Departamento",
		adm2 = r$"3Municipo",
		location = carobiner::fix_name(sub("Vereda ", "", r$"4Correg_Vereda"), "title"),
		hh_size = r$"7NroMiembros",
		sex = c("male", "female")[r$"8Sexo_01"],
		age = r$"8Edad_01",
		occupation = c("farmer", "livestock farmer", "trader", "artisan", "housekeeping", "student", "other", NA)[r$"8Ocupacion_01"],
		education = c("none", "primary incomplete", "primary", "secondary incomplete", "secondary", "higher incomplete", "higher")[r$"8Educacion_01"],
		cooperative_member = r$"28PerOrg" == 1,
		crop_income_share = r$"43NIngreso"
	)
	# two spellings of the same place
	d1$location[d1$location == "El Seibal"] <- "Ceibal"
	d1$location[d1$location == "Bajo De Oso"] <- "Bajo de Oso"

	# The three yam types have the same columns, but with another letter
	types <- c(Espino="9NE", Criollo="9NC", Diamante="9ND")
	d2 <- lapply(names(types), function(v) {
		x <- r[startsWith(names(r), types[v])]
		names(x) <- sub(types[v], "", names(x))
		data.frame(
			hhid = as.character(r$NroEnc),
			crop = "yam",
			variety = v,
			field_size = x$AreaHa,
			intercropped = x$Siembra == 2,
			row_spacing = x$DistSurcMt * 100,
			plant_spacing = x$DistPlanMt * 100,
			seed_size = x$TamSemGr,
			seed_rate = x$CantSemKg / x$AreaHa,
			# these are for the area with yam
			land_tenure = c("own", "rented", "borrowed", "shared")[r$"10Tenencia"],
			irrigated = r$"10Riego" == 1,
			slope_class = c("flat", "gentle slope", "moderate slope")[r$"10Pendiente"]
		)
	})
	d2 <- do.call(rbind, d2)
	d2 <- d2[!is.na(d2$field_size), ]

	# production of up to three yam types
	d3 <- lapply(1:3, function(i) data.frame(
		hhid = as.character(r$NroEnc),
		variety = r[[paste0("13Variedad", i)]],
		harvest = r[[paste0("13Cosecha", i)]],
		crop_amount_consumed = r[[paste0("13Consumo", i)]],
		crop_amount_sold = r[[paste0("13Venta", i)]],
		crop_amount_seed = r[[paste0("13Semilla", i)]],
		crop_amount_lost = r[[paste0("13Otro", i)]]
	))
	d3 <- do.call(rbind, d3)
	d3 <- d3[!is.na(d3$variety), ]

	# prices. There can be more than one sale (buyer or quality) of a type; use the mean price weighted by quantity
	d4 <- lapply(c("_01", "_02", "_03"), function(i) data.frame(
		hhid = as.character(r$NroEnc),
		variety = r[[paste0("21Variedad", i)]],
		kg = r[[paste0("21CantVen", i)]],
		crop_price = r[[paste0("21PrecVent", i)]]
	))
	d4 <- do.call(rbind, d4)
	# zero is used if nothing was sold. Prices of 3000, 14000 and 30000 are not possible; all others are 1000 or less
	d4 <- d4[which(d4$crop_price > 0 & d4$crop_price <= 1000 & d4$kg > 0), ]
	d4$value <- d4$kg * d4$crop_price
	d4 <- aggregate(d4[c("kg", "value")], d4[c("hhid", "variety")], sum)
	d4$crop_price <- round(d4$value / d4$kg, 1)

	d2 <- merge(d2, d3, by=c("hhid", "variety"), all.x=TRUE)
	d2 <- merge(d2, d4[c("hhid", "variety", "crop_price")], by=c("hhid", "variety"), all.x=TRUE)
	d2$yield <- d2$harvest / d2$field_size
	# small errors in the area have a large effect in areas with 100 to 300 plants
	d2$yield[d2$field_size <= 0.03] <- NA
	d2$harvest <- NULL
	d2$harvest_date <- "2007"

	# costs (pesos/ha) and labour (days) for the main yam type
	d5 <- data.frame(
		hhid = as.character(r$NroEnc),
		cost_area = r$"16_3g1CostT" / r$"16_3g1CostHa",
		land_rent = r$"16_1aCostHa",
		# cleaning, ploughing, harrowing
		land_prep_cost = rowSums(r[c("16_1bCostHa", "16_1cCostHa", "16_1dCostHa")], na.rm=TRUE),
		seed_price = r$"16_2aCostU",
		seed_cost = r$"16_2aCostHa",
		stake_cost = r$"16_2eCostHa",
		planting_cost = r$"16_3fCostHa",
		weeding_cost = rowSums(r[c("16_3g1CostHa", "16_3g2CostHa", "16_3g3CostHa")], na.rm=TRUE),
		# first harvest ("capada", Espino only), final harvest, and transport from the field
		harvest_cost = rowSums(r[c("16_3hCostHa", "16_3iCostHa", "16_3kCostHa", "16_3lCostHa")], na.rm=TRUE),
		weeding_labour = rowSums(r[c("16_3g1Cant", "16_3g2Cant", "16_3g3Cant")], na.rm=TRUE),
		# all work paid by day, except for transport from the field that often has a fixed price
		labour = rowSums(r[c("16_1bCant", "16_3aCant", "16_3bCant", "16_3cCant", "16_3dCant", "16_3eCant", "16_3fCant",
			"16_3g1Cant", "16_3g2Cant", "16_3g3Cant", "16_3hCant", "16_3j1Cant", "16_3j2Cant", "16_3j3Cant", "16_3kCant")], na.rm=TRUE),
		fert_class = r$"16_2bClase",
		fert_kg = r$"16_2bCant",
		fert_cost = r$"16_2bCostHa",
		fung_class = r$"16_2cClase",
		fung_cost = r$"16_2cCostHa",
		insect_class = r$"16_2dClase",
		insect_cost = r$"16_2dCostHa"
	)
	d5$weeding_labour <- d5$weeding_labour / d5$cost_area
	d5$labour <- d5$labour / d5$cost_area
	# no cost was reported
	d5$land_prep_cost[d5$land_prep_cost == 0] <- NA
	d5$harvest_cost[d5$harvest_cost == 0] <- NA

	# calculation errors in the cost per ha: total cost / area
	d5$seed_cost[d5$hhid == "3015"] <- 500000 / 0.25
	d5$seed_cost[d5$hhid == "5003"] <- 750000 / 0.25
	# Household 1008 paid 10000 per day. For the third weeding and the harvests the total cost (e.g. 29 days * 10000 = 290000)
	# was entered as the cost per day, and multiplied again by the number of days. Use total / 0.5 ha
	i <- d5$hhid == "1008"
	d5$weeding_cost[i] <- 288000 + 200000 + 70000 / 0.5
	d5$harvest_cost[i] <- (290000 + 35000 + 270000 + 40000) / 0.5

	# fertilizer. Triple 15 is 15-15-15 (N, P2O5, K2O)
	npk <- d5$fert_class %in% c("15", "Triple 15")
	urea <- d5$fert_class %in% "Urea"
	organic <- !(npk | urea | is.na(d5$fert_class))
	unknown <- is.na(d5$fert_class) & !is.na(d5$fert_kg)
	kgha <- d5$fert_kg / d5$cost_area
	d5$fertilizer_type <- "none"
	d5$fertilizer_type[npk] <- "NPK"
	d5$fertilizer_type[urea] <- "urea"
	d5$fertilizer_type[unknown] <- "unknown"
	d5$fertilizer_amount <- ifelse(npk | urea, kgha, 0)
	d5$N_fertilizer <- ifelse(npk, 0.15 * kgha, ifelse(urea, 0.46 * kgha, 0))
	d5$P_fertilizer <- ifelse(npk, 0.15 * kgha / 2.29, 0)
	d5$K_fertilizer <- ifelse(npk, 0.15 * kgha / 1.2051, 0)
	d5[unknown, c("fertilizer_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer")] <- NA
	d5$fertilizer_cost <- ifelse(npk | urea, d5$fert_cost, NA)
	d5$OM_used <- organic
	d5$OM_used[unknown] <- NA
	d5$OM_type <- c("Organico"="unknown", "Organicos"="unknown", "Lombriabono"="vermicompost", "Micorriza orgánico"="mycorrhiza",
		"Bokashis orgánico"="bokashi", "Bocaky"="bokashi", "Biol organico"="biol")[d5$fert_class]
	d5$OM_amount <- ifelse(organic, kgha, NA)
	d5$OM_cost <- ifelse(organic, d5$fert_cost, NA)

	# herbicides (paraquat, glyphosate) were reported as fungicide, insecticide or fertilizer. The other products are
	# benomyl (Benlate), copper oxychloride, dimethoate (Roxion), chlorpyrifos (Lorsban), malathion and cypermethrin.
	paraquat <- grepl("gramo|grama|paracua", d5$fung_class, ignore.case=TRUE)
	glyphosate <- grepl("gli", d5$insect_class, ignore.case=TRUE)
	d5$herbicide_product <- ifelse(paraquat, "paraquat dichloride", ifelse(glyphosate, "glyphosate", NA))
	d5$herbicide_product[d5$hhid == "2007"] <- "glyphosate"
	d5$herbicide_used <- !is.na(d5$herbicide_product)
	d5$herbicide_cost <- ifelse(paraquat, d5$fung_cost, ifelse(glyphosate, d5$insect_cost, NA))
	d5$fungicide_used <- !is.na(d5$fung_cost) & !paraquat
	d5$fungicide_product <- c("Benlate"="benomyl", "Oxicloruro"="copper oxychloride", "oxicloruro"="copper oxychloride")[d5$fung_class]
	# not given, not known (Divron), or a number
	d5$fungicide_product[d5$fungicide_used & is.na(d5$fungicide_product)] <- "unknown"
	d5$fungicide_cost <- ifelse(d5$fungicide_used, d5$fung_cost, NA)
	d5$insecticide_used <- !is.na(d5$insect_cost) & !glyphosate
	d5$insecticide_product <- c("Lorsban"="chlorpyrifos", "Sipermetrina"="cypermethrin", "Roxion"="dimethoate", "Malatium"="malathion")[d5$insect_class]
	d5$insecticide_product[d5$insecticide_used & is.na(d5$insecticide_product)] <- "unknown"
	d5$insecticide_cost <- ifelse(d5$insecticide_used, d5$insect_cost, NA)
	d5$fert_class <- d5$fert_kg <- d5$fert_cost <- d5$fung_class <- d5$fung_cost <- d5$insect_class <- d5$insect_cost <- NULL

	# The costs are for the type with the same area as used for the costs. For two households that is the total area
	d2$total <- ave(d2$field_size, d2$hhid, FUN=sum)
	d2 <- merge(d2, d5, by="hhid", all.x=TRUE)
	i <- abs(d2$field_size - d2$cost_area) < 0.005 | abs(d2$total - d2$cost_area) < 0.005
	d2[!(i %in% TRUE), setdiff(names(d5), "hhid")] <- NA
	d2$total <- d2$cost_area <- NULL
	d2$currency <- "COP"

	# other crops; only the area is known
	crops <- c("Yuca"="cassava", "yuca"="cassava", "Maiz"="maize", "Platano"="plantain", "Ajonjolí"="sesame", "Patilla"="watermelon")
	d6 <- lapply(c("9N1", "9N2"), function(i) data.frame(
		hhid = as.character(r$NroEnc),
		crop = crops[r[[paste0(i, "Cultivo")]]],
		field_size = r[[paste0(i, "AreaHa")]],
		intercropped = r[[paste0(i, "Siembra")]] == 2,
		row_spacing = r[[paste0(i, "DistSurcMt")]] * 100
	))
	d6 <- do.call(rbind, d6)
	d6 <- d6[!(is.na(d6$crop) | is.na(d6$field_size)), ]

	d <- carobiner::bindr(d2, d6)
	d <- merge(d1, d, by="hhid")

	geo <- data.frame(
		adm2 = c("El Carmen", "Los Palmitos", "Ovejas", "Sampues", "San Jacinto", "Toluviejo"),
		latitude = c(9.7174, 9.3789, 9.5267, 9.1836, 9.8275, 9.4517),
		longitude = c(-75.1202, -75.2669, -75.2269, -75.3817, -75.1219, -75.4369),
		# largest distance to the boundary of the municipality
		geo_uncertainty = c(29400, 19600, 23500, 19000, 22600, 20900)
	)
	d <- merge(d, geo, by="adm2", all.x=TRUE)
	d$geo_from_source <- FALSE
	d$geo_source <- "LLM memory"

	d$country <- "Colombia"
	# one survey
	d$trial_id <- "1"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_part <- ifelse(d$crop == "yam", "tubers", NA)
	d$yield_isfresh <- ifelse(d$crop == "yam", TRUE, NA)
	d$yield_moisture <- NA_real_

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
