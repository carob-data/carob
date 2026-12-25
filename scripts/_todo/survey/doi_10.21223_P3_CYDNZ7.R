# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# cooperative_member: logical, is the respondent a member of a producer association?
# crop_amount_consumed: kg of the harvest used for home consumption
# crop_amount_seed: kg of the harvest kept as seed
# crop_amount_processed: kg of the harvest that was processed (e.g. chuno, freeze-dried potato)
# crop_amount_lost: kg of the harvest that was discarded or had another use
# crop_income_share: % of the household income that comes from selling potato
# project_participant: logical, is the household in the target group of the project (TRUE) or in the control group (FALSE)?
# variety_group: improved, native bitter or native floury potato

## NEW VALUES
# crop: ulluco, oca, mashua (Andean tuber crops)
# animal: llama, alpaca

carob_script <- function(path) {

"
Dataset for: Estudio de base de la metodología Madre&Bebe Caso: Red Latinpapa - Peru, 2008.

El presente es un informe del estudio de base de la metodología “Mamá y Bebé” (M&B), desde 2008, la Red Latinpapa formó un equipo de trabajo para seleccionar un grupo de clones avanzados del programa de mejoramiento del CIP, integrando a varias instituciones como los programas nacionales de investigación (INIA, universidades e institutos), las ONGs, grupos de agricultores y empresas privadas (tiendas, procesadoras y restaurantes). Cada equipo, por región o lugar, se llama “Consorcio de SPV”. Con estos consorcios, la Red Latinpapa halló como aliado al Proyecto Alianza Cambio Andino, para difundir el método Mamá y Bebé (MyB) en Perú. En 2008, el método se implementó en cuatro regiones productoras de papa en los Andes centrales, a una altitud mayor de 3 000 msnm, donde prevalecen los pequeños agricultores: Cusco, Huancavelica, Huánuco y Junín. En el primer año, solo tres consorcios establecieron los ensayos en las parcelas Mamá y Bebé según los lineamientos del método: el consorcio Junín (liderado por el Instituto Nacional de Innovación Agraria/Santa Ana), el consorcio Huancavelica-Junín (liderado por la ONG Grupo Yanapai) y el consorcio Huancavelica (liderado por la Universidad para el Desarrollo Andino - UDEA). Los consorcios cuentan con un estudio de línea de base y un estudio de monitoreo e impacto, elaborados por Cambio Andino. La capacitación se realizó en junio de 2008, en la estación experimental del CIP en Huancayo, Junín. Participaron 14 técnicos y 3 agricultores. Luego, los técnicos ejecutaron el método. Establecieron los ensayos a finales de 2008, en la época de lluvias. En 2009, se hicieron las evaluaciones en floración (en febrero) y las evaluaciones en cosecha (en mayo). En este ciclo, los consorcios de Cusco, Huancavelica, Junín y Huancavelica-Junín establecieron los ensayos en siete lugares.
"

	issues <- "
		There is no yield: the area of the crops was not asked.
		The unit of area is the plot; the size of the plots is not known.
	"

	notes <- "
		This is the baseline survey for a mother and baby trial project; it has no trial data.
		One record for each improved potato variety of a household, and one for each type of native potato and other crop.
		Season 2007-2008. The planting month is known for improved potato. It is from April to December, and is taken to be in 2007.
		Price is the mean of all sales (qualities) of a variety, weighted by the quantity.
		The price of 50 soles/kg of household 2005 is set to NA. All other prices are 2.3 or less.
		Two improved varieties written together were planted as a mixture or have one harvest.
		The district 'Chinchas' is Chinchao, 'Tambo Sausa' is Sausa, and 'Huancas' is a community in Yauyos.
		The district Chupaca is in the province Chupaca, not Huancayo.
		Coordinates are the centroid of the district from GADM 4.1, or the city of Jauja if the district is not clear.
		Livestock numbers are in the long table (hhid, animal, heads). The order of the animals is that of the questionnaire;
		the data dictionary leaves out guinea pigs, so that its other animals are in the wrong column.
		MISSING
		Area of the plots, planting and harvest dates, and inputs.
		NOT PROCESSED
		Seed planted (kg) and harvest (kg) of the improved varieties; these can not become a yield without area.
		Origin of the seed for mixed records, years growing a variety, and reasons to grow a variety.
		Problems, buyers, training, participation and trust; household expenses, housing and equipment.
		Age, sex and education of other household members.
	"

	uri <- "doi:10.21223/P3/CYDNZ7"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 60
	)

	f <- ff[basename(ff) == "01_DataBase Madre&Bebe - Peru.xlsx"]
	r <- carobiner::read.excel(f, na=c("", "NA"))

	# household member 01 is the respondent
	d1 <- data.frame(
		hhid = as.character(r$NroEnc),
		date = as.character(as.Date(r$FecApl, "%d%m%Y")),
		adm1 = r$"2Departamento",
		adm2 = r$"3Provinvia",
		adm3 = r$"4Distrito",
		location = ifelse(is.na(r$"5Comunidad"), r$"6Centro Poblado", r$"5Comunidad"),
		project_participant = r$Grupo_Encuest == "objetivo",
		hh_size = r$"9NroMiembros",
		sex = c("male", "female")[r$"10Sexo_01"],
		age = r$"10Edad_01",
		occupation = c("farmer", "livestock farmer", "trader", "artisan", "housekeeping", "student", "other")[r$"10Ocupacion_01"],
		education = c("none", "primary incomplete", "primary", "secondary incomplete", "secondary", "higher incomplete", "higher")[r$"10Educacion_01"],
		cooperative_member = r$"17PerAsocP" == 1,
		crop_income_share = r$"24PorcVent"
	)
	d1$adm2[d1$adm2 == "Anagraes"] <- "Angaraes"
	d1$adm2[d1$adm3 %in% c("Chupaca", "3 de diciembre", "3 de Diciembre")] <- "Chupaca"
	d1$adm2[d1$adm3 == "Juaja"] <- "Jauja"
	d1$adm3[d1$adm3 == "Juaja"] <- "Paca"
	d1$adm3[d1$location %in% c("3 de diciembre", "3 se diciembre")] <- "Tres de Diciembre"
	d1$adm3[d1$adm3 %in% c("3 de diciembre", "3 de Diciembre")] <- "Tres de Diciembre"
	d1$adm3 <- carobiner::replace_values(d1$adm3, c("Chinchas", "Tambo Sausa", "Huancas"), c("Chinchao", "Sausa", "Yauyos"))
	# this is not a district
	d1$adm3[d1$adm3 == "Chucllu"] <- NA
	d1$location <- carobiner::replace_values(d1$location,
		c("3 de diciembre", "3 se diciembre", "Copcca", "Paca - Paccha", "Paca paccha"),
		c("Tres de Diciembre", "Tres de Diciembre", "Chopcca", "Paca Paccha", "Paca Paccha"))

	# improved potato varieties
	d2 <- lapply(1:5, function(i) {
		v <- paste0("12", c("Variedad", "Siembra", "Origen", "Venta", "Semilla", "AutoCons", "Procesa", "OtrosUsos"), "_0", i)
		x <- lapply(v, function(j) if (is.null(r[[j]])) rep(NA, nrow(r)) else r[[j]])
		names(x) <- c("variety", "month", "source", "crop_amount_sold", "crop_amount_seed",
			"crop_amount_consumed", "crop_amount_processed", "crop_amount_lost")
		data.frame(hhid=as.character(r$NroEnc), x)
	})
	d2 <- do.call(rbind, d2)
	d2 <- d2[!is.na(d2$variety), ]
	d2$crop <- "potato"
	d2$variety_group <- "improved"
	month <- c(abril=4, mayo=5, junio=6, julio=7, agosto=8, setiembre=9, octubre=10, noviembre=11, diciembre=12, diciembrfe=12)
	m <- month[tolower(d2$month)]
	d2$planting_date <- ifelse(is.na(m), NA, sprintf("2007-%02d", m))
	d2$seed_source <- c("farmer-saved", "purchased", "exchanged", "gift", "other")[d2$source]
	d2$month <- d2$source <- NULL

	# prices (soles/kg)
	d3 <- lapply(1:6, function(i) data.frame(
		hhid = as.character(r$NroEnc),
		variety = r[[paste0("13Variedades_0", i)]],
		kg = r[[paste0("13Cantidad_0", i)]],
		price = r[[paste0("13Precio_0", i)]]
	))
	d3 <- do.call(rbind, d3)
	d3 <- d3[which(d3$kg > 0 & d3$price < 50 & !is.na(d3$variety)), ]
	d3$value <- d3$kg * d3$price
	d3 <- aggregate(d3[c("kg", "value")], d3[c("hhid", "variety")], sum)
	d3$crop_price <- round(d3$value / d3$kg, 2)
	d2 <- merge(d2, d3[c("hhid", "variety", "crop_price")], by=c("hhid", "variety"), all.x=TRUE)
	d2$currency <- ifelse(is.na(d2$crop_price), NA, "PEN")

	# one spelling, and ; between the names of varieties
	d2$variety <- gsub(", | y ", ";", d2$variety)
	d2$variety <- gsub("Hua;a", "Huaña", d2$variety)
	d2$variety <- gsub("Verundos", "Virundos", d2$variety)
	d2$variety <- gsub("Sica", "Cica", d2$variety)
	d2$variety <- carobiner::replace_values(d2$variety,
		c("Boly", "Capiru", "Perrocholi", "Puca Wa;a", "Huaña, Wilcas", "Mezcla de variedades", "Clones avanzados"),
		c("Bole", "Capiro", "Perricholi", "Puca Waña", "Huaña;Wilcas", "mixture", "advanced clones"), must_have=FALSE)

	# improved potato without a variety, and native potato
	d4 <- data.frame(
		hhid = rep(as.character(r$NroEnc), 3),
		crop = "potato",
		variety_group = rep(c("improved", "native bitter", "native floury"), each=nrow(r)),
		seed = c(r$"11PapaMSem", r$"11PapaNASem", r$"11PapaNHSem")
	)
	d4 <- d4[!is.na(d4$seed) & !(d4$variety_group == "improved" & d4$hhid %in% d2$hhid), ]
	d4$seed <- NULL

	# other crops
	d5 <- lapply(1:5, function(i) data.frame(
		hhid = as.character(r$NroEnc),
		name = tolower(r[[paste0("11CulOtr", i)]])
	))
	d5 <- do.call(rbind, d5)
	d5 <- d5[!is.na(d5$name), ]
	crops <- c("a;u"="mashua", "añu"="mashua", "alfalfa"="lucerne", "alverja"="pea", "arbeja"="pea", "arveja"="pea",
		"avena"="oats", "quaker"="oats", "cuaquer"="oats", "cebada"="barley", "haba"="faba bean", "habas"="faba bean",
		"lentejas"="lentil", "linaza"="flax", "lisa"="ulluco", "lisas"="ulluco", "lizas"="ulluco", "olluco"="ulluco",
		"mai"="maize", "maiz"="maize", "oca"="oca", "pasto"="pasture", "pastos"="pasture", "quinua"="quinoa",
		"tarwi"="tarwi", "trawi"="tarwi", "trico"="wheat", "trigo"="wheat", "verduras"="vegetable")
	d5$crop <- unname(crops[d5$name])
	# potato that is already in the other tables (Amarilis, Papa huayro), and names that are not a known crop (Ccasabol, Chucro)
	d5 <- unique(d5[!is.na(d5$crop), c("hhid", "crop")])

	d <- carobiner::bindr(d2, d4, d5)
	d <- merge(d1, d, by="hhid")

	# centroids of the districts from GADM 4.1; uncertainty is the largest distance to the boundary
	geo <- data.frame(
		adm3 = c("Yauli", "Anchonga", "Lircay", "Ollantaytambo", "Urubamba", "Chupaca", "Tres de Diciembre", "Quilcas", "Yauyos", "Paca", "Sausa", "Chinchao", "Churubamba"),
		latitude = c(-12.8195, -12.8847, -13.1146, -13.2345, -13.2442, -12.0706, -12.1247, -11.8845, -11.7988, -11.6895, -11.7942, -9.6138, -9.7032),
		longitude = c(-74.8196, -74.7047, -74.7567, -72.3119, -72.1337, -75.2822, -75.2458, -75.1561, -75.5139, -75.5262, -75.4825, -75.9848, -76.2543),
		geo_uncertainty = c(17400, 7700, 23500, 29600, 9800, 7900, 4500, 14300, 3800, 7200, 2100, 31900, 27100)
	)
	d <- merge(d, geo, by="adm3", all.x=TRUE)
	d$geo_source <- "GADM 4.1"
	# household in Chucllu, Jauja: the city of Jauja
	i <- is.na(d$adm3)
	d$latitude[i] <- -11.7758
	d$longitude[i] <- -75.4966
	d$geo_uncertainty[i] <- 71300
	d$geo_source[i] <- "LLM memory"
	d$geo_from_source <- FALSE
	d$country <- "Peru"

	# one survey
	d$trial_id <- "1"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield <- NA_real_
	d$yield_part <- ifelse(d$crop == "potato", "tubers", NA)
	d$yield_isfresh <- ifelse(d$crop == "potato", TRUE, NA)
	d$yield_moisture <- NA_real_

	# livestock
	animals <- c("a"="poultry", "b"="guinea pig", "c"="sheep", "d"="pig", "e"="horse", "f"="cattle")
	dlong <- lapply(names(animals), function(i) data.frame(
		hhid = as.character(r$NroEnc),
		animal = animals[[i]],
		heads = r[[paste0("36", i, "Cuant")]]
	))
	dlong <- do.call(rbind, dlong)
	other <- data.frame(
		hhid = as.character(r$NroEnc),
		# 60 'Alpaca, llama' of one household are not used
		animal = c("Pavo"="turkey", "Alpaca"="alpaca", "Llama"="llama", "Llamas"="llama")[r$"36gOtro"],
		heads = r$"36gCuant"
	)
	dlong <- rbind(dlong, other[!is.na(other$animal), ])
	dlong <- dlong[!is.na(dlong$heads), ]

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
