# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# crop_amount_consumed: kg of the harvest used for home consumption
# crop_amount_seed: kg of the harvest kept as seed
# crop_amount_processed: kg of the harvest that was processed
# crop_amount_lost: kg of the harvest that was discarded or had another use
# crop_income_share: % of the household income that comes from selling potato

carob_script <- function(path) {

"
Dataset for: Estudio de base de la metodología Mama&Bebe Caso: Red Latinpapa - Colombia, 2009.

El presente es un informe del estudio de base de la metodología “Mama y Bebé” (M&B) que viene implementando la Corporación PBA, en el marco del Proyecto Alianza Cambio Andino, en COOINPROPAS, del departamento de Boyacá, en el ano 2009. En este caso se ha utilizado un cuestionario semiestructurado de preguntas cerradas y estuvo dirigido a los jefes de familia de dos organizaciones de productoras de papa: Siachoque y Soracá, contándose en total 31 encuestas diligenciadas. La Selección Participativa de Variedades con la metodología Mama & Bebe ha sido aplicado en la región Andina, principalmente en Perú, con bastante éxito aportando a la liberación temprano y descentralizada de nuevas variedades rústicas de papa en zonas pobres. En el marco del Proyecto Alianza Cambio Andino se propone replicar la metodología sistemáticamente en el Perú y Colombia con un enfoque de cadenas involucrando a actores regionales claves de las cadenas de valor. El presente estudio de base de la metodología Mama y Bebe (M&B) es implementada por la Corporación PBA en el producto de papa y da cuenta del valor inicial de los principales indicadores de alcances e impactos que se promueve con la aplicación de la metodología antes citada.
"

	issues <- "
		For Siachoque most potato areas were computed from the amount of seed; these give no yield.
		The year of planting is not given. Months from January to June can be 2008 or 2009.
	"

	notes <- "
		This is the baseline survey for a mother and baby trial project; it has no trial data.
		One record for each potato variety of a household, and one for each other crop (area only). Season 2008-2009.
		Areas (m2, or fanegadas of 6400 m2) are as given by the farmer. The area in ha in the source is not used:
		it is mostly computed from the seed (e.g. 625 kg/ha for potato), also if the farmer gave another area.
		Potato areas of households 1001 to 1008 and 1010 are also computed from seed (640 or 800 m2 per 50 kg) and are not used.
		The potato area of household 2002 is 15000 m2, not 1500 m2 (1100 kg of seed).
		Varieties that share one area are one record, with the total harvest and the names of all varieties.
		Yields in the report (9.3 and 11.7 t/ha) use the area computed from seed.
		Conversions are from the authors: carga = 100 kg; bulto = 50 kg.
		For households 1003 and 1006 the kg did not agree with the number of cargas or bultos; they are corrected.
		Price is the mean of all qualities and is weighted by the quantity sold.
		The fifth crop in the source is a copy of the fourth crop and is not used.
		Planting date is only given for months from July to December (2008).
		Coordinates are of the town of the municipality. They match the municipalities of GADM 4.1.
		Livestock numbers are in the long table (hhid, animal, heads).
		NOT PROCESSED
		Origin of the seed and years growing a variety if a record has more than one variety.
		Reasons to grow a variety; problems; buyers; training; household expenses, housing and equipment.
		Age, sex and education of other household members.
	"

	uri <- "doi:10.21223/P3/WZDOUX"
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

	f <- ff[basename(ff) == "01_DataBase Mother&Baby Colombia.xlsx"]
	r <- carobiner::read.excel(f, na=c("", "NA"))

	# household member 01 is the respondent
	d1 <- data.frame(
		hhid = as.character(r$NroEnc),
		date = as.character(as.Date(r$FecApl, "%d%m%Y")),
		adm2 = c("Slachoque"="Siachoque", "Soraca"="Soraca")[r$"3Municipio"],
		location = carobiner::fix_name(r$"4Vereda", "title"),
		hh_size = r$"8NroMiembros",
		sex = c("male", "female")[r$"9Sexo_01"],
		age = r$"9Edad_01",
		occupation = c("farmer", "livestock farmer", "trader", "artisan", "housekeeping", "student", "other")[r$"9Ocupacion_01"],
		education = c("none", "primary incomplete", "primary", "secondary incomplete", "secondary", "higher incomplete", "higher")[r$"9Educacion_01"],
		crop_income_share = r$"23PorcVent"
	)
	d1$location <- carobiner::replace_values(d1$location,
		c("Tocabita", "Slachoque Arriba", "Puente Hamarca", "Puente Amaca"),
		c("Tocavita", "Siachoque Arriba", "Puente Amarca", "Puente Amarca"), must_have=FALSE)

	# crops and areas. Column 05 is a copy of 04
	d2 <- lapply(c(1:4, 6), function(i) data.frame(
		hhid = as.character(r$NroEnc),
		name = tolower(r[[paste0("10Cul01_0", i)]]),
		unit = r[[paste0("10Area01Local_0", i)]]
	))
	d2 <- do.call(rbind, d2)
	d2 <- d2[!is.na(d2$name), ]

	# area in m2 or in fanegadas; the dot is a thousands separator (13.000 m2), except in 0.5 fanegada
	fanegada <- grepl("fanegada", d2$unit)
	hectare <- grepl("hectareas", d2$unit)
	n <- sub(" .*", "", d2$unit)
	n[!fanegada] <- gsub("\\.", "", n[!fanegada])
	d2$field_size <- as.numeric(n) * ifelse(fanegada, 0.64, ifelse(hectare, 1, 0.0001))
	potato <- grepl("papa", d2$name)
	d2$field_size[potato & d2$hhid %in% c(1001:1008, 1010)] <- NA
	d2$field_size[potato & d2$hhid == "2002"] <- 1.5

	d3 <- d2[!potato, ]
	crops <- c("arveja"="pea", "avena"="oats", "cebada"="barley", "frijol"="common bean", "habas"="faba bean",
		"maiz"="maize", "quinua"="quinoa", "zanahoria"="carrot")
	d3$crop <- unname(crops[d3$name])

	# potato varieties
	d4 <- lapply(1:4, function(i) {
		v <- paste0("11", c("Variedad", "Siembra", "Origen", "CantSemKg", "CosechaKg", "VentaKg", "SemillaKg", "AutoConsKg", "ProcesaKg", "OtrosUsosKg"), "_0", i)
		x <- lapply(v, function(j) if (is.null(r[[j]])) rep(NA, nrow(r)) else r[[j]])
		names(x) <- c("variety", "month", "source", "seed", "harvest", "crop_amount_sold", "crop_amount_seed",
			"crop_amount_consumed", "crop_amount_processed", "crop_amount_lost")
		data.frame(hhid=as.character(r$NroEnc), x)
	})
	d4 <- do.call(rbind, d4)
	d4 <- d4[!is.na(d4$variety), ]
	amounts <- c("harvest", "crop_amount_sold", "crop_amount_seed", "crop_amount_consumed", "crop_amount_processed", "crop_amount_lost")
	d4[amounts] <- lapply(d4[amounts], as.numeric)
	# 70 cargas is 7000 kg, not 3500
	i <- d4$hhid == "1003"
	d4[i, amounts] <- d4[i, amounts] * 2
	# 150 bultos is 7500 kg, not 15000
	i <- d4$hhid == "1006" & d4$variety %in% c("Pastuza", "Tocarreña")
	d4[i, amounts] <- d4[i, amounts] / 2

	# prices by quality (0, 1, small, other)
	d5 <- lapply(c("0", "1", "P", "R"), function(q) {
		x <- lapply(1:4, function(i) {
			v <- c(paste0("12Variedades_0", i), paste0("12Cantidad", q, "Kg_0", i), paste0("12Precio", q, "Kg_0", i))
			if (!all(v %in% names(r))) return(NULL)
			data.frame(hhid=as.character(r$NroEnc), variety=r[[v[1]]], kg=as.numeric(r[[v[2]]]), price=as.numeric(r[[v[3]]]))
		})
		do.call(rbind, x)
	})
	d5 <- do.call(rbind, d5)
	d5 <- d5[which(d5$kg > 0 & d5$price > 0 & !is.na(d5$variety)), ]

	# use one spelling
	from <- c("Pastuza", "Pastuza suprema", "Pastusa suprema", "Suprema", "Ica unica", "Unica")
	to <- c("Pastusa", "Pastusa Suprema", "Pastusa Suprema", "Pastusa Suprema", "ICA Unica", "ICA Unica")
	d4$variety <- carobiner::replace_values(d4$variety, from, to, must_have=FALSE)
	d5$variety <- carobiner::replace_values(d5$variety, from, to, must_have=FALSE)

	d5$value <- d5$kg * d5$price
	d5 <- aggregate(d5[c("kg", "value")], d5[c("hhid", "variety")], sum)
	d4 <- merge(d4, d5, by=c("hhid", "variety"), all.x=TRUE)

	# a variety can be there twice (two planting dates)
	d4[duplicated(d4[c("hhid", "variety")]), c("kg", "value")] <- NA

	# the potato area of a variety: Criolla, R-12 and Pastusa can have their own area. The others are in "papa"
	pot <- d2[potato, ]
	pot$area <- c("papa criolla"="Criolla", "papa r-12"="R-12", "papa pastusa"="Pastusa", "papa pastuza"="Pastusa")[pot$name]
	pot$area[is.na(pot$area)] <- "all"
	d4$area <- ifelse(paste(d4$hhid, d4$variety) %in% paste(pot$hhid, pot$area), d4$variety, "all")
	# not in the table with the areas; "papa" is the variety Sabanera
	d4$area[d4$hhid == "2006" & d4$variety == "Criolla"] <- "none"
	d4 <- merge(d4, pot[c("hhid", "area", "field_size")], by=c("hhid", "area"), all.x=TRUE)

	# combine varieties that share a known area
	d4$id <- ifelse(is.na(d4$field_size), paste(d4$hhid, 1:nrow(d4)), paste(d4$hhid, d4$area))
	d4 <- lapply(split(d4, d4$id), function(x) {
		out <- x[1, c("hhid", "field_size", "month", "source")]
		out$variety <- paste(unique(x$variety), collapse=";")
		if (length(unique(x$month)) > 1) out$month <- NA
		if (length(unique(x$source)) > 1) out$source <- NA
		s <- x[c("seed", amounts, "kg", "value")]
		# the sum is NA if there are no values
		data.frame(out, lapply(s, function(i) if (all(is.na(i))) NA else sum(i, na.rm=TRUE)))
	})
	d4 <- do.call(rbind, d4)

	d4$crop <- "potato"
	d4$yield <- d4$harvest / d4$field_size
	d4$seed_rate <- d4$seed / d4$field_size
	d4$crop_price <- round(d4$value / d4$kg)
	d4$currency <- ifelse(is.na(d4$crop_price), NA, "COP")
	d4$seed_source <- c("farmer-saved", "purchased", "exchanged")[d4$source]
	d4$planting_date <- c("Julio"="2008-07", "Agosto"="2008-08", "Octubre"="2008-10", "Noviembre"="2008-11", "Diciembre"="2008-12")[d4$month]
	d4$yield_part <- "tubers"
	d4$yield_isfresh <- TRUE

	d <- carobiner::bindr(d4, d3)
	d[c("name", "unit", "month", "source", "seed", "harvest", "kg", "value")] <- NULL
	d <- merge(d1, d, by="hhid")
	d$yield_moisture <- NA_real_

	geo <- data.frame(
		adm2 = c("Siachoque", "Soraca"),
		latitude = c(5.5119, 5.5019),
		longitude = c(-73.2442, -73.3328),
		# largest distance to the boundary of the municipality
		geo_uncertainty = c(15000, 6700)
	)
	d <- merge(d, geo, by="adm2", all.x=TRUE)
	d$geo_from_source <- FALSE
	d$geo_source <- "LLM memory"
	d$country <- "Colombia"
	d$adm1 <- "Boyaca"

	# one survey
	d$trial_id <- "1"
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	# livestock
	animals <- c("a"="poultry", "b"="sheep", "c"="pig", "d"="horse", "e"="cattle", "f"="rabbit")
	dlong <- lapply(names(animals), function(i) data.frame(
		hhid = as.character(r$NroEnc),
		animal = animals[[i]],
		heads = r[[paste0("35", i, "Cuant")]]
	))
	dlong <- do.call(rbind, dlong)
	dlong <- dlong[!is.na(dlong$heads), ]

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
