# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# cooperative_member: logical, is the respondent a member of a farmer association?
# crop_amount_consumed: kg of the harvest used for home consumption
# crop_amount_seed: kg of the harvest kept as seed
# crop_amount_processed: kg of the harvest that was processed
# crop_amount_lost: kg of the harvest that was lost
# crop_income_share: % of the household income that comes from selling faba bean
# project_participant: logical, is the household in the target group of the project (TRUE) or in the control group (FALSE)?

## NEW VALUES
# crop: ulluco (Andean tuber crop)

carob_script <- function(path) {

"
Dataset for: Desarrollo Organizacional para la Innovación” (DOI): Caso HABA - PERU, 2008.

El presente es un informe del estudio de base de la metodología “Desarrollo Organizacional para la Innovación” (DOI) que viene implementando el Instituto Nacional de Innovación Agrícola (INIA) del Cusco, en el marco del Proyecto Alianza Cambio Andino, en las Asociación de productores de haba en seco del Cusco: APHAC y CUSCA Purispa. En el marco de este proceso se implementará la metodología participativa DOI, que busca Promover la organización de pequeños productores para procesos de innovación rural participativa, promover el desarrollo de liderazgos participativos, colectivos y autogestionarios que contribuyan a fortalecer las capacidades administrativas y de gestión de las organizaciones comunitarias de los pequeños productores. Convertir los grupos de pequeños productores en asociaciones formales, y consolidarlas con proyección empresarial. Para la realización del estudio se ha aplicado técnicas e instrumentos cuantitativos y cualitativos. En el primer caso se ha utilizado un cuestionario semiestructurado de preguntas cerradas y estuvo dirigido a los jefes de familia de dos grupos de estudio: factual quienes aplicarán la metodología DOI y contrafactual quienes no aplicarán la metodología. El instrumento utilizado ha sido un cuestionario generalmente de preguntas cerradas, dirigido a productores (agricultores), de aproximadamente 76 preguntas. Se han aplicado un total de 93 cuestionarios, de los cuales 65 corresponde al grupo factual (las dos asociaciones de cusco) y 28 al grupo contrafactual (asociación wankarumi de cusco). La duración de la aplicación de cada cuestionario fue entre 30 a 60 minutos aproximadamente.
"

	issues <- "
		The faba bean harvest of household 1013 (5455 kg/ha) is very high but is kept.
		Households 1002, 1016 and 1020 have very high green faba bean yields (7.6 to 18.8 t/ha).
	"

	notes <- "
		One record for each crop of a household. Harvest is only known for faba bean (dry grain or green pods).
		Harvest is of 2007 (the 'campaña grande'), asked in September and October 2008.
		Yields and total production of dry faba bean by association are the same as in the report (tables 41 to 43).
		Variable cost is the approximate cost of producing faba bean, divided by the area with (dry and green) faba bean.
		The respondent is the first household member, except for household 1003 (second member).
		The amount sold is from question 10, or from question 12 (sales) if it is not given there.
		Community 'Patanchaca' without a district is the community Patacancha in Huancarani.
		Coordinates are the centroid of the district from GADM 4.1.
		Livestock numbers are in the long table (hhid, animal, heads).
		MISSING
		Varieties, planting dates, inputs, and the harvest of crops other than faba bean.
		NOT PROCESSED
		Problems in production, harvest and storage; perceived changes in production and seed quality.
		Questions on the farmer associations, participation, leadership and trust; household expenses, housing and equipment.
		Age, sex and education of other household members.
	"

	uri <- "doi:10.21223/P3/KS9HXW"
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

	f <- ff[basename(ff) == "01_DataBase Caso DOI (Haba) Cusco.xlsx"]
	r <- carobiner::read.excel(f, na=c("", "NA"))
	# the household number is in the first and in the last column
	names(r)[1] <- "hhid"

	# the second member of household 1003 was interviewed
	i <- r$hhid == "1003"
	r[i, c("9Sexo_01", "9Edad_01", "9Ocupacion_01", "9Educacion_01")] <- r[i, c("9Sexo_02", "9Edad_02", "9Ocupacion_02", "9Educacion_02")]

	d1 <- data.frame(
		hhid = as.character(r$hhid),
		date = as.character(as.Date(r$FecApl, "%d%m%Y")),
		adm2 = r$"3Provinvia",
		adm3 = r$"4Distrito",
		location = r$"5Comunidad",
		hh_size = as.numeric(r$"8NroMiembros"),
		sex = c("male", "female")[as.numeric(r$"9Sexo_01")],
		age = as.numeric(r$"9Edad_01"),
		occupation = c("farmer", "livestock farmer", "trader", "artisan", "housekeeping", "student", "other")[as.numeric(r$"9Ocupacion_01")],
		education = c("none", "primary incomplete", "primary", "secondary incomplete", "secondary", "higher incomplete", "higher")[as.numeric(r$"9Educacion_01")],
		cooperative_member = r$"20Pertenece" == 1,
		crop_income_share = as.numeric(r$"63PorcVent"),
		# members of APHAC and Cusca Purispa Llankasun are the target group; members of Wankarumi are the control group
		project_participant = !grepl("Wankarumi", r$"21Nomb1"),
		tenure = c("own", "rented", "family")[as.numeric(r$"11Tenencia")],
		cost = as.numeric(r$"17Costo"),
		price_dry = as.numeric(r$"12HSPrecio"),
		price_green = as.numeric(r$"12HVPrecio"),
		sold_dry = as.numeric(r$"12HSCant"),
		sold_green = as.numeric(r$"12HVCant")
	)
	i <- d1$location == "Patanchaca"
	d1$location[i] <- "Patacancha"
	d1$adm3[i] <- "Huancarani"
	d1$adm3 <- carobiner::replace_values(d1$adm3, c("Cay cay", "Pampa marca"), c("Caicay", "Pampamarca"))

	# up to six crops
	d2 <- lapply(1:6, function(i) {
		x <- r[paste0("10", c("Prod", "Area", "Riego", "CantCosec", "Cons", "Venta", "Semilla", "Proces", "Perdidas"), "_0", i)]
		names(x) <- c("name", "field_size", "irrigated", "harvest", "crop_amount_consumed", "crop_amount_sold",
			"crop_amount_seed", "crop_amount_processed", "crop_amount_lost")
		x[-1] <- lapply(x[-1], as.numeric)
		data.frame(hhid=as.character(r$hhid), x)
	})
	d2 <- do.call(rbind, d2)
	d2 <- d2[!is.na(d2$name), ]
	d2$irrigated <- d2$irrigated == 1
	d2$name <- tolower(d2$name)

	crops <- c("alfalfa"="lucerne", "arveja"="pea", "avena"="oats", "cebada"="barley", "haba seco"="faba bean",
		"haba verde"="faba bean", "hortalizas"="vegetable", "hortilizas"="vegetable", "maiz"="maize", "olluco"="ulluco",
		"papa"="potato", "quinua"="quinoa", "repollo"="cabbage", "tarwi"="tarwi", "trigo"="wheat")
	d2$crop <- unname(crops[d2$name])

	d <- merge(d1, d2, by="hhid")
	dry <- d$name == "haba seco"
	green <- d$name == "haba verde"
	faba <- dry | green

	d$yield <- d$harvest / d$field_size
	d$yield_part <- ifelse(dry, "grain", ifelse(green, "pod", NA))
	d$yield_isfresh <- ifelse(faba, TRUE, NA)
	d$yield_moisture <- NA_real_
	d$harvest_date <- "2007"
	# tenure is asked for the land with faba bean
	d$land_tenure <- ifelse(faba, d$tenure, NA)
	d$crop_price <- ifelse(dry, d$price_dry, ifelse(green, d$price_green, NA))
	sold <- ifelse(dry, d$sold_dry, ifelse(green, d$sold_green, NA))
	d$crop_amount_sold <- ifelse(is.na(d$crop_amount_sold), sold, d$crop_amount_sold)

	area <- aggregate(field_size ~ hhid, data=d[faba, ], FUN=sum)
	names(area)[2] <- "faba_area"
	d <- merge(d, area, by="hhid", all.x=TRUE)
	d$variable_cost <- ifelse(d$crop == "faba bean", round(d$cost / d$faba_area), NA)
	d$currency <- ifelse(d$crop == "faba bean", "PEN", NA)
	d[c("name", "harvest", "tenure", "cost", "price_dry", "price_green", "sold_dry", "sold_green", "faba_area")] <- NULL

	# centroids of the districts from GADM 4.1; uncertainty is the largest distance to the boundary
	geo <- data.frame(
		adm3 = c("Caicay", "Huancarani", "Combapata", "Marangani", "San Pedro", "Sicuani", "Tinta", "Pampamarca"),
		latitude = c(-13.5486, -13.5127, -14.0875, -14.3752, -14.1706, -14.2539, -14.1681, -14.1442),
		longitude = c(-71.6780, -71.6303, -71.3556, -71.1141, -71.3417, -71.0948, -71.4028, -71.4522),
		geo_uncertainty = c(11600, 11000, 15800, 20700, 7700, 27500, 8200, 5200)
	)
	d <- merge(d, geo, by="adm3", all.x=TRUE)
	d$geo_from_source <- FALSE
	d$geo_source <- "GADM 4.1"

	d$country <- "Peru"
	d$adm1 <- "Cusco"
	# one survey
	d$trial_id <- "1"
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	# livestock
	animals <- c("a"="poultry", "b"="guinea pig", "c"="sheep", "d"="pig", "e"="horse", "f"="cattle")
	dlong <- lapply(names(animals), function(i) data.frame(
		hhid = as.character(r$hhid),
		animal = animals[[i]],
		heads = as.numeric(r[[paste0("76", i, "Cuant")]])
	))
	dlong <- do.call(rbind, dlong)
	dlong <- dlong[!is.na(dlong$heads), ]

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
