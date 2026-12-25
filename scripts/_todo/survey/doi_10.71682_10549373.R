# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# tool_type: type of tools used for the crop (manual, animal traction, motorized)
# hand_tools: hand tools used for the crop
# harvest_implement: machines and implements used for harvesting
# postharvest_implement: machines and implements used after harvest
# equipment_tenure: ownership of the machinery used (own, rented)
# tractor_access: does the farmer have access to a tractor?

## NEW VALUES
# planting_implement: manual planter, mechanical planter
# biocide_implement: motorized backpack sprayer

carob_script <- function(path) {

"
Agricultural mechanization in Honduras: characterization, challenges, and opportunities for maize, beans, and coffee production systems.

CIMMYT and Universidad Zamorano carried out a study across five departments of Honduras (Lempira, Copán, Intibucá, Olancho, and El Paraíso) to characterize farmers’ use of tools and machinery in maize, bean, and coffee systems, and to identify key challenges and opportunities for mechanization. In total, 112 structured surveys of farmers were conducted.
"

issues <- "
	A machine can be listed for a crop for which it is not commonly used (e.g. a manual planter for 11 coffee farms). These were kept as reported.
"

notes <- "
	Survey of 112 farmers in five departments of Honduras between July 2023 and January 2024, with one record per farmer and crop (maize, common bean or coffee). The dates of the interviews are not in the data.
	The data have no yields, varieties or inputs. They have the crop area, topography, and the tools and machines used for each crop.
	Five areas of \"<0.0629\" ha (four of maize and one of beans) are NA.
	The tractor implements are those that a farmer has access to, not those used for a crop. They are not in land_prep_implement.
	The coordinates are the centroids of the municipalities.
	NOT PROCESSED: stages of the crop cycle in which tools are used, and stages with priority for mechanization.
	NOT PROCESSED: type of tractor, tractor implements, reasons for not having access to a tractor, and perceived advantages, limitations and problems of mechanization.
"

	uri <- "doi:10.71682/10549373"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT; Zamorano",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_completion = 70
	)

	f1 <- ff[basename(ff) == "Caracterizacion_de_la_mecanizacion_en_Honduras_database_revJPE.xlsx"]

	# r1: one farmer per row, with a set of columns for each crop
	r1 <- carobiner::read.excel(f1, sheet="Mecanizacion_Honduras_data", col_types="text")

	# the columns of the three crops have the same names, apart from the suffix
	crops <- c(maiz="maize", frijol="common bean", cafe="coffee")
	d <- lapply(names(crops), \(s) {
		data.frame(
			hhid = r1$ID,
			adm1 = r1$Departamento,
			adm2 = r1$Municipio,
			location = carobiner::fix_name(r1$Comunidad, "title"),
			crop = crops[[s]],
			planted = r1[[paste0("Siembra_", s)]],
			field_size = r1[[paste0("Superficie_", s)]],
			landscape_position = r1[[paste0("Topografia_", s)]],
			tool_type = r1[[paste0("Tipo_herramientas_", s)]],
			hand_tools = r1[[paste0("Herramientas_manuales_", s)]],
			machines = r1[[paste0("Maquinas_utilizadas_", s)]],
			harvest_implement = r1[[paste0("Maquinaria_cosecha_", s)]],
			postharvest_implement = r1[[paste0("Maquinaria_poscosecha_", s)]],
			equipment_tenure = r1$Propiedad_maquinaria,
			tractor_access = r1$Acesso_tractor == "Si"
		)
	})
	d <- do.call(rbind, d)
	d <- d[d$planted == "Si", ]
	d$planted <- NULL

	d$field_size[d$field_size == "<0.0629"] <- NA
	d$field_size <- as.numeric(d$field_size)
	d$landscape_position <- unname(c(Plano="plain", Laderas="hillside", Mixto="mixed")[d$landscape_position])
	d$equipment_tenure <- unname(c(Propia="own", Rentada="rented", Ambas="own;rented")[d$equipment_tenure])
	d$tool_type <- unname(c(
		"Manuales" = "manual",
		"Motorizadas" = "motorized",
		"Combinacion de todas" = "manual;animal traction;motorized",
		"Manuales y Motorizadas" = "manual;motorized",
		"Manuales y Tiro Animal" = "manual;animal traction",
		"Tiro Animal y Motorizadas" = "animal traction;motorized"
	)[d$tool_type])

	# translate the lists of tools; names that are not in the list are dropped
	translate <- function(x, tab) {
		x <- lapply(strsplit(x, " *, *"), \(i) unname(tab[trimws(i)]))
		x <- sapply(x, \(i) paste(unique(stats::na.omit(i)), collapse=";"))
		ifelse(x == "", NA, x)
	}
	d$planting_implement <- translate(d$machines, c("Sembradora manual"="manual planter", "Sembradora mecanica"="mechanical planter"))
	d$biocide_implement <- translate(d$machines, c("Mochila aspersora manual"="backpack sprayer", "Mochila aspersora motorizada"="motorized backpack sprayer", "Aspersora de aguilon"="boom sprayer"))
	d$fertilizer_implement <- translate(d$machines, c("Fertilizadora"="fertilizer spreader"))
	d$machines <- NULL
	d$hand_tools <- translate(d$hand_tools, c(Machete="machete", Azadon="hoe", Puntas="spike", Piocha="pickaxe", Pala="shovel", Cavador="digger", Surqueadora="furrower", Otras="other"))
	d$harvest_implement <- translate(d$harvest_implement, c("Cortadora manual"="manual cutter", "Cortadora mecánica"="mechanical cutter", "Cosechadora"="harvester", "Picadora"="chopper", "Otras"="other"))
	d$postharvest_implement <- translate(d$postharvest_implement, c("Aporreadora manual"="manual thresher", "Desgranadora"="sheller", "Desmucilaginadora"="demucilager", "Despulpadora"="depulper", "Endardadora"="baler", "Maquina de secado"="mechanical dryer", "Secadora solar"="solar dryer", "Zarandas"="sieve", "Otras"="other"))

	d$trial_id <- paste(d$hhid, d$crop)
	d$country <- "Honduras"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$geo_from_source <- FALSE
	d$date <- "2023"
	d$survey_year <- 2023L

	# GADM 4.1 municipality centroids
	geo <- data.frame(
		adm1 = c("El Paraíso", "El Paraíso", "Copán", "Lempira", "Lempira", "Olancho", "Intibucá", "El Paraíso", "El Paraíso", "El Paraíso", "El Paraíso"),
		adm2 = c("Alauca", "Danlí", "Corquín", "Erandique", "San Andrés", "Gualaco", "Intibucá", "Jacaleapa", "Potrerillos", "El Paraíso", "Teupasenti"),
		longitude = c(-86.714, -86.408, -88.841, -88.469, -88.608, -86.127, -88.180, -86.694, -86.767, -86.509, -86.694),
		latitude = c(13.845, 14.053, 14.537, 14.232, 14.223, 15.219, 14.439, 14.052, 14.048, 13.846, 14.271),
		geo_uncertainty = c(15843, 42404, 13108, 15591, 12017, 45691, 29331, 12195, 9132, 20819, 25580),
		geo_source = "GADM 4.1, adm2"
	)
	d <- merge(d, geo, by=c("adm1", "adm2"), all.x=TRUE)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
