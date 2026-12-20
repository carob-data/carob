# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# tool_type: class of tools used for the crop (manual, motorized, animal traction, or combinations); checked implement, traction, planting_method.

carob_script <- function(path) {

"
Agricultural mechanization in Honduras: characterization, challenges, and opportunities for maize, beans, and coffee production systems.

CIMMYT and Universidad Zamorano carried out a study across five departments of Honduras (Lempira, Copán, Intibucá, Olancho, and El Paraíso) to characterize farmers’ use of tools and machinery in maize, bean, and coffee systems, and to identify key challenges and opportunities for mechanization. In total, 112 structured surveys of farmers were conducted.
"

	issues <- "
	No yield data in the mechanization survey.
	Four maize area values recorded as \"<0.0629\" ha were set to missing.
	data_organization term Zamorano is not in terminag organization values.
	"

	notes <- "
	Mechanization survey of 112 farmers in Honduras, 2023 (CIMMYT and Universidad Zamorano).
	One row per crop the farmer reported planting (maize, common bean, coffee).
	Superficie_* is crop area in hectares per the legend.
	Topography mapped to landscape_position (plain / hillside / mixed).
	GADM 4.1 municipality centroids used for coordinates (department+municipality match).
	Not processed: Named hand tools, machines, harvest and postharvest equipment lists.
	Not processed: Tractor access, tractor type/implements, machinery ownership, and perceived constraints.
	Not processed: Crop-cycle stages when tools are used and priority stages for mechanization.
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
		response_vars = "field_size",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 45,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "Caracterizacion_de_la_mecanizacion_en_Honduras_database_revJPE.xlsx"]

	# r1: farmer mechanization survey (one household per row)
	r1 <- carobiner::read.excel(f1, sheet="Mecanizacion_Honduras_data", col_types="text")

	topo <- c(Plano = "plain", Laderas = "hillside", Mixto = "mixed")
	tool_map <- c(
		"Manuales" = "manual",
		"Motorizadas" = "motorized",
		"Tiro Animal" = "animal traction",
		"Combinacion de todas" = "manual; motorized; animal traction",
		"Manuales y Motorizadas" = "manual; motorized",
		"Manuales y Tiro Animal" = "manual; animal traction",
		"Tiro Animal y Motorizadas" = "animal traction; motorized"
	)

	# One crop block from planting flag, area, topography, and tool columns
	one <- function(crop, flag, area, top, tool) {
		keep <- tolower(trimws(as.character(r1[[flag]]))) == "si"
		ar <- trimws(as.character(r1[[area]]))
		ar[!nzchar(ar) | ar %in% c("NA", "N/A", "No", "no", "-")] <- NA_character_
		ar[ar == "<0.0629"] <- NA_character_	# less than 0.0629 ha; set missing
		tp <- unname(topo[trimws(as.character(r1[[top]]))])
		tl <- unname(tool_map[trimws(as.character(r1[[tool]]))])
		data.frame(
			hhid = trimws(as.character(r1$ID)),
			adm1 = carobiner::fix_name(trimws(as.character(r1$Departamento)), "title"),
			adm2 = carobiner::fix_name(trimws(as.character(r1$Municipio)), "title"),
			location = carobiner::fix_name(trimws(as.character(r1$Comunidad)), "title"),
			crop = crop,
			field_size = as.numeric(ar),
			landscape_position = tp,
			tool_type = tl,
			keep = keep
		)
	}

	d <- rbind(
		one("maize", "Siembra_maiz", "Superficie_maiz", "Topografia_maiz", "Tipo_herramientas_maiz"),
		one("common bean", "Siembra_frijol", "Superficie_frijol", "Topografia_frijol", "Tipo_herramientas_frijol"),
		one("coffee", "Siembra_cafe", "Superficie_cafe", "Topografia_cafe", "Tipo_herramientas_cafe")
	)
	d <- d[d$keep, ]
	d$keep <- NULL
	d$trial_id <- paste(d$hhid, d$crop)
	d$country <- "Honduras"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$geo_from_source <- FALSE
	d$date <- "2023"
	d$survey_year <- 2023L

	# GADM 4.1 municipality centroids matched by department + municipality
	# hard-coded offline (no live geocode)
	geo <- data.frame(
		adm1 = c("El Paraíso", "El Paraíso", "Copán", "Lempira", "Lempira", "Olancho", "Intibucá", "El Paraíso", "El Paraíso", "El Paraíso", "El Paraíso"),
		adm2 = c("Alauca", "Danlí", "Corquín", "Erandique", "San Andrés", "Gualaco", "Intibucá", "Jacaleapa", "Potrerillos", "El Paraíso", "Teupasenti"),
		longitude = c(-86.714, -86.408, -88.841, -88.469, -88.608, -86.127, -88.180, -86.694, -86.767, -86.509, -86.694),
		latitude = c(13.845, 14.053, 14.537, 14.232, 14.223, 15.219, 14.439, 14.052, 14.048, 13.846, 14.271),
		geo_uncertainty = c(15843, 42404, 13108, 15591, 12017, 45691, 29331, 12195, 9132, 20819, 25580),
		geo_source = "GADM 4.1, adm2"
	)
	d <- merge(d, geo, by=c("adm1", "adm2"), all.x=TRUE, sort=FALSE)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
