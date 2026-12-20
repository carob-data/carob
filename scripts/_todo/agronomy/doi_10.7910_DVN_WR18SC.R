# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# tillage_treatment: compaction depth or harrow-pass intensity treatment applied in Matazul trials
# soil_porosity: total soil porosity in long table (%)
# soil_macroporosity: soil macroporosity in long table (%)


carob_script <- function(path) {

"Long-term field experiments carried out in savannas and hillsides agroecosystems by Soil Physics (PE-2: Soils project of CIAT)

The soil physics (PE-2: Soils project of CIAT) had several field experiments in both tropical savannas and hillsides agroecosystems.
To organize the data, three big blocks were established: one block for hillsides agroecosystem and two blocks (Culticore and Plains (Altillanura)) for savannas agroecosystem. For hillsides agroecosystem, data from 1995 to 2000 were organized systematically. For savannas, data from 1993 to 1999 were completed."

	notes <- "
	CIAT Soil Physics (PE-2) compaction and harrow-intensity trials (rice and Pasto llanero pasture) at Finca Matazul, Meta, Colombia (60 plot rows).
	REND_TOT mapped as kg/ha (HUME = grain moisture %); Pasto llanero mapped to pasture (likely Urochloa humidicola) with NA yield kept.
	Plot-matched multi-depth soil chemistry, bulk density/moisture, and texture stored in long; Carimagua daily weather stored in wth.
	Georeferenced Finca Matazul (4.150, -72.650) and Carimagua weather station (4.57, -71.33) via gazetteer (geo_from_source = FALSE).
	Missing: Planting dates and fertilizer rates not reported for Matazul yield plots (07.FIS_FECHAS dates belong to Culticore; Pronata lime treatments lack yield rows).
	Not processed: 01.DICTONARY.xls and 02-03/06-07 catalog/lookup tables; non-Matazul sites lacking yield rows in 36.FIS_RENDIMIE.csv.
	Not processed: 09-21, 23-28, 30-35, 37-44: specialized soil physics and non-Matazul biomass/phenology tables not matched to 36.FIS_RENDIMIE.csv.
"

	uri <- "doi:10.7910/DVN/WR18SC"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		data_organization = "CIAT",
		publication = NA,
		project = "CIAT PE-2 Soils",
		design = NA,
		data_type = "experiment",
		treatment_vars = "tillage_treatment",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 45,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "36.FIS_RENDIMIE.csv"]
	f2 <- ff[basename(ff) == "04.FIS_SITIOS.csv"]
	r <- read.csv(f1)
	r1 <- read.csv(f2)

	parse_dmy <- function(x) {
		x <- trimws(as.character(x))
		out <- rep(NA_character_, length(x))
		ok <- grepl("^[0-9]{2}-[A-Za-z]{3}-[0-9]{2}$", x)
		if (any(ok)) {
			parts <- strsplit(toupper(x[ok]), "-")
			mon <- c(JAN="01", FEB="02", MAR="03", APR="04", MAY="05", JUN="06",
				JUL="07", AUG="08", SEP="09", OCT="10", NOV="11", DEC="12")
			yr <- vapply(parts, function(p) p[3], "")
			yr <- ifelse(as.integer(yr) >= 50, paste0("19", yr), paste0("20", yr))
			out[ok] <- paste0(yr, "-", mon[vapply(parts, function(p) p[2], "")], "-", vapply(parts, function(p) p[1], ""))
		}
		out
	}

	i <- match(r$SITIO, r1$SITIO)
	crop <- ifelse(r$CULT == "Arroz", "rice",
		ifelse(r$CULT == "Pasto llanero", "pasture", tolower(r$CULT)))
	trt_en <- gsub("de compactacion", "compaction", r$TRAT)
	trt_en <- gsub("pases de rastra", "harrow passes", trt_en)

	d <- data.frame(
		record_id = seq_len(nrow(r)),
		country = r1$PAIS[i],
		adm1 = carobiner::fix_name(r1$DEPARTAMENTO[i], "title"),
		adm2 = carobiner::fix_name(r1$CIUDAD[i], "title"),
		location = r1$UBICACION[i],
		site = r$SITIO,
		trial_id = paste(r$SITIO, r$ENSAYO),
		treatment = trt_en,
		tillage_treatment = trt_en,
		crop = crop,
		rep = as.integer(r$REPI),
		yield = as.numeric(r$REND_TOT),
		yield_part = ifelse(crop == "rice", "grain", "aboveground biomass"),
		yield_moisture = as.numeric(r$HUME),
		harvest_date = parse_dmy(r$FECH_EVA)
	)

	d$latitude <- 4.1500
	d$longitude <- -72.6500
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 5000
	d$geo_source <- "gazetteer"
	d$on_farm <- TRUE
	d$is_survey <- FALSE

	# Link plot-matched Matazul multi-depth soil measurements into long
	dkey <- paste(r$SITIO, r$ENSAYO, r$TRAT, r$CULT, r$REPI, sep="|")
	parse_prof <- function(x) {
		p <- strsplit(trimws(as.character(x)), "-")
		data.frame(
			depth_top = vapply(p, function(z) if (length(z) >= 2) as.numeric(z[1]) else NA_real_, 0),
			depth_bottom = vapply(p, function(z) if (length(z) >= 2) as.numeric(z[2]) else NA_real_, 0)
		)
	}

	r_sue <- read.csv(ff[basename(ff) == "29.FIS_ANAL_SUE.csv"])
	k_sue <- paste(r_sue$SITIO, r_sue$ENSAYO, r_sue$TRAT, r_sue$CULT, r_sue$REPI, sep="|")
	m_sue <- match(k_sue, dkey)
	r_sue <- r_sue[!is.na(m_sue), ]
	dp_sue <- parse_prof(r_sue$PROF)
	l_sue <- data.frame(
		record_id = d$record_id[m_sue[!is.na(m_sue)]],
		date = parse_dmy(r_sue$FECH_MUE),
		depth_top = dp_sue$depth_top,
		depth_bottom = dp_sue$depth_bottom,
		soil_P = as.numeric(r_sue$PBRAY),
		soil_P_method = ifelse(!is.na(r_sue$PBRAY), "Bray", NA_character_),
		soil_pH = as.numeric(r_sue$PH),
		soil_Al_exch = as.numeric(r_sue$AL),
		soil_Ca_exch = as.numeric(r_sue$CA),
		soil_Mg_exch = as.numeric(r_sue$MG),
		soil_K_exch = as.numeric(r_sue$K),
		soil_B = as.numeric(r_sue$B),
		soil_Zn = as.numeric(r_sue$ZN),
		soil_Mn = as.numeric(r_sue$MN),
		soil_Cu = as.numeric(r_sue$CU),
		soil_Fe = as.numeric(r_sue$FE),
		soil_SOM = as.numeric(r_sue$MO)
	)

	r_den <- read.csv(ff[basename(ff) == "22.FIS_DENS_APA.csv"])
	k_den <- paste(r_den$SITIO, r_den$ENSAYO, r_den$TRAT, r_den$CULT, r_den$REPI, sep="|")
	m_den <- match(k_den, dkey)
	r_den <- r_den[!is.na(m_den), ]
	dp_den <- parse_prof(r_den$PROF)
	l_den <- data.frame(
		record_id = d$record_id[m_den[!is.na(m_den)]],
		date = parse_dmy(r_den$FECH_MUE),
		depth_top = dp_den$depth_top,
		depth_bottom = dp_den$depth_bottom,
		soil_bd = as.numeric(r_den$DENS_APA),
		soil_GWC = as.numeric(r_den$HUME_G),
		soil_VWC = as.numeric(r_den$HUME_V) / 100,
		soil_porosity = as.numeric(r_den$PORO_TOT),
		soil_macroporosity = as.numeric(r_den$MACRO)
	)

	r_tex <- read.csv(ff[basename(ff) == "08.FIS_TEXTURA.csv"])
	k_tex <- paste(r_tex$SITIO, r_tex$ENSAYO, r_tex$TRAT, r_tex$CULT, r_tex$REPI, sep="|")
	m_tex <- match(k_tex, dkey)
	r_tex <- r_tex[!is.na(m_tex), ]
	dp_tex <- parse_prof(r_tex$PROF)
	l_tex <- data.frame(
		record_id = d$record_id[m_tex[!is.na(m_tex)]],
		date = parse_dmy(r_tex$FECH_MUE),
		depth_top = dp_tex$depth_top,
		depth_bottom = dp_tex$depth_bottom,
		soil_sand = as.numeric(r_tex$ARENA),
		soil_silt = as.numeric(r_tex$LIMO),
		soil_clay = as.numeric(r_tex$ARCILLA)
	)

	dlong <- carobiner::bindr(l_sue, l_den, l_tex)

	# Daily weather at Estacion Experimental Carimagua (Introduccion II, Puerto Gaitan, Meta)
	r_wth <- read.csv(ff[basename(ff) == "05.FIS_CLIMA.csv"])
	wth <- data.frame(
		country = "Colombia",
		adm1 = "Meta",
		adm2 = "Puerto Gaitan",
		location = "Estacion Experimental Carimagua",
		site = r_wth$SITIO,
		longitude = -71.33,
		latitude = 4.57,
		geo_from_source = FALSE,
		geo_uncertainty = 5000,
		geo_source = "gazetteer",
		date = parse_dmy(r_wth$FECH_MUE),
		# MJ/m2/d -> kJ/m2/d
		srad = as.numeric(r_wth$RADI_SOL) * 1000,
		tmax = as.numeric(r_wth$TEMP_MAX),
		tmin = as.numeric(r_wth$TEMP_MIN),
		prec = as.numeric(r_wth$PRECIPITACION)
	)
	wth <- wth[!is.na(wth$date), ]

	carobiner::write_files(path, meta, d, long=dlong, wth=wth, notes=notes)
}
