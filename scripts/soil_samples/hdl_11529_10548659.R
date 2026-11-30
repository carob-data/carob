# R script for "carob"
# license: GPL (>=3)

## NOTES
# Soil samples, 0-30 cm, from the agricultural area of Ayala, Morelos. The Estado column is Morelos. Rancho is empty.
# Phosphorus is Bray 1 or Olsen. Two rows have both. Olsen is soil_P on those rows and Bray is kept beside it. Carbonates are percent CaCO3, stored as g/kg.
# Nutrients are ppm. Electric conductivity is dS/m.
# Coordinates are reported only in whole degrees and are therefore very imprecise (geo_uncertainty = 111000 m). We are not improving them because approximate locations are not very useful for soil samples.
# pH is a 1:2 soil:water ratio.

## ISSUES
# Coordinates are whole degrees. Some sodium, calcium, zinc, and sulfur values are outside the vocabulary range and are kept.
# Hydraulic conductivity, milliequivalents, saturation percentages, and CIC are calculated.
# write_files: unknown variable: soil_P_bray_ (soil_P?). out of bounds: soil_Ca (1217.979, 10043.181), soil_Na (6.792, 902.964), soil_Zn (-0.002, 8.358), soil_S (1.542, 625.952). duplicate coordinates: fewer coordinates than locations.

## NEW VARIABLES
# soil_P_bray_: Bray 1 phosphorus, mg/kg, on rows that also have Olsen phosphorus.


## NOT PROCESSED
# Conductividad Hidráulica, milliequivalents, cation saturation, and CIC.
# Map images.
# Azufre-Ayala.png: image, not a data table.
# Boro-Ayala.png: image, not a data table.
# Calcio-Ayala.png: image, not a data table.
# Carbonatos-Ayala.png: image, not a data table.
# CIC-Ayala.png: image, not a data table.
# Cobre-Ayala.png: image, not a data table.
# Cond Hidraulica-Ayala.png: image, not a data table.
# Hierro-Ayala.png: image, not a data table.
# Magnesio-Ayala.png: image, not a data table.
# Manganeso-Ayala.png: image, not a data table.
# Materia Organica-Ayala.png: image, not a data table.
# Muestreo_Puntos_1km-Ayala.jpg: image, not a data table.
# Nitratos-Ayala.png: image, not a data table.
# PBray1-Ayala.png: image, not a data table.
# PBray1-POlsen-Ayala.png: image, not a data table.
# pH 12 agua-Ayala.png: image, not a data table.
# POlsen-Ayala.png: image, not a data table.
# Potasio-Ayala.png: image, not a data table.
# Punto de Saturacion-Ayala.png: image, not a data table.
# Puntos fuera municipio_Sitios_Suelo_Ayala.png: image, not a data table.
# Salinidad CE Extracto-Ayala.png: image, not a data table.
# Sodio Porc Saturacion-Ayala.png: image, not a data table.
# Zinc-Ayala.png: image, not a data table.


carob_script <- function(path) {

"
Soil sampling with 1x1 km grid in the agricultural area of the Ayala Municipality at at 0 to 30 cm depth.
"

	uri <- "hdl:11529/10548659"
	group <- "soil_samples"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		carob_contributor = NA,
		carob_date = "2026-11-24",
		carob_LLM = "Cursor Grok 4.7",
		carob_completion = 65,
		carob_effort = 0.4
	)

	f <- ff[basename(ff) == "BD_Suelo_Ayala.xlsx"]
	r <- carobiner::read.excel(f, sheet="Ayala", na=".")
	r <- r[!is.na(r$Folio), ]

	num <- function(x) {
		x <- trimws(as.character(x))
		x[grepl("^[.…]{1,}$", x)] <- NA_character_
		as.numeric(x)
	}
	tex_key <- c(
		"arcilla"="clay", "arcilloso"="clay",
		"franco arcilloso"="clay loam",
		"franco arcillo arenoso"="sandy clay loam",
		"arcillo arenoso"="sandy clay",
		"franco"="loam",
		"franco arenoso"="sandy loam",
		"franco limoso"="silt loam",
		"arcilla limosa"="silty clay",
		"franco arcillo limoso"="silty clay loam",
		"arena"="sand",
		"arena franca"="loamy sand"
	)
	tex <- trimws(as.character(r$`Clase Textural`))
	mapped <- unname(tex_key[tolower(tex)])
	miss <- is.na(mapped) & !is.na(tex)
	mapped[miss] <- tex[miss]

	depth <- strsplit(as.character(r$Profundidad), "-", fixed=TRUE)
	lat <- num(r$Latitud)
	lon <- num(r$Longitud)
	whole <- !is.na(lat) & !is.na(lon) & (lat == round(lat)) & (lon == round(lon))
	unc <- rep(NA_real_, length(lat))
	unc[whole] <- 111000

	bray <- num(r$`Fosforo Bray 1`)
	olsen <- num(r$`Fosforo Olsen`)
	p <- bray
	p[!is.na(olsen)] <- olsen[!is.na(olsen)]
	method <- ifelse(!is.na(olsen), "Olsen", "Bray 1")
	method[is.na(p)] <- NA_character_
	bray_extra <- ifelse(!is.na(olsen) & !is.na(bray), bray, NA_real_)

	d <- data.frame(
		sample_id = trimws(as.character(r$Folio)),
		country = "Mexico",
		adm1 = carobiner::fix_name(r$Estado, "title"),
		adm2 = carobiner::fix_name(r$Municipio, "title"),
		latitude = lat,
		longitude = lon,
		geo_from_source = TRUE,
		geo_uncertainty = unc,
		depth_top = as.numeric(vapply(depth, function(z) z[1], "")),
		depth_bottom = as.numeric(vapply(depth, function(z) z[2], "")),
		soil_sand = num(r$Arena),
		soil_clay = num(r$Arcilla),
		soil_silt = num(r$Limo),
		soil_texture = mapped,
		soil_SP = num(r$`Punto de Saturación`),
		soil_bd = num(r$`Densidad Aparente`),
		soil_pH = num(r$`pH(1:2 Agua)`),
		soil_pH_buffer = num(r$`pH Buffer`),
		soil_CaCO3 = num(r$Carbonatos) * 10,
		soil_SOM = num(r$`Materia Orgánica`),
		soil_NO3 = num(r$`Nitrógeno (N-NO3)`),
		soil_P = p,
		soil_P_method = method,
		soil_P_bray_ = bray_extra,
		soil_K = num(r$`Potasio (K)`),
		soil_Ca = num(r$`Calcio (Ca)`),
		soil_Mg = num(r$`Magnesio (Mg)`),
		soil_Na = num(r$`Sodio (Na)`),
		soil_Fe = num(r$`Hierro (Fe)`),
		soil_Zn = num(r$`Zinc (Zn)`),
		soil_Mn = num(r$`Manganeso (Mn)`),
		soil_Cu = num(r$`Cobre (Cu)`),
		soil_B = num(r$`Boro (B)`),
		soil_Al = num(r$`Alumino (Al)`),
		soil_S = num(r$`Azufre (S)`),
		soil_EC = num(r$`CE (Extracto)`),
		is_survey = TRUE,
		on_farm = TRUE
	)
	d$record_id <- as.integer(seq_len(nrow(d)))
	carobiner::write_files(path, meta, d)
}
