# R script for "carob"
# license: GPL (>=3)

## NOTES
# Soil samples on a 1 km grid, 0-30 cm. Latitude and longitude are in the file.
# The first row of each data sheet is the unit line.
# Nitrate is the N-NO3 column, in ppm. Electric conductivity is dS/m, equal to mS/cm.
# Both Bray 1 and Olsen phosphorus are stored in the long table with method.
# Geographic coverage is empty. Country is Mexico from the state.
# Coordinates are reported only in whole degrees and are therefore very imprecise (geo_uncertainty = 111000 m). We are not improving them because approximate locations are not very useful for soil samples.

## ISSUES
# write_files: out of bounds: soil_silt (2, 226), soil_P (0, 330.8), soil_Na (17.013, 1689), soil_S (1.364, 7506.369), soil_EC (0.156, 45.406).

## NOT PROCESSED
# Carbonates, exchangeable cations in meq/100 g, and saturation percentages.
# Map images.


carob_script <- function(path) {

"
Fertility Maps of 'Valle de Santiago, Guanajuato'.

Soil sampling with 1x1 km grid in the agricultural area of the Valle de Santiago Municipality at at 0 to 30 cm depth.
"

notes <- "
	The first file has the irrigated fields, and the second one ('temporal') the rainfed fields.
	duplicate_of: 93 samples of rainfed fields are also in doi:10.71682/10549439, that has better coordinates.
"

	uri <- "hdl:11529/10548735"
	group <- "soil_samples"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = NA,
		related_to = "overlaps:doi_10.71682_10549439",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = NA,
		carob_date = "2026-11-24",
		carob_LLM = "Cursor Grok 4.7",
		carob_completion = 70,
		carob_effort = 0.3
	)

	one <- function(f, sheet, swap=FALSE) {
		r <- carobiner::read.excel(f, sheet=sheet, na=c(".", "NA", ""))
		u <- trimws(as.character(unlist(r[1, ])))
		if (any(u %in% c("%", "ppm", "dS/m", "meq/100g", "gr/cm3", "g/cm3", "cm/hr", "cm/h", "cm"))) r <- r[-1, ]
		num <- function(nms) {
			hit <- nms[nms %in% names(r)]
			if (!length(hit)) return(rep(NA_real_, nrow(r)))
			x <- trimws(as.character(r[[hit[1]]]))
			# One Huanimaro aluminium cell is the unreadable token 3.33%0.
			x[x == "3.33%0"] <- NA_character_
			as.numeric(x)
		}
		tex <- tolower(trimws(as.character(r$`Clase Textural`)))
		tex[is.na(tex) | tex %in% c("", "no aplica")] <- NA_character_
		tex <- gsub("areno franco", "sandy loam", tex)
		tex <- gsub("franco arcillo arenoso", "sandy clay loam", tex)
		tex <- gsub("franco arcillo limoso", "silty clay loam", tex)
		tex <- gsub("franco arcilloso", "clay loam", tex)
		tex <- gsub("franco arenoso", "sandy loam", tex)
		tex <- gsub("franco limoso", "silty loam", tex)
		tex <- gsub("arcillo arenoso", "sandy clay", tex)
		tex <- gsub("arcillo limoso", "silty clay", tex)
		tex <- gsub("arcilloso", "clay", tex)
		tex <- gsub("arcilla", "clay", tex)
		tex <- gsub("arenoso", "sandy loam", tex)
		tex <- gsub("arena", "sand", tex)
		tex <- gsub("franco", "loam", tex)
		depth <- do.call(rbind, strsplit(as.character(r$Profundidad), "-", fixed=TRUE))
		bray <- num("Fosforo Bray 1")
		olsen <- num("Fosforo Olsen")
		place <- trimws(as.character(r$Rancho))
		place[is.na(place) | place %in% c("", "NA", ".")] <- NA_character_
		ok <- !is.na(place)
		if (any(ok)) place[ok] <- carobiner::fix_name(place[ok], "title")
		lat <- num("Latitud")
		lon <- num("Longitud")
		if (swap) {
			# This sheet's Longitud column holds latitude and its Latitud column holds longitude.
			lat <- num("Longitud")
			lon <- num("Latitud")
		}
		d <- data.frame(
			country = "Mexico",
			sample_id = as.character(r$Folio),
			adm1 = carobiner::fix_name(r$Estado, "title"),
			adm2 = carobiner::fix_name(r$Municipio, "title"),
			location = place,
			latitude = lat,
			longitude = lon,
			depth_top = as.numeric(depth[, 1]),
			depth_bottom = as.numeric(depth[, 2]),
			soil_sand = num("Arena"),
			soil_clay = num("Arcilla"),
			soil_silt = num("Limo"),
			soil_texture = tex,
			soil_WHC_sat = num("Punto de Saturación"),
			soil_bd = num(c("Densidad Aparente", "DAP")),
			soil_Ksat = num("Conductividad Hidráulica"),
			soil_pH = num("pH(1:2 Agua)"),
			soil_pH_buffer = num("pH Buffer"),
			soil_SOM = num("Materia Orgánica"),
			soil_NO3 = num(c("Nitrógeno (N-NO3)", "Nitratos")),
			soil_K = num("Potasio (K)"),
			soil_Ca = num("Calcio (Ca)"),
			soil_Mg = num("Magnesio (Mg)"),
			soil_Na = num("Sodio (Na)"),
			soil_Fe = num("Hierro (Fe)"),
			soil_Zn = num("Zinc (Zn)"),
			soil_Mn = num("Manganeso (Mn)"),
			soil_Cu = num("Cobre (Cu)"),
			soil_B = num("Boro (B)"),
			soil_Al = num("Alumino (Al)"),
			soil_S = num("Azufre (S)"),
			soil_CEC = num(c("(CIC)", "CIC")),
			soil_EC = num("CE (Extracto)"),
			geo_from_source = TRUE,
			geo_uncertainty = 111000
		)
		keep <- !is.na(d$latitude) & !is.na(d$longitude)
		d <- d[keep, ]
		bray <- bray[keep]
		olsen <- olsen[keep]
		d$record_id <- seq_len(nrow(d))
		dlong <- rbind(
			data.frame(record_id = d$record_id[!is.na(bray)], soil_P = bray[!is.na(bray)], method = "Bray1"),
			data.frame(record_id = d$record_id[!is.na(olsen)], soil_P = olsen[!is.na(olsen)], method = "Olsen")
		)
		dlong <- dlong[order(dlong$record_id, dlong$method), ]
		list(d = d, long = dlong)
	}

	f <- ff[basename(ff) == "BD_Suelo_Valle de Santiago Riego.xls"]
	res <- one(f, "Suelos", swap=TRUE)
	# the same function is used for both files; the record_id of the second one continues after the first
	f <- ff[basename(ff) == "BD_Suelo_Valle de Santiago temporal.xlsx"]
	res2 <- one(f, "Matriz")
	res2$d$record_id <- res2$d$record_id + nrow(res$d)
	res2$long$record_id <- res2$long$record_id + nrow(res$d)
	d <- rbind(res$d, res2$d)
	dlong <- rbind(res$long, res2$long)
	d$is_survey <- TRUE
	d$on_farm <- TRUE

	# the rainfed samples, except three, are also in 10549439; found by the values of the soil properties
	not_there <- c("324", "329", "480")
	d$duplicate_of <- ifelse((d$record_id > nrow(res$d)) & !(d$sample_id %in% not_there), "doi_10.71682_10549439", NA)

	carobiner::write_files(path, meta, d, long=dlong, notes=notes)
}
