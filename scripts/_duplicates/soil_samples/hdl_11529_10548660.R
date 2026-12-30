# R script for "carob"
# license: GPL (>=3)

## DUPLICATE
# All 43 records are also in doi:10.71682/10549439.

## NOTES
# Coordinates are reported only in whole degrees and are therefore very imprecise (geo_uncertainty = 111000 m). We are not improving them because approximate locations are not very useful for soil samples.

carob_script <- function(path) {


"Fertility Maps of Axochiapan, Morelos 2020.

Soil sampling with 1x1 km grid in the agricultural area of the Axochiapan Municipality at at 0 to 30 cm depth. (2022-03-31)"

notes <- "
	duplicate_of: all 43 records are also in doi:10.71682/10549439.
"

	uri <- "hdl:11529/10548660"
	group <- "soil_samples"
	ff  <- carobiner::get_data(uri, path, group)
	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		related_to = "overlaps:doi_10.71682_10549439",
		project = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none", 
		carob_completion = 100,
		carob_contributor = "Blessing Dzuda",
		carob_effort = NA,
		carob_date = "2025-09-16",
		notes = NA, 
		design = NA
	)
	
	f <- ff[basename(ff) == "BD_Suelo_Axochiapan.xlsx"]
	r <- carobiner::read.excel(f, sheet ="Axochiapan", na=".")
	#units <- r[1,]
	r <- r[-1, ] #removing the second row with units
	
	d <- data.frame(
	  country = "Mexico",
	  adm1 = r$Estado,
	  adm2= r$Municipio,
	  location=tolower(r$Rancho),
	  latitude = r$Latitud,
	  longitude = r$Longitud,
	  soil_sand =as.numeric(r$Arena),
	  soil_clay =as.numeric(r$Arcilla),
	  soil_silt =as.numeric(r$Limo),
	  soil_texture = r$`Clase Textural`,
	  soil_WHC_sat =as.numeric(r$`Punto de Saturación`),
	  soil_bd =as.numeric(r$`Densidad Aparente`),
	  soil_pH = as.numeric(r$`pH(1:2 Agua)`),
	  soil_SOM =as.numeric(r$`Materia Orgánica`),
	  soil_N =as.numeric(r$`Nitrógeno (N-NO3)`),
	  soil_K =as.numeric(r$`Potasio (K)`),
	  soil_Ca =as.numeric(r$`Calcio (Ca)`),
	  soil_Mg =as.numeric(r$`Magnesio (Mg)`),
	  soil_Na =as.numeric(r$`Sodio (Na)`),
	  soil_Fe =as.numeric(r$`Hierro (Fe)`),
	  soil_Zn =as.numeric(r$`Zinc (Zn)`),
	  soil_Mn =as.numeric(r$`Manganeso (Mn)`),
	  soil_Cu =as.numeric(r$`Cobre (Cu)`),
	  soil_B =as.numeric(r$`Boro (B)`),
	  soil_Al =as.numeric(r$`Alumino (Al)`),
	  soil_S =as.numeric(r$`Azufre (S)`),
	  soil_CEC=as.numeric(r$`(CIC)`),
	  soil_EC =as.numeric(r$`CE (Extracto)`),
	  geo_from_source = TRUE,
	  geo_uncertainty = 111000
	)
	
	# phosphorus from 2 methods stored in long table
	bray <- as.numeric(r$`Fosforo Bray 1`)
	olsen <- as.numeric(r$`Fosforo Olsen`)
	
	#splitting depth column
	depth <- do.call(rbind, strsplit(r$Profundidad, "-"))
	d$depth_top <- as.numeric(depth[,1])
	d$depth_bottom <- as.numeric(depth[,2])
	d$soil_texture <- gsub("Franco Arcillo Arenoso","sandy clay loam",d$soil_texture)
	d$soil_texture <- gsub("Franco Arcilloso","clay loam",d$soil_texture)
	d$soil_texture <- gsub("Areno Franco","sandy loam",d$soil_texture)
	d$soil_texture <- gsub("Franco","loam",d$soil_texture)
	d$soil_texture <- gsub("Arcilla","clay",d$soil_texture)

	soilmeta <- data.frame(
	  variable = c("soil_Al", "soil_B", "soil_Ca", "soil_Fe", "soil_K", "soil_Mg", "soil_Mn", "soil_Na", "soil_S", "soil_Zn", "soil_Cu", "soil_N"),
	  method = c("Potassium Chloride", "DTPA+Sorbitol pH 7", "Ammonium Acetate", "DTPA+Sorbitol pH 7", "Ammonium Acetate", "Ammonium Acetate", "DTPA+Sorbitol pH 7", "Ammonium Acetate", "Turbidimetric", "DTPA+Sorbitol pH 7", "DTPA+Sorbitol pH 7", "Salicylic Acid Nitration")
	)

	d$record_id <- seq_len(nrow(d))
	dlong <- rbind(
	  data.frame(record_id = d$record_id[!is.na(bray)], soil_P = bray[!is.na(bray)], method = "Bray1"),
	  data.frame(record_id = d$record_id[!is.na(olsen)], soil_P = olsen[!is.na(olsen)], method = "Olsen")
	)
	dlong <- dlong[order(dlong$record_id, dlong$method), ]

	# the same samples; found by location and by the values of the soil properties
	d$duplicate_of <- "doi_10.71682_10549439"

	carobiner::write_files(path, meta, d, long=dlong, var_meta=soilmeta, notes=notes)
}
