# R script for "carob"
# license: GPL (>=3)

## NOTES
# Coordinates are reported only in whole degrees and are therefore very imprecise (geo_uncertainty = 111000 m). We are not improving them because approximate locations are not very useful for soil samples.

carob_script <- function(path) {
  
"
Fertility Maps of Coroneo, Guanajuato 2019.
  
Soil sampling with 1x1 km grid in the agricultural area of the Coroneo Municipality at at 0 to 30 cm depth. (2022-04-04)
"

issues <- "
	soil_CEC differs from the values for the same samples in doi:10.71682/10549439.
"

notes <- "
	duplicate_of: 82 records (all except one of La Viborilla) are also in doi:10.71682/10549439.
"
 
  uri <- "hdl:11529/10548665"
  group <- "soil_samples"
  ff <- carobiner::get_data(uri, path, group)
  meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIMMYT",
		publication=NA,
		related_to = "overlaps:doi_10.71682_10549439",
		project=NA,
		data_type= "survey",
		response_vars = "none",
		treatment_vars = "none",
		carob_contributor= "Blessing Dzuda",
		carob_effort = NA,
		carob_date="2025-09-11",
		carob_completion = 100,	
		design=NA,
		notes = NA
  )
  
  f <- ff[basename(ff) == "BD_Suelo_Coroneo.xls"]
  r <- carobiner::read.excel(f, sheet ="Suelos", na=".")
  #units <- r[1,]
  r <- r[-1, ] #removing the second row with units
  
  d <- data.frame(
    country = "Mexico",
    adm1 = r$Estado,
    adm2= r$Municipio,
    location =tolower(r$Rancho),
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
  
   d$soil_P <- as.numeric(r$`Fosforo Bray 1`)
   
   #splitting depth column
   depth <- do.call(rbind, strsplit(r$Profundidad, "-"))
   d$depth_top <- as.numeric(depth[,1])
   d$depth_bottom <- as.numeric(depth[,2])
   d$soil_texture <- gsub("Franco Arcillo Arenoso","sandy clay loam",d$soil_texture)
   d$soil_texture <- gsub("Franco Arcilloso","clay loam",d$soil_texture)
   d$soil_texture <- gsub("Franco","loam",d$soil_texture)
   d$soil_texture <- gsub("Arcilla","clay",d$soil_texture)
   
   soilmeta <- data.frame(
     variable = c("soil_Al", "soil_B", "soil_Ca", "soil_Fe", "soil_K", "soil_Mg", "soil_Mn", "soil_Na", "soil_S", "soil_Zn", "soil_Cu", "soil_N", "soil_P"),
     method = c("Potassium Chloride", "DTPA+Sorbitol pH 7", "Ammonium Acetate", "DTPA+Sorbitol pH 7", "Ammonium Acetate", "Ammonium Acetate", "DTPA+Sorbitol pH 7", "Ammonium Acetate", "Turbidimetric", "DTPA+Sorbitol pH 7", "DTPA+Sorbitol pH 7", "Salicylic Acid Nitration", "Bray1")
   )

  # the same samples; found by location and by the values of the soil properties
  # one sample of La Viborilla is not in 10549439
  d$duplicate_of <- ifelse(!((d$location %in% "la viborilla") & (d$soil_pH < 6)), "doi_10.71682_10549439", NA)

  carobiner::write_files(path, meta, d, var_meta=soilmeta, issues=issues, notes=notes)
}
