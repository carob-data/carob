# R script for "carob"
# license: GPL (>=3)

# ISSUES
# 1. The dataset description mentions "Cadereyta Municipality", but all samples are from Amealco. 
# 2. All source coordinates are whole degrees (Latitud 20 or 19, Longitud -100);
#  Two samples have latitude 19, which is outside Amealco (20°00'-20°22'N). 
#  All samples were set to the Amealco de Bonfil municipality centre (20.1603, -100.1096) with geo_uncertainty = 30 km. 

carob_script <- function(path) {
  
"
Fertility Maps of Amealco, Querétaro.
  
Soil sampling with 1x1 km grid in the agricultural area of the Cadereyta Municipality at at 0 to 30 cm depth. (2022-07-22)
"
 
  uri <- "hdl:11529/10548746"
  group <- "soil_samples"
  ff <- carobiner::get_data(uri, path, group)
  meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT",
		publication=NA,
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
  
  f <- ff[basename(ff) == "BD_Suelo_Amealco.xlsx"]
  r <- carobiner::read.excel(f, sheet ="AMEALCO", na=".")
  #units <- r[1,]
  r <- r[-1, ] #removing the second row with units
  
  d <- data.frame(
    country = "Mexico",
    adm1 = r$Estado,
    adm2= r$Municipio,
    longitude = r$Longitud,
    latitude = r$Latitud,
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
    geo_from_source = TRUE
  )
  
   d$soil_P <- as.numeric(r$`Fosforo Bray 1`)
   d$soil_P_method <- "Bray1"
   
   #splitting depth column
   depth <- do.call(rbind, strsplit(r$Profundidad, "-"))
   d$depth_top <- as.numeric(depth[,1])
   d$depth_bottom <- as.numeric(depth[,2])
   d$soil_texture <- gsub("Franco Arcillo Arenoso","sandy clay loam",d$soil_texture)
   d$soil_texture <- gsub("Franco Arcilloso","clay loam",d$soil_texture)
   d$soil_texture <- gsub("Franco","loam",d$soil_texture)

   soilmeta <- data.frame(
     variable = c("soil_Al", "soil_B", "soil_Ca", "soil_Fe", "soil_K", "soil_Mg", "soil_Mn", "soil_Na", "soil_S", "soil_Zn", "soil_Cu","soil_N","soil_P"),
     method = c("Pottasium Chloride","DTPA+Sorbitol pH 7","Ammonium Acetate","DTPA+Sorbitol pH 7","Ammonium Acetate","ammonium Acetate","DTPA+Sorbitol pH 7","Ammonium Acetate","Turbidimetric","DTPA+Sorbitol pH 7","DTPA+Sorbitol pH 7","Salicyclic Acid Nitration","Bray1")
   )
	
   # source coordinates are whole degrees for all samples (20, -100; two at 19, outside the municipality); 1x1 km grid positions are lost
   # extent of Amealco de Bonfil: 20°00'-20°22'N, 99°55'-100°19'W
   # https://www.inegi.org.mx/contenidos/app/mexicocifras/datos_geograficos/22/22001.pdf
   # replaced with municipality centre: https://en.wikipedia.org/wiki/Amealco_de_Bonfil_Municipality
   d$latitude <- 20.1603
   d$longitude <- -100.1096
   d$geo_from_source <- FALSE
   d$geo_uncertainty <- 30000 # max distance from centre to municipality boundary
   
  carobiner::write_files(path, meta, d)
}
