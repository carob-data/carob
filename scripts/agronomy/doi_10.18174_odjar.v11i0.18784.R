# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {
  

  "This paper presents data from a two-year study with sugar beet in Germany (2000 and 2001). A total of 27 field trials were conducted in a wide range of environmental conditions including trials with and without irrigation. Sequential harvests were made every 14-28 days between May and October. Root yield and quality, leaf yield, leaf area index and soil water content were determined in four replicates at each harvest date. Soil characteristics were assessed in the field and daily weather data were collected for each trial site. The dataset is suitable for validating sugar beet growth models."
  
notes <- "
	P and K fertilizer data are not reported in the dataset.
	root_K, root_Na, and root_N (total soluble N, soluble_Nt) are converted from mmol/kg root fresh matter to mg/g dry matter using atomic weights (K=39.0983, Na=22.9898, N=14.007) and root_dry_matter (%).
	sugar_content is mapped from polarimetric sugar (% of root fresh matter); invert_sugar, amino_N, NO3, betaine, marc, and 3-depth soil moisture / PAW columns are not processed.
	4 records have harvest_date within 45 days of planting due to early sequential harvests; high fwy_storage values (up to 113,950 kg/ha) are genuine late-season irrigated sugar beet fresh root yields.
	Catch crops grown between the previous crop and sugar beet (4_site_field_information.csv intercrop column) are mapped to cover_crop.
"

  uri <- "doi:10.18174/odjar.v11i0.18784"
  group <- "agronomy"
  ff <- carobiner::get_data(uri, path, group,
                         files="https://odjar.org/article/view/18784/18279/Dataset.zip")
  
  meta <- data.frame(
    uri            = uri,
    dataset_id     = "doi_10.18174_odjar.v11i0.18784",
    license        = "CC BY 4.0",          
    title          = "Sugar beet (Beta vulgaris L.) yield and quality data at different harvest dates from a multi-environmental study in Germany",
    authors        = "Christine Kenter;Christa M. Hoffmann",
    date_published = "2025-04-04",        
    publisher = "ODjAR",              
    version        = NA,
    description    = "This paper presents data from a two-year study with sugar beet in Germany (2000 and 2001). A total of 27 field trials were conducted in a wide range of environmental conditions including trials with and without irrigation. Sequential harvests were made every 14-28 days between May and October. Root yield and quality, leaf yield, leaf area index and soil water content were determined in four replicates at each harvest date. Soil characteristics were assessed in the field and daily weather data were collected for each trial site. The dataset is suitable for validating sugar beet growth models.",
    design         = NA,
    data_citation  = "Christine Kenter.Christa M. Hoffmann.2025. Sugar beet (Beta vulgaris L.) yield and quality data at different harvest dates from a multi-environmental study in Germany. ODjAR. doi:10.18174/odjar.v11i0.18784",
	carob_group = group,
	data_organization = "IFZ", #nstitute of Sugar Beet Research",
	publication = "doi:10.18174/odjar.v11i0.18784",
	project = NA,
	data_type = "experiment",
	treatment_vars = "irrigated",
	response_vars = "yield",
	carob_completion = 90,
	carob_effort = 7,
	carob_contributor = "Blessing Dzuda",
	carob_date = "2026-07-14"
  )

  ## read data 
  
  f1 <- ff[basename(ff) == "1_sheets_variables.csv"]
  f2 <- ff[basename(ff) == "2_site_information.csv"]
  f3 <- ff[basename(ff) == "3_tillage.csv"]
  f4 <- ff[basename(ff) == "4_site_field_information.csv"]
  f5 <- ff[basename(ff) == "5_sowing_field_emergence.csv"]
  f6 <- ff[basename(ff) == "6_N_fertilisation.csv"]
  f7 <- ff[basename(ff) == "7_irrigation.csv"]
  f8 <- ff[basename(ff) == "8_field_data.csv"]
  f9 <- ff[basename(ff) == "9_weather_data.csv"]
  
  #r1 <- read.table(f1) varoable definition sheet
  r2 <- read.table(f2,sep = ";",header=TRUE,fileEncoding = "latin1")
  r3 <- read.table(f3,sep = ";",header=TRUE,fileEncoding = "latin1")
  r4 <- read.table(f4,sep = ";",header=TRUE,fileEncoding = "latin1")
  r5 <- read.table(f5,sep = ";",header=TRUE,fileEncoding = "latin1")
  r6 <- read.table(f6,sep = ";",header=TRUE,fileEncoding = "latin1")
  r7 <- read.table(f7,sep = ";",header=TRUE,fileEncoding = "latin1")
  r8 <- read.table(f8,sep = ";",header=TRUE,fileEncoding = "latin1")
  r9 <- read.table(f9,sep = ";",header=TRUE,fileEncoding = "latin1")
  
  #field level
  field <- data.frame(
    year=r8$year,
    site=r8$site_no,
    country="Germany",
    location=r8$site,
    crop="sugar beet",
    irrigated=tolower(trimws(r8$irrigation)) == "yes",
    plot_id=as.character(r8$plot),
    rep=r8$rep,
    harvest_date=r8$date,
    DAP=r8$dps,
    LAI=r8$LAI,
    plant_density=r8$n * 1000, # n/10 m2 -> plants/ha
    yield=r8$root_yield * 1000,
    yield_moisture=100 - r8$root_dry_matter, # root_dry_matter is dry-matter %
    fwy_storage=r8$root_yield * 1000,
    dmy_storage=r8$root_yield * 1000 * r8$root_dry_matter / 100,
    fwy_leaves=r8$leaf_yield * 1000,
    dmy_leaves=r8$leaf_yield * 1000 * r8$leaf_dry_matter / 100,
    yield_part="roots",
    yield_isfresh=TRUE,
    # K, Na, soluble_Nt are mmol/kg fresh matter -> mg/g dry matter
    root_K=r8$K * 39.0983 / 1000 / (r8$root_dry_matter / 100),
    root_Na=r8$Na * 22.9898 / 1000 / (r8$root_dry_matter / 100),
    root_N=r8$soluble_Nt * 14.007 / 1000 / (r8$root_dry_matter / 100),
    sugar_content=r8$sugar)

  ##soil attributes
  site <- data.frame(
    site=r2$site_no,
    location=r2$site,
    soil_type=r2$soil_type,
    soil_texture=r2$soil_texture,
    soil_FC=r2$field_capacity,
    latitude=r2$latitude,
    longitude=r2$longitude)
  
  d <- merge(field, site, by=c("site","location"), all.x=TRUE)
  d <- unique(d)
  
  #there are multiple tillage operations per site+year, later combining to one
  tillage <- data.frame(
    site=r3$site_no,
    location=r3$site,
    year=r3$year,
    land_prep_implement=r3$tillage)
  
  tillage_agg <- aggregate(land_prep_implement ~ site + location + year, data=tillage,
                           FUN=function(x) paste(unique(x), collapse="; "))
  
  d <- merge(d, tillage_agg, by=c("site","location","year"), all.x=TRUE)
  d <- unique(d)
  
  ##prev crop and soil chem
  crops <- data.frame(
    site=r4$site_no,
    location=r4$site,
    year=r4$year,
    previous_crop=r4$precrop,
    cover_crop=r4$intercrop,
    soil_N=r4$soil_mineral_N,
    depth_top=0,
    depth_bottom=r4$depth,
    soil_pH=r4$pH)
  
  crops <- unique(crops)  
  
  d <- merge(d, crops, by=c("site","location","year"), all.x=TRUE)
  d <- unique(d)
  
  #splitting sowing event from germination-count observations
  sowing <- r5[r5$measure == "sowing", ]
  planting <- data.frame(
    site=sowing$site_no,
    location=sowing$site,
    year=sowing$year,
    variety=tolower(sowing$variety),
    planting_date=sowing$date,
    seed_density=sowing$sowing_density)
  
  counts <- r5[r5$measure != "sowing", ]
  germ_agg <- aggregate(rate_emergence ~ site_no + site + year, data=counts, FUN=max, na.rm=TRUE)
  names(germ_agg) <- c("site","location","year","germination_rate")
  
  planting <- merge(planting, germ_agg, by=c("site","location","year"), all.x=TRUE)
  
  d <- merge(d, planting, by=c("site","location","year"), all.x=TRUE)
  d <- unique(d)
  
  ##summing split N applications, and combining fertilizer types
  fertilizer <- data.frame(
    site=r6$site_no,
    location=r6$site,
    year=r6$year,
    fertilizer_date=r6$date,
    fertilizer_type=r6$N.fertiliser,
    N_fertilizer=r6$amount_N,
    P_fertilizer=NA_real_,
    K_fertilizer=NA_real_)
  
  fert_N <- aggregate(N_fertilizer ~ site + location + year, data=fertilizer, FUN=sum, na.rm=TRUE)
  fert_type <- aggregate(fertilizer_type ~ site + location + year, data=fertilizer,
                         FUN=function(x) paste(unique(x), collapse="; "))
  fert_agg <- merge(fert_N, fert_type, by=c("site","location","year"))
  
  d <- merge(d, fert_agg, by=c("site","location","year"), all.x=TRUE)
  d <- unique(d)
  
  ##multiple irrigations summing applied amounts per site+year
  irrigation <- data.frame(
    site=r7$site_no,
    location=r7$site,
    year=as.integer(format(as.Date(r7$date), "%Y")),
    irrigation_dates=r7$date,
    irrigation_amount=r7$irrigation)
  
  irrig_agg <- aggregate(irrigation_amount ~ site + location + year, data=irrigation,
                         FUN=sum, na.rm=TRUE)
  
  d <- merge(d, irrig_agg, by=c("site","location","year"), all.x=TRUE)
  d <- unique(d)
  
  #weather data
  weather <- data.frame(
    location=r9$site,
    date=as.character(r9$date),
    tmin=r9$min_temp,
    tmax=r9$max_temp,
    temp=(r9$min_temp + r9$max_temp) / 2,
    prec=r9$precipitation,
    srad=r9$glob_radiation*1000,
    ETo=r9$ET_grass)


  d$trial_id <- paste(d$location, d$year, sep = "_")
  
  d$on_farm <- TRUE #from the report
  d$is_survey <- FALSE
  d$irrigation_amount[!d$irrigated] <- 0
  d$geo_from_source <- TRUE # latitude and longitude from 2_site_information.csv
  d$yield_part <- "roots"

  ##quality fixes
  
  #fert and OM
  d$OM_type[grepl("cattle manure", d$fertilizer_type, ignore.case = TRUE)] <- "cattle dung"
  d$OM_amount[d$OM_type=="cattle dung"] <- 40000
  
  fert_values <- c(
    "calcium ammonium nitrate" = "CAN",
    "urea ammonium nitrate" = "UAN",
    "urea ammonium nitrate; diammonium phosphate" = "UAN;DAP",
    "NPK 15-15-15 compound fertiliser; calcium ammonium nitrate" = "NPK;CAN",
    "cattle manure, 40 t/ha; calcium ammonium nitrate" = "CAN",
    "monoammonium phosphate; urea" = "MAP;urea",
    "urea" = "urea",
    "urea ammonium nitrate; monoammonium phosphate" = "UAN;MAP",
    "diammonium phosphate; urea ammonium nitrate" = "DAP;UAN"
  )
  
  d$fertilizer_type <- fert_values[as.character(d$fertilizer_type)]  
  
  #land_prep_implements
  landprep_values <- c(
    "autumn ploughing; seedbed combination"="mouldboard plough;disc harrow",
    "seedbed combination"="disc harrow",
    "grubber"="cultivator",
    "autumn ploughing"="mouldboard plough",
    "autumn ploughing; rotary harrow"="mouldboard plough;disc harrow",
    "autumn ploughing; rotary harrow; seedbed combination"="mouldboard plough;disc harrow",
    "autumn ploughing; seedbed combination (2x)"="mouldboard plough;disc harrow",
    "spring ploughing; grubber; rotary harrow/seedbed combination"="mouldboard plough;cultivator;disc harrow",
    "autumn ploughing; grubber; rotary harrow/seedbed combination"="mouldboard plough;cultivator;disc harrow",
    "mulch seeding"="direct seeder",
    "spring ploughing"="mouldboard plough",
    "grubber; Cambridge roller"="cultivator;roller")
  
  d$land_prep_implement <- landprep_values[as.character(d$land_prep_implement)]
  
  #previous crop fix
  crop_values <- c(
    "winter wheat" = "wheat",
    "silage maize" = "maize",
    "spring barley" = "barley",
    "winter barley" = "barley"
  )
  
  d$previous_crop <- crop_values[as.character(d$previous_crop)]
  
  #cover_crop (catch crop grown before sugar beet)
  d$cover_crop <- ifelse(d$cover_crop == "phacelia","phacelia",
    ifelse(d$cover_crop == "oil radish","radish",NA))
  
  #soil_texture
  soil_values <- c(
    "silty loam" = "silty loam",
    "clayey loam" = "clay loam",
    "sandy loam" = "sandy loam",
    "loamy fine sand" = "fine loamy sand"
  )
  
  d$soil_texture <- soil_values[as.character(d$soil_texture)]
  
  d$year <- NULL
  d$site <- NULL
  
  carobiner::write_files(path, meta, d,wth = weather, notes=notes)
}

