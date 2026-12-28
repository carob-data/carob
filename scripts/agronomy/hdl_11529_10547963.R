# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {
   
"Farmers participatory researchers managed long-term trails aimed to improve the productivity, profitability, and sustainability of smallholder agriculture in the EGP by activities carried out to address the objectives: 1. Understand farmer circumstances with respect to cropping systems, natural and economic resources base, livelihood strategies, and capacity to bear risk and undertake technological innovation. 2. Develop with farmers more productive and sustainable technologies that are resilient to climate risks and profitable for small holders. 3. Facilitate widespread adoption of sustainable, resilient, and more profitable farming systems. (2018-02-16) "
   
issues <- "
	The grain samples of 71 plots are copies, and these plots are not used. For 2016-17 there are 55 with the samples of 2015-16: 32 in Baduria (all plots),
	13 in Nabinagar, 6 in Bijoy Nagar and 4 in Laxmipur. The 16 plots with maize in Dharampur for 2015-16 have the samples of Baduria; it is not clear where these were taken.
	The other 19 plots in Nabinagar for 2016-17 differ little from 2015-16, and have the same kernel weights.
	ZnSO4 product rate was not stored as Zn_fertilizer because the hydrate, and therefore the Zn fraction, is not given.
"

notes <- "
	Grain and biomass are sun-dried. The moisture content is not in the data; 12% is given in the paper. It is not known for maize.
	The 1000 grain weight of maize was computed for 500 kernels, but the samples had 100 kernels. It was multiplied with 5 where this was the case.
	N, P and K were computed from the products and amounts of all applications, with standard grades, because the totals in the workbooks leave out some of them.
	The sheets are combined by row, because the names of farmers are not always spelled in the same way; parsed Excel serial dates in pesticide/weeding columns.
	The coordinates are the mean of the farms of the same node in hdl:11529/10548071 (rice in the same trials). They are not given for Bijoy Nagar (Premtoli), which has the mean of the other nodes.
"

   uri <- "hdl:11529/10547963"
   group <- "agronomy"
   ff  <- carobiner::get_data(uri, path, group)
   
   meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1, 
      data_organization = "CIMMYT;BARI;BRRI", 
      publication="doi:10.1016/j.fcr.2019.04.005", 
      project=NA, 
      data_type= "experiment", 
      response_vars= "yield;fwy_total",
      treatment_vars = "land_prep_method;crop_rotation", 
      carob_contributor= "Cedric Ngakou", 
      carob_LLM = "Claude Opus 5.6",
      carob_effort = NA,
      carob_date="2024-08-26"
   )
   
   ff <- ff[grep("xlsx",basename(ff))]
   
   norm_keys <- function(x) {
      for (k in intersect(c("location", "crop_sys", "treatment", "year", "season", "farmer_name"), names(x))) {
         x[[k]] <- trimws(as.character(x[[k]]))
      }
      if ("location" %in% names(x)) x$location[x$location == "Nabinagr"] <- "Nabinagar"
      x
   }

   # the plots are in the same order in all sheets; the names are not always spelled in the same way
   add_sheet <- function(d, x) {
      x <- norm_keys(x[!(x$location %in% c(NA, "0")) & !(x$treatment %in% c(NA, "0")), ])
      stopifnot(nrow(d) == nrow(x), all(d$location == x$location), all(d$treatment == x$treatment | x$treatment == "CT" | d$treatment == "CT"))
      cbind(d, x[!(names(x) %in% names(d))])
   }

   # N, P and K in kg/ha for each plot, from the products and amounts (g/plot) of all applications.
   # The totals in the workbooks leave out applications. Standard grades are used because some grades are missing or
   # are those of another product. "0.435" is 10:26:26 (NPK) that Excel read as a time
   get_npk <- function(f) {
      r <- as.data.frame(carobiner::read.excel(f, sheet="6 - Fertilizer amounts ", col_names=FALSE, col_types="text"))
      plots <- grep("^20[0-9]{2}", r[[1]])
      header <- apply(r[1:(plots[1]-1), ], 2, \(x) paste(x[!is.na(x)], collapse="_"))
      r <- r[plots, ]
      area <- as.numeric(r[[grep("Plot size", header)[1]]])
      grades <- list(urea=c(46, 0, 0), DAP=c(18, 46, 0), TSP=c(0, 46, 0), SSP=c(0, 16, 0), KCl=c(0, 0, 60), NPK=c(10, 26, 26))
      npk <- matrix(0, nrow(r), 3)
      for (i in grep("Product used", header)) {
         product <- tolower(trimws(r[[i]]))
         type <- rep(NA, nrow(r))
         type[grepl("urea", product)] <- "urea"
         type[grepl("dap", product)] <- "DAP"
         type[grepl("tsp", product)] <- "TSP"
         type[grepl("ssp", product)] <- "SSP"
         type[grepl("mop|muriate", product)] <- "KCl"
         type[grepl("^[0-9.]+$|n:p:k|10-26-26", product)] <- "NPK"
         kgha <- suppressWarnings(as.numeric(r[[i+5]])) * 10 / area
         # if the amount is missing (NA), the nutrients in that product are not known
         for (j in which(!is.na(type) & !is.infinite(kgha))) {
            g <- grades[[type[j]]]
            npk[j, g > 0] <- npk[j, g > 0] + kgha[j] * g[g > 0] / 100
         }
      }
      # nothing recorded
      npk[rowSums(npk, na.rm=TRUE) == 0, ] <- NA
      data.frame(N_fertilizer = npk[, 1], P_fertilizer = npk[, 2] / 2.29, K_fertilizer = npk[, 3] / 1.2051)
   }

   process <- function(f){
      ## site information  
      r <- carobiner::read.excel.hdr(f, sheet="2 - Site information", skip=5, fix_names = TRUE)
      names(r) <- gsub("Type.of.trial", "Crop", names(r))
      d1 <- data.frame(
         year= r$Year,
         season= r$Season,
         crop_sys= r$Systems,
         farmer_name= r$Farmer.s.name,
         location= r$Node,
         site= r[[grep("^Site.No", names(r))[1]]],
         crop= r$Crop,
         treatment= r$Tmnt.Short.abbreviation.as.mentioned.in.protocol,
         plot_area= r$Plot.size.m2.each.plot,
         land_type= r$X,
         soil_type= r$X.1
         
      )
      ## removing empty rows 
      d1 <- norm_keys(d1[!is.na(d1$year),])
      

      ## process land prep operation
      sheetLP <- "3-  Land Prep Operations"
      if(grepl("Wheat & Maize 2015-16-LT-Dharampur-Rajshahi.", f)) sheetLP <- "3-Land prep"
      r1 <- carobiner::read.excel.hdr(f, sheet = sheetLP , skip=4)
      
      d2 <- data.frame(
         year= r1$Year,
         season= r1$Season,
         location= r1$Node,
         crop_sys= r1$Systems,
         farmer_name= r1$Farmer.s.name,
         treatment= r1$Tmnt.Short.abbreviation.as.mentioned.in.protocol,
         land_prep_method= r1$Operation.1.Name.of.operation,
         #land_prep_dates= r1$Tillage.and.sowing.operation.should.be.covered.here.Manual.sowing.tillage.transplanting.etc._0peration.1.Date.mm.dd.yy,
         land_prep_implement= r1$X0peration.1.Implement.used
      )
      
      d <- add_sheet(d1, d2)
      
      ## Stand counts & Phenology
      r2 <- carobiner::read.excel.hdr(f,  sheet = "4- Stand counts & Phenology", skip=4)
      names(r2) <- gsub("Date.of.harvest|Datw.of.harvest","harvest_date", names(r2))
      names(r2) <- gsub(".dd.mm.yy|.mm.dd.yy","", names(r2))
      names(r2) <- gsub("variety","Variety", names(r2))
      names(r2) <- gsub("X","Systems", names(r2))
      names(r2) <- gsub("Systems.6", "Node", names(r2))
      if (is.null(r2$Date.of.100pct.plant.emergence)) r2$Date.of.100pct.plant.emergence <- NA
      if (is.null(r2$Date.of.80pct.physiological.maturity)) r2$Date.of.80pct.physiological.maturity <- NA
      
      d3 <- data.frame(
         year= r2$Year,
         season= r2$Season,
         location= r2$Node,
         crop_sys= r2$Systems,
         farmer_name= r2$Farmer.s.name,
         treatment= r2$Tmnt,
         variety= r2$Variety,
         row_spacing= as.numeric(gsub("B'cast|Random", NA, r2$Row.spacing.cm)),
## not always available         
##         emergence_date=r2$Date.of.50pct.plant.emergence.mm.dd.yy,
         emergence_date= as.character(r2$Date.of.100pct.plant.emergence),
         flowering_date= as.character(r2$Date.of.50pct.anthesis),
         maturity_date= as.character(r2$Date.of.80pct.physiological.maturity),
## not always available
##       emergence_days= r2$X50pct.emergence.DA,
         emergence_days= r2$Systems100pct.emergence.DAS,
         #flowering_days= r2$Systems50pct.first.flowering.DAS,
         flowering_days= r2$Systems50pct.anthesis.DAS,
         maturity_days= as.numeric(r2$Systems80pct.physiological.maturity.DAS),
         harvest_days= r2$Harvesting.DAS,
         harvest_date= as.character(r2$harvest_date)
      )
      d3$row_spacing[d3$row_spacing == 0] <- NA
	  
      d <- add_sheet(d, d3)
      
      ## Crop Mgmt Operations
      r3 <- carobiner::read.excel.hdr(f,  sheet = "5- Crop Mgmt Operations", skip=4)
      
      d4 <- data.frame(
         year= r3$Year,
         season= r3$Season,
         location= r3$Node,
         crop_sys= r3$Systems,
         farmer_name= r3$Farmer.s.name,
         treatment= r3$Tmnt,
         planting_method= gsub("Fertilizer Broadcast", "broadcasting", r3$Operation.1.Name.of.operation),
         planting_implement= r3$X0peration.1.Implement.used,
         weeding_dates= as.character((r3$X0peration.2.Date.mm.dd.yy)),
         weeding_method= r3$Operation.2.Name.of.operation,
         weeding_implement= r3$X0peration.2.Implement.used
      )
      
      d <- add_sheet(d, d4)
      
      ## Fertilizer amounts
      r4 <- carobiner::read.excel.hdr(f,   sheet = "6 - Fertilizer amounts ", skip=4, na=c(".kg.ha.kg.ha",""))
      names(r4)  <- gsub("K2O.kg.ha", "K", names(r4))
      names(r4)  <- gsub("N.kg.ha", "N", names(r4))
      names(r4)  <- gsub("P2O5.kg.ha", "P", names(r4))
      names(r4)  <- gsub("K2O5.kg.ha", "K", names(r4))
      names(r4)  <- gsub("Total.TSP2O5.kg.ha.kg.ha", "Total.TSP.kg.ha", names(r4))
      names(r4)  <- gsub("Total.MOP2O5.kg.ha.kg.ha", "Total.MOP.kg.ha", names(r4))
      names(r4)  <- gsub("Fertilizer.1.Application_P2O5.kg.haroduct.used", "Fertilizer.1.Application_Product.used", names(r4))
      names(r4)  <- gsub("Fertilizer.2.Application_P2O5.kg.haroduct.used","Fertilizer.2.Application_Product.used", names(r4))
      names(r4)  <- gsub("Fertilizer.3.Application_P2O5.kg.haroduct.used","Fertilizer.3.Application_Product.used", names(r4))
      names(r4)  <- gsub("N.kg.haode","Node", names(r4))
      
      d5 <- data.frame(
         year= r4$Year,
         season= r4$Season,
         location= r4$Node,
         crop_sys= r4$Systems,
         farmer_name= r4$Farmer.s.name,
         treatment= r4$Tmnt,
         fertilizer_type= paste(r4$Fertilizer.1.Application_Product.used, r4$Fertilizer.2.Application_Product.used, r4$Fertilizer.3.Application_Product.used, sep =";"),
         fertilizer_amount= rowSums(r4[,c("Total.TSP.kg.ha", "Total.MOP.kg.ha", "Gypsum.kg.ha")]),
         fertilizer_price = r4$Total.fertiliser.cost.Tk.ha / rowSums(r4[, c("Total.TSP.kg.ha", "Total.MOP.kg.ha", "Gypsum.kg.ha")]), ## BDT/kg
         currency= "BDT",
         gypsum= r4$Gypsum.kg.ha.1
      )
      
      d <- add_sheet(d, d5)
      d <- cbind(d, get_npk(f))

      ## Pesticide applications
      r5 <- carobiner::read.excel.hdr(f, sheet = "9 - Pesticide applications", skip=4)
      
      d6 <- data.frame(
         year= r5$Year,
         season= r5$Season,
         location= r5$Node,
         crop_sys= r5$Systems,
         treatment= r5$Tmnt,
         farmer_name= r5$Farmer.s.name,
         herbicide_dates=  as.character(gsub("11-19-15", "2015-11-19", r5$Pesticide.application.1.herbicide.insecticide.or.fungicide._Date.of.application.dd.mm.yy)),
         insecticide_dates= as.character(r5$Pesticide.application.2.herbicide.insecticide.or.fungicide._Date.of.application.dd.mm.yy),
         herbicide_product= r5$Product.applied,
         insecticide_product= r5$Product.applied.1,
         herbicide_implement= r5$Method.of.application,
         insecticide_implement= r5$Method.of.application.1,
         herbicide_amount= r5$Pesticides.g.or.ml.ha._P1/1000, ## kg/ha
         insecticide_amount= r5$P2/1000 ## kg/ha
      )
      
      d <- add_sheet(d, d6)

      ## Grain Harvest
      r6 <- carobiner::read.excel.hdr(f, sheet = "14 - Grain Harvest ", skip=4)
      names(r6) <- gsub("Calcultaion_Sun.dry.grain.wt.t.ha", "Sun.dry.grain.wt.t.ha", names(r6))
      names(r6) <- gsub("Calculation_Sun.dry.grain.wt.t.ha", "Sun.dry.grain.wt.t.ha", names(r6))
      names(r6) <- gsub("Biomass.t.Ha", "Biomass.t.ha", names(r6))
      
      d7 <- data.frame(
         year= r6$Year,
         season= r6$Season,
         location= r6$Node,
         crop_sys= r6$Systems,
         farmer_name= r6$Farmer.s.name,
         treatment= r6$Tmnt,
         plot_area= r6$Plot.size.m2,
         yield= r6$Sun.dry.grain.wt.t.ha*1000,## kg/ha
         seed_weight= r6$X1000.grain.weight.g,
         fwy_total= r6$Biomass.t.ha*1000, ## kg/ha
         harvest_index= r6$HI * 100 # fraction -> %
      )
      d <- add_sheet(d, d7)
      d$row <- 1:nrow(d)
      d
   }
   
   d <- lapply(ff, process)
   d <- do.call(rbind, d) 
 
   # do not use the names of the farmers
   d$trial_id <- paste(d$location, d$site, d$year, sep = "_")
   d$site <- NULL

   ## remove plots with grain samples that were copied from the year before, or from another village
   # (the plots are in the same order in each year)
   k <- paste(d$location, d$row, round(d$yield, 3))
   copied <- (d$year == "2016-17" & k %in% k[d$year == "2015-16"]) |
      (d$year == "2015-16" & d$location == "Dharampur" & grepl("maize", d$crop, ignore.case=TRUE))
   d <- d[!copied, ]
   d$row <- NULL

   d$planting_date <- as.character(as.Date(d$harvest_date)- d$harvest_days)
   
   d$crop_rotation <- ifelse(grepl("R-M", d$crop_sys), "rice;maize",
                      ifelse(grepl("R-W-MB", d$crop_sys), "rice;wheat;mung bean",
                      ifelse(grepl("R-W", d$crop_sys), "rice;wheat", "rice")))
   
   d$country <- "Bangladesh"
   d$irrigated <- TRUE
   d$is_survey <- FALSE
   d$on_farm <- TRUE
   d$inoculated <- FALSE
   d$yield_part <- "grain"
   
## Fixing crop name 
   p <- carobiner::fix_name(d$crop,"lower")
   p <- gsub("boro rice", "rice",p)
   p <- gsub("rabi maize", "maize",p)
   d$crop <- p
   
## Fixing date variables
   fix_serial <- function(x) {
      i <- grep("^[0-9]{5}$", x)
      x[i] <- as.character(as.Date(as.numeric(x[i]), origin = "1899-12-30"))
      x
   }
   d$insecticide_dates <- fix_serial(d$insecticide_dates)
   i <- grep("12-16-15|11-25-15|12-29-15|12-23-15|12-14-15|11-23-15", d$insecticide_dates)
   d$insecticide_dates[i] <- as.character(as.Date(d$insecticide_dates[i], "%m-%d-%y"))
   d$herbicide_dates <- fix_serial(d$herbicide_dates)
   d$weeding_dates <- fix_serial(d$weeding_dates)
   j <- grep("11-29-15|11-25-15|11-20-15|11-26-15|11-19-15", d$weeding_dates)
   d$weeding_dates[j] <- as.character(as.Date(d$weeding_dates[j], "%m-%d-%y"))
   
  
## Fixing fertilizer type
   d$fertilizer_type <- gsub("Muriate", "KCl", d$fertilizer_type)
   d$fertilizer_type <- gsub("Urea", "urea", d$fertilizer_type)
## Fixing insecticide variables 
   d$herbicide_implement <- gsub("Spray", "backpack sprayer", d$herbicide_implement)  
   d$herbicide_implement <- gsub("NA", "none", d$herbicide_implement)  
   d$herbicide_implement <- gsub("Broadcast", "unknown", d$herbicide_implement)
   
   d$insecticide_implement <- gsub("Spray", "backpack sprayer", d$insecticide_implement)  
   d$insecticide_implement <- gsub("Broadcast", "unknown", d$insecticide_implement)
   
   d$herbicide_product <-  gsub("Round up","glyphosate", d$herbicide_product)
   d$herbicide_product[grep("Rifit", d$insecticide_product)] <- "glyphosate;pretilachlor" 
   d$herbicide_product[grep("Affinity|Afinity", d$insecticide_product)] <- "glyphosate;tribenuron-methyl"
   d$herbicide_amount[grep("Rifit|Affinity|Afinity", d$insecticide_product)] <-  d$herbicide_amount[grep("Rifit|Affinity|Afinity", d$insecticide_product)] + d$insecticide_amount[grep("Rifit|Affinity|Afinity", d$insecticide_product)]
   
   d$insecticide_amount[grep("Rifit|Affinity|Afinity", d$insecticide_product)] <- 0 
   d$insecticide_product <- gsub("Rifit", "none", d$insecticide_product)
   d$insecticide_product <- gsub("Regent", "fipronil", d$insecticide_product)
   d$insecticide_product <- gsub("Affinity|Afinity", "none", d$insecticide_product)
   d$insecticide_product <- gsub("Karata|karate", "lambda-cyhalothrin", d$insecticide_product)

## Fixing weeding 
   d$weeding_method <- carobiner::replace_values(d$weeding_method, c(
      "Herbicide application" = "herbicide", "Roundup" = "herbicide", "Weeding" = "unknown", "weeding" = "unknown"
   ))
   d$weeding_implement[grepl("Hand|Manual", d$weeding_implement)] <- "manual"
   d$weeding_implement[grepl("Sprayer", d$weeding_implement)] <- "unknown"
   
## Adding longitude and latitude 
   
   d$variety <- gsub("BARI om-", "BARI Gom-", d$variety)
   geo <- data.frame(
      location = c("Dharampur", "Nabinagar", "Baduria", "Bijoy Nagar", "Laxmipur"),
      latitude = c(24.459, 24.542, 24.336, 24.435, 24.404),
      longitude = c(88.803, 88.465, 88.713, 88.605, 88.439),
      geo_uncertainty = c(3000, 3000, 3000, 30000, 3000)
   )
   d$geo_from_source <- FALSE
   d$geo_source <- "hdl:11529/10548071"
   d$adm1 <- "Rajshahi"
   d <- merge(d, geo, by="location", all.x= TRUE)

## Fixing treatment and land_prep
   ## the first part of the code is for the preceding rice crop, the second part for the crop in the data
   d$treatment[d$treatment == "CT"] <- "CTTPR-CTW"
   first <- gsub("-.*$", "", d$treatment)
   second <- gsub("^[A-Z]+-|-MB$", "", d$treatment)
   rice <- c(CTTPR="Conventional tillage transplanted puddled rice", UPTPR="Unpuddled transplanted rice", DSR="Direct seeded rice")
   crop <- c(CTW="conventional tillage wheat", STW="strip tillage wheat", CTM="conventional tillage maize", STM="strip tillage maize",
      CTTPR="conventional tillage transplanted puddled rice", UPTPR="unpuddled transplanted rice")
   # one plot with maize was called wheat
   d$crop[grepl("M$", second)] <- "maize"
   d$treatment <- paste(rice[first], crop[second], sep=" - ")
   d$land_prep_method <- c(CTW="conventional", STW="strip tillage", CTM="conventional", STM="strip tillage", CTTPR="puddled", UPTPR="not puddled")[second]
   
   d$land_prep_implement[grepl("Strip till seeder", d$land_prep_implement)] <- "direct seeder"
   d$land_prep_implement[grepl("power tiller|PTOS", d$land_prep_implement)] <- "unknown"
   
   d$season <- paste0(d$season,"_",d$year)
   d$farmer_name <- d$crop_sys <- d$year <- NULL
   
   d$insecticide_used <- ifelse(is.na(d$insecticide_product)| grepl("none", d$insecticide_product), FALSE, TRUE)
   d$herbicide_used <- ifelse(is.na(d$herbicide_product)| grepl("none", d$herbicide_product), FALSE, TRUE)

   i <- grep("^42", d$flowering_date)
   d$flowering_date[i] <- as.character(as.Date("1900-01-01") +  as.numeric(d$flowering_date[i]) -2 )
	d$flowering_date[d$flowering_date == "02-29-16"] <- "2016-02-29"

	i <- which(is.na(d$planting_date))
	d$planting_date[i] <- substr(d$season[i], 6, 9)

	i <- which(is.na(d$harvest_date))
	d$harvest_date[i] <- paste0("20", substr(d$season[i], 11, 12))
	
	d$season <- "rabi"
	d$yield_isfresh <- TRUE
	d$yield_moisture <- ifelse(d$crop == "maize", NA, 12)
	i <- which(d$crop == "maize" & d$seed_weight < 100)
	d$seed_weight[i] <- d$seed_weight[i] * 5

   carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}


