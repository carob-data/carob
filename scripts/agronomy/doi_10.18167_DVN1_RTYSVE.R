# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Dataset of sugarcane root production and turnover: influence of crop harvest and nitrogen fertilization

Backgrounds and Aims Root production and turnover are key drivers of belowground carbon inputs, but remain poorly quantified in tropical cropping systems such as sugarcane. This study aimed to provide the first quantification of sugarcane root production and turnover across a full crop cycle, including plant crop and first ratoon, and to examine how nitrogen fertilization modulates biomass allocation, fine root traits, and turnover. Methods A two-year field experiment (plant and ratoon crop) was conducted on Reunion Island under contrasting nitrogen fertilization with the R579 variety. Sequential soil coring was used to monitor living root biomass, necromass, and fine root traits down to 50 cm depth every two months.
"

issues <- "
	N treatment rates are from the preprint (346 kg/ha plant crop, 336 kg/ha 1st ratoon); the 2nd ratoon (R2, 6 rows) N rate and blanket P/K rates (Table S1) are unavailable and left NA.
	Sugarcane 1st ratoon final harvest occurs at 371 days (>366 d check), and total living root dry mass reaches 5465 kg/ha (slightly above the 5000 kg/ha terminag bound); both are biologically normal for sugarcane.
"

notes <- "
	Cycle (P0, R1, R2) is stored in trial_id; planting_date uses cycle start date (Date_harvest of prior cycle; Date_ini for P0).
	Roots were sampled with an auger (9 cm diameter) to 50 cm depth in 3 layers (0-10, 10-30, 30-50 cm) at 3 distances from the row (12.5, 37.5, 62.5 cm); dmy_roots is alive root dry mass averaged across distances per layer.
	Missing: yield, yield_part, yield_moisture, P_fertilizer, K_fertilizer (not reported in dataset).
"

    uri <- "doi:10.18167/DVN1/RTYSVE"
    group <- "agronomy"
    ff  <- carobiner::get_data(uri, path, group)

    meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
        data_organization = "CIRAD",
        publication = "hal-05563134",
        project = NA,
        design = "Two N fertilisation treatments, arranged in three blocks(TA3, TA4, TA5) and monitored over two years",
        data_type = "experiment",
        treatment_vars = "N_fertilizer",
        response_vars = "dmy_roots;dmy_storage;dmy_total", 
        carob_contributor = "Kudzaishe M. Muzata",
        carob_date = "2026-10-26",
        carob_completion = 80,  
        carob_effort = 5
    )

    f1 <- ff[basename(ff) == "DATA_Aboveground_biomass.xlsx"]
    f2 <- ff[basename(ff) == "DATA_Root_biomass_traits.xlsx"]

    r1 <- carobiner::read.excel(f1, sheet="DATA")
    r2 <- carobiner::read.excel(f2, sheet="DATA")

    d1 <- data.frame(
        plot_id = r1$Plot,
        DAP = as.integer(r1$DAP),
        dmy_storage = r1$SDM * 1000, # Mg/ha to Kg/ha
        dmy_total = r1$ADM * 1000
    )
    
    r2 <- r2[order(r2$Plot, r2$DAP), ] 
    rl <- aggregate(aRB_gm2 ~ Plot + Date + DAP + Cycle + Block + Date_harvest + Date_ini + Soil_layer, data=r2, FUN=mean) 
    rp <- unique(rl[, c("Plot", "Date", "DAP", "Cycle", "Block", "Date_harvest", "Date_ini")])

    d2 <- data.frame(
        plot_id = rp$Plot,
        trial_id = rp$Cycle,
        date = as.character(as.Date(rp$Date)),
        # cycle start date: Date_ini for plant crop (P0), previous harvest date for ratoon cycles (R1, R2)
        planting_date = as.character(as.Date(rp$Date_harvest)),
        DAP = as.integer(rp$DAP),
        rep = as.integer(gsub("TA", "", rp$Block)),
        treatment = ifelse(grepl("_NF$", rp$Plot), "no N", "N")
    )

    d <- merge(d2, d1, by=c("plot_id", "DAP"))

    d$site <- "Soere"
    d$location <- "La Mare"
    d$country <- "Réunion"
    
    d$on_farm <- FALSE
    d$is_survey <- FALSE

    # from publication
    # the trial was irrigated three times per week, except during the last two months of each crop cycle 
    d$irrigated <- TRUE 
    d$crop <- "sugarcane"
    d$variety <- "R579"

    d$longitude <- 55.5297
    d$latitude <- -20.9031
    d$geo_from_source <- TRUE
    
    d$harvest_date <- d$date

    d$N_fertilizer <- 0
    d$N_fertilizer[d$treatment == "N" & d$trial_id == "P0"] <- 346
    d$N_fertilizer[d$treatment == "N" & d$trial_id == "R1"] <- 336
    d$N_fertilizer[d$treatment == "N" & d$trial_id == "R2"] <- NA_real_
    
    # row id (to link the long table to main table)
    d$record_id <- 1:nrow(d)

    # long table
    dl <- data.frame(
        plot_id = rl$Plot,
        date = as.character(as.Date(rl$Date)),
        layer = rl$Soil_layer,
        dmy_roots = rl$aRB_gm2 * 10 # convert to kg/ha
    )
    
    dl <- merge(dl, d[, c("plot_id", "date", "record_id")], by=c("plot_id", "date"))
    
    # turning soil layer column into separate depth columns
    layers <- do.call(rbind, strsplit(gsub("\\[|\\]", "", dl$layer), "-"))
    dl$depth_top <- as.numeric(layers[, 1])
    dl$depth_bottom <- as.numeric(layers[, 2])
    dl <- dl[order(dl$plot_id, dl$depth_top), c("record_id", "date", "depth_top", "depth_bottom", "dmy_roots")]

    carobiner::write_files(path, meta, d, long=dl, issues=issues, notes = notes)
    
}
