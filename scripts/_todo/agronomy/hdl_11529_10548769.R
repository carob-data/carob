# R script for "carob"
# license: GPL (>=3)

## DUPLICATE
# hdl_11529_10548771 has the same files. It was rejected, and this dataset is kept

carob_script <- function(path) {

"
Water budgeting in conservation agriculture-based sub-surface drip irrigation using HYDRUS-2D in rice under annual rotation with wheat in Western Indo-Gangetic Plains

Rapidly depleting groundwater in western Indo-Gangetic Plains (IGP) is a major threat to food security in South
Asia. Conventional tillage-based and flood irrigated puddled transplanted rice (PTR) is a major contributor to
faster depleting aquifers. Urgent actions are therefore warranted to develop alternate productive, profitable,
water and N-use efficient rice production practices for rice-wheat (RW) cropping system. Conservation agriculture
(CA) based direct-seeded rice (DSR) has been advocated as a potential alternative to PTR. Further,
bundling CA with precision water and N management using sub-surface drip irrigation (SSD) has demonstrated
significant benefits over CA-based flood irrigation (FI). However, for more efficient use of water, water budgeting
is needed which is a challenging task as it requires expensive tools, and time, and efforts. Information about
complete water budgeting in high water demanding crops like rice grown under CA-based SSD, FI, and PTR are
not available. We deployed HYDRUS-2D model for estimating water budgeting of rice under CA+ (CA-based
SSD), CA-based FI, and PTR-based systems. The objective of our study was to calibrate and validate the HYDRUS-2D model to simulate water dynamics in rice grown under CA-based SSD and FI compared to PTR and to design
water and N- use efficient production practices for rice cultivation in western IGP. Five treatments comprised of
PTR+FI with 120 kg N ha-1 (PTR), zero-till direct-seeded rice (ZTDSR)+FI without N (ZT-N0), ZTDSR+FI with
100% of N recommended dose (ZT-N100), ZTDSR+SSD without N (SSD-N0), and ZTDSR+SSD with 100% of N recommended
dose (SSD-N100) were compared. The result showed that the HYDRUS-2D model satisfactorily
simulated the soil moisture content with low root mean square error (RMSE) (0.014-0.028), high coefficient of
determination (74-92%), and model efficiency (59-87%) during the simulation period (80 days: 35-114 days
after sowing). The highest grain yield (7.18 t ha-1) was observed in the PTR treatment, which was statistically
similar to SSD-N100 (6.54 t ha-1) and significantly higher than ZT-N100. During the simulation period, PTR
plots received 131.7 cm of water (rainfall + irrigation) which was 27.3% and 50.1% higher than ZT-N100 and
SSD-N100 plots, respectively. Out of the cumulative water applied, PTR transpired only 18.4% of applied water,
compared to 24% in ZT-N100 and 36.3% in SSD-N100. Interestingly, SSD-N100 plots recorded 20.6% and 23.5%
less evaporative loss and 45.0% and 66.0% less water loss by deep drainage than ZT-N100 and PTR, respectively.
Thus, conversion to CA+ system with 100% N-recommended dose saved 50.1% and 31.3% of water, and
consequently attained 2.0 and 1.45-times higher biomass water use efficiency than PTR and ZT-N100, respectively.
Based on the results, CA-based SSD could be recommended for precise utilization of water and to curtails
the unproductive water loss components such as evaporation and deep drainage.
"

issues <- "
	The paper has 120 kg N per ha for PTR (Table 1 and abstract), and once 100 kg (section 2.2). 120 is used.
"

notes <- "
	Methods from Rana et al. (2022), the PDF in the dataset. The paper only has five of the nine treatments (not those with 75 and 112.5 kg N per ha).
	ZTDSR is zero-till, direct-seeded rice with flood irrigation; SSD is the same with subsurface drip; PTR is puddled, transplanted rice.
	planting_date of PTR is the sowing date of the nursery.
	variable_cost is the cost of cultivation in Table 5 (five treatments; with 80 percent subsidy for the drip system).
	MISSING: P and K fertilizer, number of N splits with drip and flood irrigation, harvest date, total irrigation.
	NOT PROCESSED: dry matter and water balance in the paper (simulated, or for 35 to 114 days after sowing only).
"

	uri <- "hdl:11529/10548769"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT;IARI;DAMU;BISA",
		publication = "doi:10.1016/j.fcr.2022.108519",
		project = NA,
		design = "RCBD",
		data_type = "on-station experiment",
		treatment_vars = "N_fertilizer;land_prep_method;planting_method;irrigation_method;residue_prevcrop_used",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 95
	)

	f <- ff[basename(ff) == "CIMMYT Data-Grain.xlsx"]
	r <- carobiner::read.excel(f, sheet="Grain", skip=2)

	# the first column has the treatment, and R1, R2 and R3 the yield in t/ha
	d <- data.frame(
		treatment = r[[1]],
		rep = rep(1:3, each=nrow(r)),
		yield = c(r$R1, r$R2, r$R3) * 1000
	)

	ptr <- d$treatment == "PTR"
	d$N_fertilizer <- 120
	d$N_fertilizer[!ptr] <- as.numeric(gsub(".*-N", "", d$treatment[!ptr]))
	d$N_splits <- ifelse(ptr, 3L, NA)
	d$N_splits[d$N_fertilizer == 0] <- 0L
	d$fertilizer_type <- ifelse(d$N_fertilizer == 0, NA, "urea")
	d$land_prep_method <- ifelse(ptr, "puddled", "none")
	d$planting_method <- ifelse(ptr, "transplanting", "direct seeding")
	d$transplanting_date <- ifelse(ptr, "2019-07-10", NA)
	d$row_spacing <- ifelse(ptr, NA, 22.5)
	d$seed_rate <- ifelse(ptr, NA, 20)
	# 25 percent of the wheat residue on the surface, except in PTR
	d$residue_prevcrop_used <- !ptr
	d$irrigation_method <- ifelse(grepl("^SSD", d$treatment), "subsurface drip", "flood")
	d$irrigated <- TRUE

	cost <- data.frame(
		treatment = c("PTR", "ZTDSR-N0", "ZTDSR-N150", "SSD-N0", "SSD-N150"),
		variable_cost = c(39468, 33572, 36160, 32660, 34027),
		currency = "INR"
	)
	d <- merge(d, cost, by="treatment", all.x=TRUE)

	d$country <- "India"
	d$adm1 <- "Punjab"
	d$adm2 <- "Ludhiana"
	d$location <- "Ladhowal"
	d$site <- "BISA-CIMMYT farm"
	d$latitude <- 30.99
	d$longitude <- 75.44
	d$elevation <- 229
	d$geo_from_source <- TRUE

	d$trial_id <- "Ladhowal_2019"
	d$plot_id <- paste(d$treatment, d$rep, sep="_")
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$crop <- "rice"
	d$variety <- "PR-126"
	d$previous_crop <- "wheat"
	d$crop_rotation <- "rice;wheat"
	d$planting_date <- "2019-06-10"
	d$plot_area <- 135
	d$plot_length <- 25
	d$plot_width <- 5.4
	d$yield_part <- "grain"
	d$yield_moisture <- 14
	d$soil_type <- "Typic Haplustept"
	d$soil_texture <- "sandy loam"
	d$soil_pH <- 8.3
	d$soil_EC <- 0.51

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
