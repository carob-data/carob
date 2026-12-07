# R script for "carob"
# license: GPL (>=3)

## NOTES
# Paper: Bhattacharya et al. 2019, FCR 234:33-46 (management, dates, durations from its Tables 1-4).
# Aus-aman-rabi systems, PSTU Patuakhali, 2012-2014: 4 aus sowings x 2 rabi crops x 2 mulch, RCBD, 4 reps.
# Files "2012-14" and "2013-15" hold sunflower 2012-13 and 2013-14 (codes say C1; stages and heads show sunflower).
# Aman 2012 data are per main plot (rep x sowing); all later seasons per subplot.

## ISSUES
# Rabi files may have swapped years: maize "2013-14" and sunflower "2013-15" match the paper's 2012-13 means. File years kept.
# Aman 2012 yield by sowing (4.7, 3.6, 3.8, 3.8 t/ha) differs from paper Table 5 (3.7, 3.9, 4.7, 4.3). Kept.
# Aus 2014 yield and 1000-grain weight headers are swapped; values assigned by range (yield matches Table 5).
# Sunflower 2013-14 stover columns copy 2012-13: dmy_residue and harvest_index left NA.
# Maize 2013-14 oven-dry subsample weights largely repeat 2012-13; stover kept but doubtful.
# Some sunflower head diameter rows are repeated across plots; kept as reported.
# Duplicated R1 codes in rabi sheets (7th plot per sowing block) relabelled R4.
# Plot numbers in tensiometer sheets conflict with water-depth sheets (48, 57, 58, 49); fixed by elimination.
# Two irrigation tables per rabi season disagree (e.g. 25.7 vs 76.7 mm); the version with totals is used.
# Water-depth dates have wrong years; dates rebuilt as sowing + 21 d transplanting + DAT. Check.
# Paper: first-year aus sowings 1-2 delayed up to 6 d; nominal dates used for planting_date.
# Rice ZnSO4 S and Zn fractions assume the terminag ZnSO4 form; hydrate form not stated.
# Herbicide rate 125 g/ha (product or a.i. not stated) not stored.
# irrigated set from the paper: rabi and 20 March aus irrigated, other rice rainfed. Check.
# Paper coordinates (22°46'38.02", 90°38'74.5") invalid; read as decimal degrees (on PSTU campus).
# Weather: wind 2013-14 about 3x 2012 values; site rainfall differs from BMD series. Kept as reported.
# field_water_depth 104 and 108 cm in two aus 2013 plots on 2013-07-29 (paper: up to ~50 cm); kept.
# crop_rotation and rabi_mulch are NA for aman 2012 (first crop, before the systems started).
# "6.1 1" sunshine value (2013) unreadable, set NA.

## NEW VARIABLES
# spikelets_per_panicle: spikelets per panicle, count (checked: grains_per_spike, spike_density)
# tiller_density: tillers per ha (checked: tiller_number = per plant)
# dmy_dead_leaves: dead leaf dry matter, kg/ha (checked: dmy_leaves = green leaves here)
# cobs_per_plant: maize cobs per plant (checked: cob_density, ear terms)
# grains_per_cob: kernels per cob (checked: grains_per_spike)
# cob_length: cob length, cm (checked: panicle_length, spike terms)
# cob_diameter: cob diameter, cm (checked: stem_diameter)
# head_diameter: sunflower head diameter, cm (checked: stem_diameter)
# seed_set: % of sunflower head area with filled achenes (checked: spikelet_fertility, grain_fill)
# grains_per_head: achenes per sunflower head (checked: grains_per_spike)
# rabi_mulch: straw mulch treatment of the system's rabi crop, kg/ha, on all records (checked: mulch, mulch_type)
# sunshine_duration: bright sunshine, h/day (checked: srad, weather variables)

## NOT PROCESSED
# Tensiometer readings (f33-f35 S1-S4): day numbers without dates or origin.
# Water depth of R4S4 subplots (plots 55-58, three seasons): not in tensiometer plot lists, cannot be linked.
# Aman 2013 plant height, tillers and LAI: subplot rows unlabelled.
# Sunflower LAI and plant height sheets: plot codes unusable (almost all R1).
# Aman 2012 biomass at PI and flowering: impossible values (up to 760,000 kg/ha).
# Fresh weights and subsamples in yield sheets: used to compute stover; REY columns: computed.
# Rain and irrigation rows in water-depth sheets; monthly weather summaries (r36g-k, r37g-h).
# Economics workbook: budgets only for best and worst systems (costs exist in terminag but not per plot).
# Paper soil ranges (pH 5.4-7, SOM 13-17 g/kg, EC 1-2 dS/m): ranges, not values.
# Paper: rice seedbed rate 30 kg/ha and seedbed urea 32 kg N/ha; earthing up of maize 2012-13.


carob_script <- function(path) {

"
Raw data PhD thesis:The feasibility of high yielding aus-aman-rabi cropping systems in the polders of the low salinity coastal zone of Bangladesh

The cropping intensity and productivity of the coastal zone of Bangladesh is much lower than that of most of the country, despite enormous investment in the construction of polders to protect the lands from tidal flooding and saline water intrusion. In the coastal zone, farmers typically grow a single crop of rice (aman) during the rainy season using low yielding, photoperiod sensitive local varieties, followed by a low yielding pulse or sesame crop. Much of the cultivable land remains fallow for 3-7 months each year. The main reasons for the low productivity in the polders are waterlogging as a result of high rainfall and poor drainage during the rainy season, the late rice harvest (December/January), and the lack of readily available fresh water during the dry season. The waterlogging prevents the production of high yielding and earlier maturing aman varieties (HYV aman). The late harvest of the local aman varieties and saturated soil prevent the cultivation of high yielding rabi crops such as maize and sunflower, and delay establishment of traditional rabi crops such as mungbean and sesame, which are thus often damaged or destroyed by pre-monsoon rains and cyclones. However, by draining excess water at low tide during and at the end of the rainy season, it should be possible to grow modern HYV rice varieties and establish high yielding rabi crops at the optimum time. Furthermore, the south central coastal zone (Barisal division) is supplied by large volumes of fresh river water throughout the year. Therefore, the research undertaken in this thesis was designed to evaluate, under good water management, the feasibility of intensifying to high yielding aus-aman-rabi cropping systems in the low salinity coastal zone. A replicated cropping system experiment was conducted for two years at Patuakhali using a short duration modern aus variety (BRRI dhan65), a medium duration modern aman variety (BRRI dhan44), and high yielding/value rabi crops. Performance of the systems was compared for 4 aus sowing dates (20 March, 5 and 20 April, 5 May), 2 rabi crop species (maize – Pacific984, sunflower – Hysun33) and 2 mulch treatments (0, 5 t/ha of rice straw during the rabi crops). The longest total system in-field crop duration was about 330 d. This allowed for an average turn-around time between crops of about 10 d. Annual cropping system rice equivalent yield (REY) ranged from 13.7-20.0 t/ha. The highest REY was for systems with early (20 March and 5 April) aus sowings, at 17-20 t/ha with maize, and 16-20 t/ha with sunflower (2 to 5 times that of current farmer practice). Rabi crop yield was the main determinant of trends in total system rice equivalent yield, which declined as establishment date of the rabi crops was delayed beyond 15 December. All cropping systems were profitable in terms of gross margin, net return and benefit-cost ratio. The most profitable system (with 5 April aus sowing and maize) had a gross margin of Tk. 101,000 per ha, net return Tk. 73,000 per ha and BCR 1.29. While maximum yield and profitability occurred with the first 2 aus sowings, these systems had the shortest turnaround time. Early aus sowing advanced the sowing of all crops and thus reduced the risk of rabi crop damage by pre-monsoon rainfall and cyclones. This work shows that, with good water management, it is possible to implement highly productive and profitable aus-aman-rabi cropping systems in the low salinity coastal zone of Bangladesh.
"

	uri <- "doi:10.7910/DVN/KN56TV"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "IRRI; PSTU",
		publication = "doi:10.1016/j.fcr.2019.01.007",
		project = NA,
		design = "RCBD, 4 reps; aus sowing date main plots (12 m x 10 m), rabi crop x mulch subplots (6 m x 5 m)",
		data_type = "experiment",
		treatment_vars = "planting_date;crop_rotation;rabi_mulch",
		response_vars = "yield;dmy_residue;harvest_index;spike_density",
		notes = NA,
		carob_contributor = NA,
		carob_LLM = "Claude Opus 5.5",
		carob_date = "2026-12-03",
		carob_completion = 75,
		carob_effort = 1.0
	)

	f1 <- ff[basename(ff) == "Yield & yield cont char_Aman 2012.xlsx"]
	f2 <- ff[basename(ff) == "Yield & yield cont char_Aman 2013.xlsx"]
	f3 <- ff[basename(ff) == "Yield & yield cont char_Aus 2013.xlsx"]
	f4 <- ff[basename(ff) == "Yield & yield cont char_Aus 2014.xlsx"]
	f5 <- ff[basename(ff) == "Yield & yield cont char_2012-13.xlsx"]
	f6 <- ff[basename(ff) == "Yield & yield cont char_2013-14.xlsx"]
	f7 <- ff[basename(ff) == "Yield & yield cont char_2012-14.xlsx"]
	f8 <- ff[basename(ff) == "Yield & yield cont char_2013-15.xlsx"]
	f9 <- ff[basename(ff) == "Plant height_Aus 2013.xlsx"]
	f10 <- ff[basename(ff) == "Plant height_Aus 2014.xlsx"]
	f11 <- ff[basename(ff) == "Plant height_Aman 2012.xlsx"]
	f12 <- ff[basename(ff) == "Tiller density_Aus 2013.xlsx"]
	f13 <- ff[basename(ff) == "Tiller density_Aus 2014.xlsx"]
	f14 <- ff[basename(ff) == "Tiller density_Aman 2012.xlsx"]
	f15 <- ff[basename(ff) == "LAI_Aus 2013.xlsx"]
	f16 <- ff[basename(ff) == "LAI_Aus 2014.xlsx"]
	f17 <- ff[basename(ff) == "Biomass_Aus 2013.xlsx"]
	f18 <- ff[basename(ff) == "Biomass_Aus 2014.xlsx"]
	f19 <- ff[basename(ff) == "Biomass_Aman_2012.xlsx"]
	f20 <- ff[basename(ff) == "Biomass_Aman_2013.xlsx"]
	f21 <- ff[basename(ff) == "Biomass_2012-13.xlsx"]
	f22 <- ff[basename(ff) == "Biomass_2013-14.xlsx"]
	f23 <- ff[basename(ff) == "Biomass_2012-14.xlsx"]
	f24 <- ff[basename(ff) == "Biomass_2013-15.xlsx"]
	f25 <- ff[basename(ff) == "LAI_2012-13.xlsx"]
	f26 <- ff[basename(ff) == "LAI_2013-14.xlsx"]
	f27 <- ff[basename(ff) == "Plant height_2012-13.xlsx"]
	f28 <- ff[basename(ff) == "Plant height_2013-14.xlsx"]
	f29 <- ff[basename(ff) == "Plot water depth_Aman 2012.xlsx"]
	f30 <- ff[basename(ff) == "Plot water depth_Aman 2013.xlsx"]
	f31 <- ff[basename(ff) == "Plot water depth_Aus 2013.xlsx"]
	f32 <- ff[basename(ff) == "Plot water depth_Aus 2014.xlsx"]
	f33 <- ff[basename(ff) == "Tensiometer data_2012-13.xlsx"]
	f34 <- ff[basename(ff) == "Tensiometer data_2012-14.xlsx"]
	f35 <- ff[basename(ff) == "Tensiometer data_2013-14.xlsx"]
	f36 <- ff[basename(ff) == "Weather Data_expt site_2012-2014.xlsx"]
	f37 <- ff[basename(ff) == "Longterm Weather 1973-2012.xlsx"]

	# all sheets are read as text without headers (multi-row headers, several blocks per sheet)
	nas <- c("", "***", "****", "*****", "******", "No BMD data", "6.1 1")   # missing-value codes; "6.1 1" is an ambiguous sunshine value (2013)
	r1 <- carobiner::read.excel(f1, col_names=FALSE, col_types="text", na=nas)    # aman 2012 yield and components, per main plot
	r2 <- carobiner::read.excel(f2, col_names=FALSE, col_types="text", na=nas)    # aman 2013 yield and components (blocks by sowing)
	r3 <- carobiner::read.excel(f3, col_names=FALSE, col_types="text", na=nas)    # aus 2013 yield and components
	r4 <- carobiner::read.excel(f4, col_names=FALSE, col_types="text", na=nas)    # aus 2014 yield and components
	r5 <- carobiner::read.excel(f5, col_names=FALSE, col_types="text", na=nas)    # maize 2012-13 per-plant components, yield, stover
	r6 <- carobiner::read.excel(f6, col_names=FALSE, col_types="text", na=nas)    # maize 2013-14 per-plant components, yield, stover
	r7 <- carobiner::read.excel(f7, col_names=FALSE, col_types="text", na=nas)    # sunflower 2012-13 per-head components, yield, stover
	r8 <- carobiner::read.excel(f8, col_names=FALSE, col_types="text", na=nas)    # sunflower 2013-14 per-head components, yield, stover
	r9 <- carobiner::read.excel(f9, col_names=FALSE, col_types="text", na=nas)    # aus 2013 plant height per stage
	r10 <- carobiner::read.excel(f10, col_names=FALSE, col_types="text", na=nas)  # aus 2014 plant height per stage
	r11 <- carobiner::read.excel(f11, col_names=FALSE, col_types="text", na=nas)  # aman 2012 plant height per stage, per main plot
	r12 <- carobiner::read.excel(f12, col_names=FALSE, col_types="text", na=nas)  # aus 2013 tiller density per stage
	r13 <- carobiner::read.excel(f13, col_names=FALSE, col_types="text", na=nas)  # aus 2014 tiller density per stage
	r14 <- carobiner::read.excel(f14, col_names=FALSE, col_types="text", na=nas)  # aman 2012 tiller density per stage, per main plot
	r15 <- carobiner::read.excel(f15, col_names=FALSE, col_types="text", na=nas)  # aus 2013 LAI per stage, first and last sowing
	r16 <- carobiner::read.excel(f16, col_names=FALSE, col_types="text", na=nas)  # aus 2014 LAI per stage, first and last sowing
	r17 <- carobiner::read.excel(f17, col_names=FALSE, col_types="text", na=nas)  # aus 2013 biomass partitioning per stage
	r18 <- carobiner::read.excel(f18, col_names=FALSE, col_types="text", na=nas)  # aus 2014 biomass partitioning per stage
	r19 <- carobiner::read.excel(f19, col_names=FALSE, col_types="text", na=nas)  # aman 2012 biomass partitioning per stage, per main plot
	r20 <- carobiner::read.excel(f20, col_names=FALSE, col_types="text", na=nas)  # aman 2013 biomass per stage (partitioned for sowings 1 and 4)
	r21 <- carobiner::read.excel(f21, col_names=FALSE, col_types="text", na=nas)  # maize 2012-13 biomass partitioning per stage
	r22 <- carobiner::read.excel(f22, col_names=FALSE, col_types="text", na=nas)  # maize 2013-14 biomass partitioning per stage
	r23 <- carobiner::read.excel(f23, col_names=FALSE, col_types="text", na=nas)  # sunflower 2012-13 biomass partitioning per stage
	r24 <- carobiner::read.excel(f24, col_names=FALSE, col_types="text", na=nas)  # sunflower 2013-14 biomass partitioning per stage
	r25 <- carobiner::read.excel(f25, col_names=FALSE, col_types="text", na=nas)  # maize 2012-13 LAI per plant and stage
	r26 <- carobiner::read.excel(f26, col_names=FALSE, col_types="text", na=nas)  # maize 2013-14 LAI per plant and stage
	r27 <- carobiner::read.excel(f27, col_names=FALSE, col_types="text", na=nas)  # maize 2012-13 plant height per plant and stage
	r28 <- carobiner::read.excel(f28, col_names=FALSE, col_types="text", na=nas)  # maize 2013-14 plant height per plant and stage
	r29 <- carobiner::read.excel(f29, col_names=FALSE, col_types="text", na=nas)  # aman 2012 daily field water depth, per main plot
	r30 <- carobiner::read.excel(f30, col_names=FALSE, col_types="text", na=nas)  # aman 2013 daily field water depth, per plot number
	r31 <- carobiner::read.excel(f31, col_names=FALSE, col_types="text", na=nas)  # aus 2013 daily field water depth, per plot number
	r32 <- carobiner::read.excel(f32, col_names=FALSE, col_types="text", na=nas)  # aus 2014 daily field water depth, per plot number
	r33a <- carobiner::read.excel(f33, sheet="S1", col_names=FALSE, col_types="text", na=nas)  # maize 2012-13 tensiometer readings and plot numbers, sowing 1
	r33b <- carobiner::read.excel(f33, sheet="S2", col_names=FALSE, col_types="text", na=nas)  # same, sowing 2
	r33c <- carobiner::read.excel(f33, sheet="S3", col_names=FALSE, col_types="text", na=nas)  # same, sowing 3
	r33d <- carobiner::read.excel(f33, sheet="S4", col_names=FALSE, col_types="text", na=nas)  # same, sowing 4
	r33e <- carobiner::read.excel(f33, sheet="Irrigation+ rainfall", col_names=FALSE, col_types="text", na=nas)  # rabi irrigation and rainfall per treatment, two versions
	r34a <- carobiner::read.excel(f34, sheet="S1", col_names=FALSE, col_types="text", na=nas)  # sunflower 2012-13 tensiometer readings and plot numbers, sowing 1
	r34b <- carobiner::read.excel(f34, sheet="S2", col_names=FALSE, col_types="text", na=nas)  # same, sowing 2
	r34c <- carobiner::read.excel(f34, sheet="S3", col_names=FALSE, col_types="text", na=nas)  # same, sowing 3
	r34d <- carobiner::read.excel(f34, sheet="S4", col_names=FALSE, col_types="text", na=nas)  # same, sowing 4
	r34e <- carobiner::read.excel(f34, sheet="Irrigation+ rainfall", col_names=FALSE, col_types="text", na=nas)  # identical to r33e
	r35a <- carobiner::read.excel(f35, sheet="S1", col_names=FALSE, col_types="text", na=nas)  # maize 2013-14 tensiometer readings, sowing 1
	r35b <- carobiner::read.excel(f35, sheet="S2", col_names=FALSE, col_types="text", na=nas)  # same, sowing 2
	r35c <- carobiner::read.excel(f35, sheet="S3", col_names=FALSE, col_types="text", na=nas)  # same, sowing 3
	r35d <- carobiner::read.excel(f35, sheet="S4", col_names=FALSE, col_types="text", na=nas)  # same, sowing 4
	r35e <- carobiner::read.excel(f35, sheet="Irrigation & rainfall", col_names=FALSE, col_types="text", na=nas)  # rabi irrigation and rainfall per treatment, 2013-14
	r36a <- carobiner::read.excel(f36, sheet="Max. Temp", col_names=FALSE, col_types="text", na=nas)   # daily tmax, BMD Patuakhali, 2012-06 to 2014-08
	r36b <- carobiner::read.excel(f36, sheet="Min. Temp.", col_names=FALSE, col_types="text", na=nas)  # daily tmin, BMD Patuakhali
	r36c <- carobiner::read.excel(f36, sheet="Rainfall", col_names=FALSE, col_types="text", na=nas)    # daily rainfall 2012-04 to 2014-08 (not the BMD series)
	r36d <- carobiner::read.excel(f36, sheet="RH", col_names=FALSE, col_types="text", na=nas)          # daily relative humidity, BMD Patuakhali
	r36e <- carobiner::read.excel(f36, sheet="SH", col_names=FALSE, col_types="text", na=nas)          # daily sunshine hours, BMD Patuakhali
	r36f <- carobiner::read.excel(f36, sheet="Wind", col_names=FALSE, col_types="text", na=nas)        # daily wind speed in knots, then the same in km/h
	r36g <- carobiner::read.excel(f36, sheet="Aman", col_names=FALSE, col_types="text", na=nas)        # monthly summaries, aman seasons
	r36h <- carobiner::read.excel(f36, sheet="AUS", col_names=FALSE, col_types="text", na=nas)         # monthly summaries, aus seasons
	r36i <- carobiner::read.excel(f36, sheet="Rabi", col_names=FALSE, col_types="text", na=nas)        # monthly summaries, rabi seasons
	r36j <- carobiner::read.excel(f36, sheet="Graphs", col_names=FALSE, col_types="text", na=nas)      # monthly summaries, whole period
	r36k <- carobiner::read.excel(f36, sheet="Longterm", col_names=FALSE, col_types="text", na=nas)    # monthly long-term means 1973-2014
	r37a <- carobiner::read.excel(f37, sheet="Max. Temp", col_names=FALSE, col_types="text", na=nas)   # daily tmax, BMD Patuakhali, 1973-2012
	r37b <- carobiner::read.excel(f37, sheet="Min. Temp.", col_names=FALSE, col_types="text", na=nas)  # daily tmin
	r37c <- carobiner::read.excel(f37, sheet="Rainfall", col_names=FALSE, col_types="text", na=nas)    # daily rainfall
	r37d <- carobiner::read.excel(f37, sheet="RH", col_names=FALSE, col_types="text", na=nas)          # daily relative humidity
	r37e <- carobiner::read.excel(f37, sheet="SH", col_names=FALSE, col_types="text", na=nas)          # daily sunshine hours (from 1985)
	r37f <- carobiner::read.excel(f37, sheet="Wind", col_names=FALSE, col_types="text", na=nas)        # daily wind speed, knots
	r37g <- carobiner::read.excel(f37, sheet="Combine", col_names=FALSE, col_types="text", na=nas)     # monthly long-term means
	r37h <- carobiner::read.excel(f37, sheet="Wind (Kmh)", col_names=FALSE, col_types="text", na=nas)  # daily wind speed, Wind x 1.852

## d1 from r1: aman 2012 yield, one record per main plot (rep x sowing; subplots not yet differentiated)
	p1 <- grepl("^R[1-4]D[1-4]$", r1[[1]])
	d1 <- data.frame(
		code = r1[p1, 1],
		spike_density = as.numeric(r1[p1, 2]) * 10000,   # panicles/m2
		spikelet_fertility = as.numeric(r1[p1, 3]),
		spikelets_per_panicle = as.numeric(r1[p1, 4]),
		seed_weight = as.numeric(r1[p1, 5]),             # 1000-grain weight (g, oven dry)
		yield = as.numeric(r1[p1, 6]) * 1000,             # t/ha at 14% moisture
		dmy_residue = as.numeric(r1[p1, 7]),              # straw; labelled t/ha but values are kg/ha
		harvest_index = as.numeric(r1[p1, 8]) * 100,      # given as a fraction
		trial_id = "aman_2012"
	)

## d2 from r2: aman 2013 yield
	p2 <- grepl("^R[1-4][AD][1-4]C[12]M[12]$", r2[[1]])
	d2 <- data.frame(
		code = r2[p2, 1],
		spike_density = as.numeric(r2[p2, 2]) * 10000,   # panicles/m2
		spikelet_fertility = as.numeric(r2[p2, 3]),
		spikelets_per_panicle = as.numeric(r2[p2, 4]),
		yield = as.numeric(r2[p2, 5]) * 1000,             # t/ha at 14% moisture
		seed_weight = as.numeric(r2[p2, 6]),
		dmy_residue = as.numeric(r2[p2, 7]) * 1000,       # straw, t/ha
		harvest_index = as.numeric(r2[p2, 8]),
		trial_id = "aman_2013"
	)

## d3 from r3: aus 2013 yield
	p3 <- grepl("^R[1-4]A[1-4]C[12]M[12]$", r3[[1]])
	d3 <- data.frame(
		code = r3[p3, 1],
		spike_density = as.numeric(r3[p3, 2]) * 10000,
		spikelet_fertility = as.numeric(r3[p3, 3]),
		spikelets_per_panicle = as.numeric(r3[p3, 4]),
		seed_weight = as.numeric(r3[p3, 5]),
		yield = as.numeric(r3[p3, 6]) * 1000,
		dmy_residue = as.numeric(r3[p3, 7]) * 1000,
		harvest_index = as.numeric(r3[p3, 8]),
		trial_id = "aus_2013"
	)

## d4 from r4: aus 2014 yield
	# the yield and 1000-grain weight headers are swapped: values 3.6-4.9 (t/ha, as in paper Table 5) and 18-22 (g)
	p4 <- grepl("^R[1-4]A[1-4]C[12]M[12]$", r4[[1]])
	d4 <- data.frame(
		code = r4[p4, 1],
		spike_density = as.numeric(r4[p4, 2]) * 10000,
		spikelet_fertility = as.numeric(r4[p4, 3]),
		spikelets_per_panicle = as.numeric(r4[p4, 4]),
		yield = as.numeric(r4[p4, 5]) * 1000,             # column headed "1000 GW (g)"
		seed_weight = as.numeric(r4[p4, 6]),              # column headed "Grain Yield (t/ha)"
		dmy_residue = as.numeric(r4[p4, 7]) * 1000,
		harvest_index = as.numeric(r4[p4, 8]),
		trial_id = "aus_2014"
	)

## d5, d6 from r5, r6: maize yield and stover
	# in the rabi sheets the 7th plot of most sowing blocks is labelled R1 instead of R4 (duplicated code)
	fixr4 <- function(x) {
		dup <- duplicated(x)
		x[dup] <- sub("^R1", "R4", x[dup])
		x
	}
	p5 <- grepl("^R[1-4]S[1-4]C1M[12]$", r5[[1]])
	d5 <- data.frame(
		code = fixr4(r5[p5, 1]),
		yield = as.numeric(r5[p5, 76]) * 1000,            # t/ha at 12% moisture
		dmy_residue = as.numeric(r5[p5, 83]),             # "Plot Stover Yield (kg)"; values are kg/ha, from oven-dry subsample
		harvest_index = as.numeric(r5[p5, 86]) * 100,     # given as a fraction
		trial_id = "rabi_2012"
	)
	p6 <- grepl("^R[1-4]S[1-4]C1M[12]$", r6[[1]])
	d6 <- data.frame(
		code = fixr4(r6[p6, 1]),
		yield = as.numeric(r6[p6, 76]) * 1000,
		dmy_residue = as.numeric(r6[p6, 83]),
		harvest_index = as.numeric(r6[p6, 86]) * 100,
		trial_id = "rabi_2013"
	)

## d7, d8 from r7, r8: sunflower yield and stover
	# plot codes in these sheets say C1 (maize); the sheets hold sunflower (head diameter, achenes)
	p7 <- grepl("^R[1-4]S[1-4]C1M[12]$", r7[[1]])
	d7 <- data.frame(
		code = sub("C1", "C2", fixr4(r7[p7, 1])),
		yield = as.numeric(r7[p7, 42]) * 1000,            # t/ha at 9% moisture
		dmy_residue = as.numeric(r7[p7, 49]),             # kg/ha, from oven-dry subsample
		harvest_index = as.numeric(r7[p7, 52]) * 100,
		trial_id = "rabi_2012"
	)
	# fresh weight, subsample and stover columns of r8 are identical to r7 for all 32 plots (copied); stover and HI not used
	p8 <- grepl("^R[1-4]S[1-4]C1M[12]$", r8[[1]])
	d8 <- data.frame(
		code = sub("C1", "C2", fixr4(r8[p8, 1])),
		yield = as.numeric(r8[p8, 42]) * 1000,
		trial_id = "rabi_2013"
	)

## d5long ... d8long from r5 ... r8: per-plant (maize) and per-head (sunflower) yield components at harvest
	stk <- function(code, x, var, mult=1) {
		out <- data.frame(code=rep(code, ncol(x)), sample=rep(seq_len(ncol(x)), each=length(code)))
		out[[var]] <- as.numeric(sub("[./a-z]+$", "", unlist(x))) * mult   # repairs typos such as "22.6y"
		out
	}
	# 16 plants for cobs per plant; 10 cobs for kernels, length and diameter; 3 samples of 100 kernels
	d5long <- carobiner::bindr(
		stk(fixr4(r5[p5, 1]), r5[p5, 2:17], "cobs_per_plant"),
		merge(merge(stk(fixr4(r5[p5, 22]), r5[p5, 23:32], "grains_per_cob"),
			stk(fixr4(r5[p5, 37]), r5[p5, 38:47], "cob_length"), by=c("code", "sample")),
			stk(fixr4(r5[p5, 52]), r5[p5, 53:62], "cob_diameter"), by=c("code", "sample")),
		stk(fixr4(r5[p5, 67]), r5[p5, 68:70], "seed_weight", 10)   # 100-kernel weight x 10
	)
	d5long$trial_id <- "rabi_2012"
	d6long <- carobiner::bindr(
		stk(fixr4(r6[p6, 1]), r6[p6, 2:17], "cobs_per_plant"),
		merge(merge(stk(fixr4(r6[p6, 22]), r6[p6, 23:32], "grains_per_cob"),
			stk(fixr4(r6[p6, 37]), r6[p6, 38:47], "cob_length"), by=c("code", "sample")),
			stk(fixr4(r6[p6, 52]), r6[p6, 53:62], "cob_diameter"), by=c("code", "sample")),
		stk(fixr4(r6[p6, 67]), r6[p6, 68:70], "seed_weight", 10)
	)
	d6long$trial_id <- "rabi_2013"
	# 10 heads: diameter and seed setting % (from the diameter of the unfilled centre); 3 heads: achenes; 3 samples: 1000-achene weight
	d7long <- carobiner::bindr(
		merge(stk(sub("C1", "C2", fixr4(r7[p7, 1])), r7[p7, seq(2, 29, 3)], "head_diameter"),
			stk(sub("C1", "C2", fixr4(r7[p7, 1])), r7[p7, seq(4, 31, 3)], "seed_set"), by=c("code", "sample")),
		stk(sub("C1", "C2", fixr4(r7[p7, 33])), r7[p7, 34:36], "grains_per_head"),
		stk(sub("C1", "C2", fixr4(r7[p7, 33])), r7[p7, 37:39], "seed_weight")
	)
	d7long$trial_id <- "rabi_2012"
	d8long <- carobiner::bindr(
		merge(stk(sub("C1", "C2", fixr4(r8[p8, 1])), r8[p8, seq(2, 29, 3)], "head_diameter"),
			stk(sub("C1", "C2", fixr4(r8[p8, 1])), r8[p8, seq(4, 31, 3)], "seed_set"), by=c("code", "sample")),
		stk(sub("C1", "C2", fixr4(r8[p8, 33])), r8[p8, 34:36], "grains_per_head"),
		stk(sub("C1", "C2", fixr4(r8[p8, 33])), r8[p8, 37:39], "seed_weight")
	)
	d8long$trial_id <- "rabi_2013"
	dyc <- carobiner::bindr(d5long, d6long, d7long, d8long)
	dyc$growth_stage <- "harvest"
	dyc$sample <- NULL

## d9 ... d16 from r9 ... r16: rice plant height, tiller density and LAI per stage
	rst <- c("mid-tillering", "panicle initiation", "flowering", "physiological maturity")
	# aus sheets: blocks of 5 columns side by side (code + MT, PI, FL, PM), one per sowing
	d9 <- do.call(carobiner::bindr, lapply(c(1, 7, 13, 19), function(k) {
		p <- grepl("^R[1-4]A[1-4]C[12]M[12]$", r9[[k]])
		stk(r9[p, k], r9[p, k + 1:4], "plant_height")
	}))
	d9$trial_id <- "aus_2013"
	d10 <- do.call(carobiner::bindr, lapply(c(1, 7, 13, 19), function(k) {
		p <- grepl("^R[1-4]A[1-4]C[12]M[12]$", r10[[k]])
		stk(r10[p, k], r10[p, k + 1:4], "plant_height")
	}))
	d10$trial_id <- "aus_2014"
	p11 <- grepl("^R[1-4]D[1-4]$", r11[[1]])
	d11 <- stk(r11[p11, 1], r11[p11, 2:5], "plant_height")
	d11$trial_id <- "aman_2012"
	# tiller sheets are headed "Plant height (cm)" but hold tillers/m2
	d12 <- do.call(carobiner::bindr, lapply(c(1, 7, 13, 19), function(k) {
		p <- grepl("^R[1-4]A[1-4]C[12]M[12]$", r12[[k]])
		stk(r12[p, k], r12[p, k + 1:4], "tiller_density", 10000)
	}))
	d12$trial_id <- "aus_2013"
	d13 <- do.call(carobiner::bindr, lapply(c(1, 7, 13, 19), function(k) {
		p <- grepl("^R[1-4]A[1-4]C[12]M[12]$", r13[[k]])
		stk(r13[p, k], r13[p, k + 1:4], "tiller_density", 10000)
	}))
	d13$trial_id <- "aus_2014"
	p14 <- grepl("^R[1-4]D[1-4]$", r14[[1]])
	d14 <- stk(r14[p14, 1], r14[p14, 2:5], "tiller_density", 10000)
	d14$trial_id <- "aman_2012"
	# LAI sheets are headed "Plant height (cm)" but hold LAI (0.6-7.5); sowings 1 and 4 only
	d15 <- do.call(carobiner::bindr, lapply(c(1, 7), function(k) {
		p <- grepl("^R[1-4]A[1-4]C[12]M[12]$", r15[[k]])
		stk(r15[p, k], r15[p, k + 1:4], "LAI")
	}))
	d15$trial_id <- "aus_2013"
	d16 <- do.call(carobiner::bindr, lapply(c(1, 7), function(k) {
		p <- grepl("^R[1-4]A[1-4]C[12]M[12]$", r16[[k]])
		stk(r16[p, k], r16[p, k + 1:4], "LAI")
	}))
	d16$trial_id <- "aus_2014"
	dgr <- carobiner::bindr(merge(merge(d9, d12, all=TRUE), d15, all=TRUE), merge(merge(d10, d13, all=TRUE), d16, all=TRUE), merge(d11, d14, all=TRUE))
	dgr$growth_stage <- rst[dgr$sample]
	dgr$sample <- NULL

## d17 ... d20 from r17 ... r20: rice biomass (oven dry, kg/ha) per stage
	p17 <- grepl("^R[1-4]A[1-4]C[12]M[12]$", r17[[1]])
	d17 <- carobiner::bindr(
		data.frame(code=r17[p17, 1], growth_stage=rst[1], dmy_leaves=as.numeric(r17[p17, 2]), dmy_stems=as.numeric(r17[p17, 3]), dmy_total=as.numeric(r17[p17, 4])),
		data.frame(code=r17[p17, 1], growth_stage=rst[2], dmy_leaves=as.numeric(r17[p17, 5]), dmy_stems=as.numeric(r17[p17, 6]), dmy_total=as.numeric(r17[p17, 7])),
		data.frame(code=r17[p17, 1], growth_stage=rst[3], dmy_leaves=as.numeric(r17[p17, 8]), dmy_stems=as.numeric(r17[p17, 9]), dmy_storage=as.numeric(r17[p17, 10]), dmy_total=as.numeric(r17[p17, 11])),
		data.frame(code=r17[p17, 1], growth_stage=rst[4], dmy_leaves=as.numeric(r17[p17, 12]), dmy_dead_leaves=as.numeric(r17[p17, 13]), dmy_stems=as.numeric(r17[p17, 14]), dmy_storage=as.numeric(r17[p17, 15]), dmy_total=as.numeric(r17[p17, 16]))
	)
	d17$trial_id <- "aus_2013"
	p18 <- grepl("^R[1-4]A[1-4]C[12]M[12]$", r18[[1]])
	d18 <- carobiner::bindr(
		data.frame(code=r18[p18, 1], growth_stage=rst[1], dmy_leaves=as.numeric(r18[p18, 2]), dmy_stems=as.numeric(r18[p18, 3]), dmy_total=as.numeric(r18[p18, 4])),
		data.frame(code=r18[p18, 1], growth_stage=rst[2], dmy_leaves=as.numeric(r18[p18, 5]), dmy_stems=as.numeric(r18[p18, 6]), dmy_total=as.numeric(r18[p18, 7])),
		data.frame(code=r18[p18, 1], growth_stage=rst[3], dmy_leaves=as.numeric(r18[p18, 8]), dmy_stems=as.numeric(r18[p18, 9]), dmy_storage=as.numeric(r18[p18, 10]), dmy_total=as.numeric(r18[p18, 11])),
		data.frame(code=r18[p18, 1], growth_stage=rst[4], dmy_leaves=as.numeric(r18[p18, 12]), dmy_dead_leaves=as.numeric(r18[p18, 13]), dmy_stems=as.numeric(r18[p18, 14]), dmy_storage=as.numeric(r18[p18, 15]), dmy_total=as.numeric(r18[p18, 16]))
	)
	d18$trial_id <- "aus_2014"
	# aman 2012: PI and FL values are impossible (FL total up to 760,000 kg/ha); only MT and PM used
	p19 <- grepl("^R[1-4]D[1-4]$", r19[[1]])
	d19 <- carobiner::bindr(
		data.frame(code=r19[p19, 1], growth_stage=rst[1], dmy_leaves=as.numeric(r19[p19, 2]), dmy_stems=as.numeric(r19[p19, 3]), dmy_total=as.numeric(r19[p19, 4])),
		data.frame(code=r19[p19, 1], growth_stage=rst[4], dmy_leaves=as.numeric(r19[p19, 12]), dmy_dead_leaves=as.numeric(r19[p19, 13]), dmy_stems=as.numeric(r19[p19, 14]), dmy_storage=as.numeric(r19[p19, 15]), dmy_total=as.numeric(r19[p19, 16]))
	)
	d19$trial_id <- "aman_2012"
	# aman 2013: sowings 1 and 4 partitioned (16 columns); sowing 2 (code in column 1) and 3 (column 9) totals only
	p20 <- grepl("^R[1-4][AD][14]C[12]M[12]$", r20[[1]])
	p20b <- grepl("^R[1-4]D2C[12]M[12]$", r20[[1]])
	p20c <- grepl("^R[1-4]D3C[12]M[12]$", r20[[9]])
	d20 <- carobiner::bindr(
		data.frame(code=r20[p20, 1], growth_stage=rst[1], dmy_leaves=as.numeric(r20[p20, 2]), dmy_stems=as.numeric(r20[p20, 8]), dmy_total=as.numeric(r20[p20, 14])),
		data.frame(code=r20[p20, 1], growth_stage=rst[2], dmy_leaves=as.numeric(r20[p20, 3]), dmy_stems=as.numeric(r20[p20, 9]), dmy_total=as.numeric(r20[p20, 15])),
		data.frame(code=r20[p20, 1], growth_stage=rst[3], dmy_leaves=as.numeric(r20[p20, 4]), dmy_dead_leaves=as.numeric(r20[p20, 6]), dmy_stems=as.numeric(r20[p20, 10]), dmy_storage=as.numeric(r20[p20, 12]), dmy_total=as.numeric(r20[p20, 16])),
		data.frame(code=r20[p20, 1], growth_stage=rst[4], dmy_leaves=as.numeric(r20[p20, 5]), dmy_dead_leaves=as.numeric(r20[p20, 7]), dmy_stems=as.numeric(r20[p20, 11]), dmy_storage=as.numeric(r20[p20, 13]), dmy_total=as.numeric(r20[p20, 17])),
		stk(r20[p20b, 1], r20[p20b, 2:5], "dmy_total"),
		stk(r20[p20c, 9], r20[p20c, 10:13], "dmy_total")
	)
	d20$growth_stage[is.na(d20$growth_stage)] <- rst[d20$sample[is.na(d20$growth_stage)]]
	d20$sample <- NULL
	d20$trial_id <- "aman_2013"

## d21 ... d24 from r21 ... r24: rabi biomass (oven dry, kg/ha) per stage
	mst <- c("8-10 leaf", "tasselling", "physiological maturity")
	p21 <- grepl("^R[1-4]S[1-4]C1M[12]$", r21[[1]])
	c21 <- fixr4(r21[p21, 1])
	d21 <- carobiner::bindr(
		data.frame(code=c21, growth_stage=mst[1], dmy_leaves=as.numeric(r21[p21, 2]), dmy_stems=as.numeric(r21[p21, 7])),
		data.frame(code=c21, growth_stage=mst[2], dmy_leaves=as.numeric(r21[p21, 3]), dmy_dead_leaves=as.numeric(r21[p21, 5]), dmy_stems=as.numeric(r21[p21, 8]), dmy_storage=as.numeric(r21[p21, 10])),
		data.frame(code=c21, growth_stage=mst[3], dmy_leaves=as.numeric(r21[p21, 4]), dmy_dead_leaves=as.numeric(r21[p21, 6]), dmy_stems=as.numeric(r21[p21, 9]), dmy_storage=as.numeric(r21[p21, 11]))
	)
	d21$trial_id <- "rabi_2012"
	p22 <- grepl("^R[1-4]S[1-4]C1M[12]$", r22[[1]])
	c22 <- fixr4(r22[p22, 1])
	d22 <- carobiner::bindr(
		data.frame(code=c22, growth_stage=mst[1], dmy_leaves=as.numeric(r22[p22, 2]), dmy_stems=as.numeric(r22[p22, 7])),
		data.frame(code=c22, growth_stage=mst[2], dmy_leaves=as.numeric(r22[p22, 3]), dmy_dead_leaves=as.numeric(r22[p22, 5]), dmy_stems=as.numeric(r22[p22, 8]), dmy_storage=as.numeric(r22[p22, 10])),
		data.frame(code=c22, growth_stage=mst[3], dmy_leaves=as.numeric(r22[p22, 4]), dmy_dead_leaves=as.numeric(r22[p22, 6]), dmy_stems=as.numeric(r22[p22, 9]), dmy_storage=as.numeric(r22[p22, 11]))
	)
	d22$trial_id <- "rabi_2013"
	sst <- c("8-10 leaf", "flower bud initiation", "flowering", "physiological maturity")
	p23 <- grepl("^R[1-4]S[1-4]C2M[12]$", r23[[1]])
	c23 <- fixr4(r23[p23, 1])
	d23 <- carobiner::bindr(
		data.frame(code=c23, growth_stage=sst[1], dmy_leaves=as.numeric(r23[p23, 2]), dmy_stems=as.numeric(r23[p23, 8])),
		data.frame(code=c23, growth_stage=sst[2], dmy_leaves=as.numeric(r23[p23, 3]), dmy_stems=as.numeric(r23[p23, 9])),
		data.frame(code=c23, growth_stage=sst[3], dmy_leaves=as.numeric(r23[p23, 4]), dmy_dead_leaves=as.numeric(r23[p23, 6]), dmy_stems=as.numeric(r23[p23, 10]), dmy_storage=as.numeric(r23[p23, 12])),
		data.frame(code=c23, growth_stage=sst[4], dmy_leaves=as.numeric(r23[p23, 5]), dmy_dead_leaves=as.numeric(r23[p23, 7]), dmy_stems=as.numeric(r23[p23, 11]), dmy_storage=as.numeric(r23[p23, 13]))
	)
	d23$trial_id <- "rabi_2012"
	p24 <- grepl("^R[1-4]S[1-4]C2M[12]$", r24[[1]])
	c24 <- fixr4(r24[p24, 1])
	d24 <- carobiner::bindr(
		data.frame(code=c24, growth_stage=sst[1], dmy_leaves=as.numeric(r24[p24, 2]), dmy_stems=as.numeric(r24[p24, 8])),
		data.frame(code=c24, growth_stage=sst[2], dmy_leaves=as.numeric(r24[p24, 3]), dmy_stems=as.numeric(r24[p24, 9])),
		data.frame(code=c24, growth_stage=sst[3], dmy_leaves=as.numeric(r24[p24, 4]), dmy_dead_leaves=as.numeric(r24[p24, 6]), dmy_stems=as.numeric(r24[p24, 10]), dmy_storage=as.numeric(r24[p24, 12])),
		data.frame(code=c24, growth_stage=sst[4], dmy_leaves=as.numeric(r24[p24, 5]), dmy_dead_leaves=as.numeric(r24[p24, 7]), dmy_stems=as.numeric(r24[p24, 11]), dmy_storage=as.numeric(r24[p24, 13]))
	)
	d24$trial_id <- "rabi_2013"
	dbm <- carobiner::bindr(d17, d18, d19, d20, d21, d22, d23, d24)

## d25 ... d28 from r25 ... r28: maize LAI (4 plants) and plant height (6 or 10 plants) per stage
	d25 <- do.call(carobiner::bindr, lapply(1:3, function(k) {
		cc <- 6 * (k - 1) + 1
		p <- grepl("^R[1-4]S[1-4]C1M[12]$", r25[[cc]])
		out <- stk(fixr4(r25[p, cc]), r25[p, cc + 1:4], "LAI")
		out$growth_stage <- mst[k]
		out
	}))
	d25$trial_id <- "rabi_2012"
	d26 <- do.call(carobiner::bindr, lapply(1:3, function(k) {
		cc <- 6 * (k - 1) + 1
		p <- grepl("^R[1-4]S[1-4]C1M[12]$", r26[[cc]])
		out <- stk(fixr4(r26[p, cc]), r26[p, cc + 1:4], "LAI")
		out$growth_stage <- mst[k]
		out
	}))
	d26$trial_id <- "rabi_2013"
	# height codes lack the crop (R1S1M1); blocks: 8-10 leaf (6 plants), tasselling (6), PM (10)
	p27a <- grepl("^R[1-4]S[1-4]M[12]$", r27[[1]])
	p27b <- grepl("^R[1-4]S[1-4]M[12]$", r27[[9]])
	p27c <- grepl("^R[1-4]S[1-4]M[12]$", r27[[17]])
	d27 <- carobiner::bindr(
		cbind(stk(r27[p27a, 1], r27[p27a, 2:7], "plant_height"), growth_stage=mst[1]),
		cbind(stk(r27[p27b, 9], r27[p27b, 10:15], "plant_height"), growth_stage=mst[2]),
		cbind(stk(r27[p27c, 17], r27[p27c, 18:27], "plant_height"), growth_stage=mst[3])
	)
	d27$trial_id <- "rabi_2012"
	p28a <- grepl("^R[1-4]S[1-4]M[12]$", r28[[1]])
	p28b <- grepl("^R[1-4]S[1-4]M[12]$", r28[[9]])
	p28c <- grepl("^R[1-4]S[1-4]M[12]$", r28[[17]])
	d28 <- carobiner::bindr(
		cbind(stk(r28[p28a, 1], r28[p28a, 2:7], "plant_height"), growth_stage=mst[1]),
		cbind(stk(r28[p28b, 9], r28[p28b, 10:15], "plant_height"), growth_stage=mst[2]),
		cbind(stk(r28[p28c, 17], r28[p28c, 18:27], "plant_height"), growth_stage=mst[3])
	)
	d28$trial_id <- "rabi_2013"
	dmz <- carobiner::bindr(d25, d26, d27, d28)
	dmz$code <- sub("S([1-4])M", "S\\1C1M", dmz$code)
	dmz$sample <- NULL

## d33 from r33a-d (maize) and r34a-d (sunflower): physical plot numbers of the subplots, used to key the water depth data
	tsh <- list(r33a, r33b, r33c, r33d, r34a, r34b, r34c, r34d)
	d33 <- do.call(carobiner::bindr, lapply(1:8, function(k) {
		r <- tsh[[k]]
		lab <- grepl("\\(C[12]M[12]\\)", r[[1]])
		trt <- sub(".*\\((C[12]M[12])\\).*", "\\1", r[[1]][lab])[cumsum(lab)]
		p <- grepl("^[1-4]$", r[[2]]) & grepl("^[0-9]+$", r[[3]])
		data.frame(code=paste0("R", r[p, 2], "S", (k - 1) %% 4 + 1, trt[p]), rep=as.integer(r[p, 2]), sowing=(k - 1) %% 4 + 1, plot_no=as.integer(r[p, 3]))
	}))
	# plot numbers that disagree with the plot sets of the water depth sheets, resolved by elimination within the main plot
	r2s4 <- d33$rep == 2 & d33$sowing == 4
	d33$plot_no[r2s4 & d33$plot_no == 48] <- 28   # R2S4 plots are 21, 22, 27, 28
	r3s4 <- d33$rep == 3 & d33$sowing == 4
	d33$plot_no[r3s4 & d33$plot_no == 57] <- 47   # R3S4 plots are 33, 34, 47, 48; 57 and 58 belong to R4S4
	d33$plot_no[r3s4 & d33$plot_no == 58] <- 48
	r4s1 <- d33$rep == 4 & d33$sowing == 1
	d33 <- d33[!(r4s1 & d33$plot_no == 49), ]   # second plot listed for one R4S1 subplot; 49 is in R4S2
	d33 <- unique(d33)   # maize and sunflower sheets list the same plots

## d29 ... d32 from r29 ... r32: daily field water depth (cm, read at 9 am) from transplanting
	# date rows carry wrong years; dates are rebuilt as transplanting date + column offset
	wdp <- function(r, trial, byplot) {
		j <- which(r[[3]] == "DAT")
		do.call(carobiner::bindr, lapply(seq_along(j), function(k) {
			dt <- unlist(r[j[k] + 1, ])
			cols <- which(!is.na(dt))
			cols <- cols[cols > 3]
			rows <- (j[k] + 2):(j[k] + ifelse(byplot, 17, 5))
			data.frame(
				trial_id = trial, sowing = k,
				rep = rep(sub("R", "", r[rows, 2]), length(cols)),
				plot_no = if (byplot) rep(as.integer(r[rows, 3]), length(cols)) else NA,
				DAT = rep(cols - min(cols), each=length(rows)),
				field_water_depth = as.numeric(sub("[./]+$", "", unlist(r[rows, cols])))   # repairs "22.8/" and "12.2."
			)
		}))
	}
	d29 <- wdp(r29, "aman_2012", FALSE)
	d30 <- wdp(r30, "aman_2013", TRUE)
	d31 <- wdp(r31, "aus_2013", TRUE)
	d32 <- wdp(r32, "aus_2014", TRUE)

## d33e, d35e from r33e and r35e: rabi irrigation and in-season rainfall (mm) per treatment
	# r33e has two tables for 2012-13 (left: 25.7, ... mm; right, with totals: 76.7, ... mm) and r35e a later
	# version of its 2013-14 table; the versions with totals are used
	p33e <- grepl("^C[12]M[01]$", r33e[[19]])
	d33e <- data.frame(
		trial_id = "rabi_2012",
		sowing = rep(1:4, each=4),
		cm = r33e[p33e, 19],
		irrigation_amount = as.numeric(r33e[p33e, 20]),
		rain = as.numeric(r33e[p33e, 21])
	)
	p35e <- grepl("^C[12]M[01]$", r35e[[2]])
	d35e <- data.frame(
		trial_id = "rabi_2013",
		sowing = rep(1:4, each=4),
		cm = r35e[p35e, 2],
		irrigation_amount = as.numeric(r35e[p35e, 3]),
		rain = as.numeric(r35e[p35e, 4])
	)

## d36, d37 from r36a-f and r37a-f: daily weather
	# sheets: year, month, days 1-31 in columns 3-33; the month column of r36c holds Excel dates
	wday <- function(r, var, mult=1) {
		p <- grepl("^[0-9]{4}$", r[[1]]) & !is.na(r[[2]])
		m <- as.numeric(r[p, 2])
		mdate <- as.Date(ifelse(m > 12, m, NA), origin="1899-12-30")
		yr <- ifelse(m > 12, format(mdate, "%Y"), r[p, 1])
		mo <- ifelse(m > 12, format(mdate, "%m"), m)
		out <- data.frame(
			date = as.Date(paste(rep(yr, 31), rep(mo, 31), rep(1:31, each=sum(p)), sep="-"), optional=TRUE),
			value = as.numeric(unlist(r[p, 3:33])) * mult
		)
		names(out)[2] <- var
		out[!is.na(out$date), ]
	}
	# r36f: knots, followed by a second block in km/h (knots x 1.852); only the first block is used
	r36fk <- r36f[seq_len(which(is.na(r36f[[1]]))[which(is.na(r36f[[1]])) > 5][1] - 1), ]
	d36 <- Reduce(function(a, b) merge(a, b, by="date", all=TRUE), list(
		wday(r36a, "tmax"), wday(r36b, "tmin"), wday(r36d, "rhum"), wday(r36e, "sunshine_duration"), wday(r36fk, "wspd", 0.514444)
	))
	d37 <- Reduce(function(a, b) merge(a, b, by="date", all=TRUE), list(
		wday(r37a, "tmax"), wday(r37b, "tmin"), wday(r37c, "prec"), wday(r37d, "rhum"), wday(r37e, "sunshine_duration"), wday(r37f, "wspd", 0.514444)
	))
	d36c <- wday(r36c, "prec")

## management from the paper (Bhattacharya et al. 2019, sections 2.2-2.3, Tables 1-4)
	dsow <- data.frame(
		trial_id = rep(c("aman_2012", "aman_2013", "aus_2013", "aus_2014", "rabi_2012", "rabi_2013"), each=4),
		sowing = rep(1:4, 6),
		planting_date = as.Date(c(
			"2012-06-20", "2012-07-05", "2012-07-20", "2012-08-05",
			"2013-06-20", "2013-07-05", "2013-07-20", "2013-08-05",
			"2013-03-20", "2013-04-05", "2013-04-20", "2013-05-05",
			"2014-03-20", "2014-04-05", "2014-04-20", "2014-05-05",
			"2012-12-15", "2012-12-20", "2012-12-30", "2013-01-15",   # first two delayed from 30 Nov and 15 Dec (wet soil), Table 4
			"2013-11-30", "2013-12-15", "2013-12-30", "2014-01-15")),
		# in-field duration, transplanting to PM (Table 2; aus from the column of the same year)
		infield = c(113, 113, 111, 109, 112, 108, 102, 96, 77, 79, 78, 76, 77, 77, 76, 73, rep(NA, 8))
	)
	# rabi duration, sowing to PM, per cropping system (Table 2; order A1C1M1, A1C1M2, A1C2M1, A1C2M2, A2C1M1, ...)
	drabi <- data.frame(
		trial_id = rep(c("rabi_2012", "rabi_2013"), each=16),
		treatment = rep(paste0("A", rep(1:4, each=4), "C", rep(c(1, 1, 2, 2), 4), "M", rep(1:2, 8)), 2),
		maturity_days = c(122, 122, 115, 115, 129, 128, 114, 110, 129, 127, 112, 110, 128, 126, 110, 108,
			131, 132, 116, 115, 129, 128, 115, 113, 128, 126, 114, 111, 127, 125, 110, 108)
	)

## build d
	d <- carobiner::bindr(d1, d2, d3, d4, d5, d6, d7, d8)
	d$rep <- as.integer(substr(d$code, 2, 2))
	d$sowing <- as.integer(substr(d$code, 4, 4))
	d$rabi_crop <- ifelse(nchar(d$code) == 8, substr(d$code, 6, 6), NA)
	d$mulch_trt <- ifelse(nchar(d$code) == 8, substr(d$code, 8, 8), NA)
	d$treatment <- ifelse(is.na(d$rabi_crop), paste0("A", d$sowing), paste0("A", d$sowing, "C", d$rabi_crop, "M", d$mulch_trt))
	d$plot_id <- paste0(d$trial_id, "_R", d$rep, d$treatment)
	d <- merge(d, dsow, by=c("trial_id", "sowing"), all.x=TRUE)
	d <- merge(d, drabi, by=c("trial_id", "treatment"), all.x=TRUE)
	d$cm <- paste0("C", d$rabi_crop, "M", ifelse(d$mulch_trt == "1", 1, 0))
	d <- merge(d, carobiner::bindr(d33e, d35e), by=c("trial_id", "sowing", "cm"), all.x=TRUE)

	rice <- grepl("^a", d$trial_id)
	aus <- grepl("^aus", d$trial_id)
	aman <- grepl("^aman", d$trial_id)
	rabi <- grepl("^rabi", d$trial_id)
	maize <- rabi & d$rabi_crop == "1"
	sunfl <- rabi & d$rabi_crop == "2"

	d$crop <- ifelse(rice, "rice", ifelse(maize, "maize", "sunflower"))
	d$variety <- ifelse(aus, "BRRI dhan65", ifelse(aman, "BRRI dhan44", ifelse(maize, "Pacific 984", "Hysun 33")))
	d$variety_type <- ifelse(rabi, "hybrid", NA)
	d$season <- ifelse(aus, "early wet", ifelse(aman, "aman", "rabi"))   # aus = early wet season
	d$crop_rotation <- ifelse(d$rabi_crop == "1", "rice;rice;maize", "rice;rice;sunflower")   # NA for aman 2012
	d$previous_crop <- ifelse(d$trial_id %in% c("aus_2013", "aus_2014"), ifelse(d$rabi_crop == "1", "maize", "sunflower"), ifelse(d$trial_id == "aman_2012", NA, "rice"))
	d$rabi_mulch <- ifelse(d$mulch_trt == "1", 5000, 0)   # rice straw mulch on the rabi crop of the cropping system
	d$mulch <- ifelse(rabi, d$rabi_mulch, NA)
	d$mulch_type <- ifelse(rabi & d$mulch_trt == "1", "straw", NA)   # rice straw

	# rice: seedbed sowing, 21-day-old seedlings transplanted (paper, Fig. 2; transplanting day of the water depth sheets)
	d$transplanting_date <- as.character(d$planting_date + ifelse(rice, 21, NA))
	d$transplanting_days <- ifelse(rice, 21, NA)
	d$maturity_days <- ifelse(rice, 21 + d$infield, d$maturity_days)
	d$harvest_date <- as.character(d$planting_date + d$maturity_days)   # estimated: date of PM from Table 2 durations
	d$planting_date <- as.character(d$planting_date)
	d$planting_method <- ifelse(rice, "transplanting", ifelse(d$trial_id == "rabi_2012", "line sowing", "dibbling"))   # 2012-13 sown in furrows, 2013-14 dibbled into untilled soil
	d$row_spacing <- ifelse(rice, 20, ifelse(maize, 75, 60))
	d$plant_spacing <- ifelse(rice, 20, ifelse(maize, 25, 45))   # rice: hills with 2-3 seedlings
	d$plant_density <- ifelse(maize, 10000 / (0.75 * 0.25), ifelse(sunfl, 10000 / (0.60 * 0.45), NA))   # one plant per hill after thinning (nominal)
	d$seed_rate <- ifelse(maize, 15, ifelse(sunfl, 5, NA))   # rice: 30 kg/ha on the seedbed
	d$seed_treatment <- ifelse(rabi, "carboxin;thiram", NA)   # Provax 200 WP, 3 g/kg seed
	d$land_prep_method <- ifelse(rice, "puddled", ifelse(d$trial_id == "rabi_2012", "tillage", "none"))
	d$land_prep_implement <- ifelse(rice | d$trial_id == "rabi_2012", "2 wheel tractor", NA)   # power tiller

	# fertilizer: rice 100 N, 60 P2O5, 40 K2O, 60 kg gypsum, 10 kg zinc sulphate; maize 253-144-168 + 33 S, 4 Zn, 2 B;
	# sunflower 92-84-90 + 27 S, 2 Zn, 2 B (rabi S and Zn match the gypsum and zinc sulphate amounts of the economics sheets)
	d$fertilizer_type <- "urea;TSP;KCl;gypsum;ZnSO4"
	d$N_fertilizer <- ifelse(rice, 100, ifelse(maize, 253, 92))
	d$P_fertilizer <- ifelse(rice, 60, ifelse(maize, 144, 84)) / 2.29
	d$K_fertilizer <- ifelse(rice, 40, ifelse(maize, 168, 90)) / 1.2051
	d$S_fertilizer <- ifelse(rice, 60 * 0.19 + 10 * 0.199, ifelse(maize, 33, 27))   # rice: gypsum and ZnSO4 fractions (terminag)
	d$Zn_fertilizer <- ifelse(rice, 10 * 0.405, ifelse(maize, 4, 2))
	d$B_fertilizer <- ifelse(rice, 0, 2)   # rabi: B source not named
	d$N_splits <- ifelse(aman, 4L, ifelse(aus | maize, 3L, 2L))
	d$fertilizer_dap <- ifelse(maize, "0;25;50", ifelse(sunfl, "0;45", NA))   # rice topdressings at 25 DAT, before PI and at heading

	d$herbicide_used <- ifelse(rice, TRUE, NA)
	d$herbicide_product <- ifelse(rice, "pyrazosulfuron", NA)   # pyrazosulfuron-ethyl at 125 g/ha (product or a.i. not stated), 3-5 DAT
	d$herbicide_times <- ifelse(rice, 1L, NA)
	d$weeding_times <- ifelse(rabi, 2L, NA)   # hand weeding 20-25 and 40-50 DAE; rice weeded "as needed"
	d$irrigated <- ifelse(rabi | (aus & d$sowing == 1), TRUE, FALSE)   # rice rainfed except 20 March aus (irrigated for puddling and transplanting)
	d$irrigation_source <- ifelse(d$irrigated, "canal", NA)
	d$irrigation_method <- ifelse(rabi, "manual", NA)   # hand-held hose; scheduled by tensiometer (50 kPa maize, 70 kPa sunflower)
	d$submergence <- ifelse(d$trial_id == "aman_2012", TRUE, ifelse(d$trial_id %in% c("aman_2013", "aus_2014") | (d$trial_id == "aus_2013" & d$sowing == 3), FALSE, ifelse(d$trial_id == "aus_2013", TRUE, NA)))
	d$disease <- ifelse(d$trial_id == "aman_2012" & d$sowing <= 2, "blast", NA)   # leaf blast outbreak, yield loss in sowings 1 and 2

	d$yield_part <- ifelse(sunfl, "seed", "grain")
	d$yield_moisture <- ifelse(rice, 14, ifelse(maize, 12, 9))
	d$yield_isfresh <- FALSE

	d$country <- "Bangladesh"
	d$adm1 <- "Barisal"
	d$adm2 <- "Patuakhali"
	d$location <- "PSTU research farm, Dumki"
	# paper prints 22°46'38.02"N, 90°38'74.5"E (invalid: 74.5"); read as decimal degrees it is on the PSTU campus
	d$latitude <- 22.4638
	d$longitude <- 90.38745
	d$geo_from_source <- TRUE
	d$elevation <- 3
	d$on_farm <- FALSE   # university research farm
	d$is_survey <- FALSE
	d$plot_area <- ifelse(aman & is.na(d$rabi_crop), 120, 30)   # aman 2012: main plots 12 m x 10 m; subplots 6 m x 5 m
	d$soil_texture <- "silty clay"
	d$soil_bd <- 1.56   # 0-15 cm

	d$code <- d$sowing <- d$rabi_crop <- d$mulch_trt <- d$cm <- d$infield <- NULL

## long table: growth, biomass, yield components and water depth
	dlong <- carobiner::bindr(dyc, dgr, dbm, dmz)
	dlong$code <- sub("^(R[1-4])[ADS]", "\\1A", dlong$code)
	dlong$plot_id <- paste0(dlong$trial_id, "_", dlong$code)
	# rice 1000-grain weight (one value per plot) goes with the rabi per-sample seed weights in the long table
	hasw <- !is.na(d$seed_weight)
	dsw <- data.frame(plot_id=d$plot_id[hasw], growth_stage="harvest", seed_weight=d$seed_weight[hasw])
	dlong <- carobiner::bindr(dlong, dsw)
	d$seed_weight <- NULL
	# sample number within plot and stage (LAI, height and component samples are different plants)
	dlong$order <- as.integer(ave(seq_len(nrow(dlong)), dlong$plot_id, dlong$growth_stage, FUN=seq_along))

	dwd <- carobiner::bindr(d29, d30, d31, d32)
	dwd$rep <- as.integer(dwd$rep)
	dwd <- merge(dwd, d33, by=c("rep", "sowing", "plot_no"), all.x=TRUE)
	byrep <- dwd$trial_id == "aman_2012"
	dwd$code[byrep] <- paste0("R", dwd$rep[byrep], "S", dwd$sowing[byrep])
	# R4S4 subplots are not in the tensiometer sheets, so their plots (55-58) cannot be linked to a record
	dwd <- dwd[!is.na(dwd$code), ]
	dwd <- merge(dwd, dsow[, c("trial_id", "sowing", "planting_date")], by=c("trial_id", "sowing"))
	dwd$date <- as.character(dwd$planting_date + 21 + dwd$DAT)
	dwd$plot_id <- paste0(dwd$trial_id, "_", sub("S", "A", dwd$code))
	dwd <- dwd[, c("plot_id", "date", "field_water_depth")]
	dlong <- carobiner::bindr(dlong, dwd)
	dlong$code <- dlong$trial_id <- NULL

## weather: BMD station (1973-2012 long-term file, 2013-2014 from the experiment file) and on-site rainfall
	# 2012-06 to 2012-12 is in both BMD files (identical); taken from the long-term file
	bmd <- carobiner::bindr(d37, d36[d36$date >= as.Date("2013-01-01"), ])
	bmd$station_name <- "BMD Patuakhali"
	bmd$latitude <- 22 + 20/60     # 22°20'N, 90°20'E (weather file header), 18 km SW of the site
	bmd$longitude <- 90 + 20/60
	d36c$station_name <- "experimental site"   # rain gauge at the site (paper 2.4.4); values differ from the BMD series
	d36c$latitude <- 22.4638
	d36c$longitude <- 90.38745
	wth <- carobiner::bindr(bmd, d36c)
	wth$date <- as.character(wth$date)
	wth$country <- "Bangladesh"
	wth$geo_from_source <- TRUE

	carobiner::write_files(path, meta, d, long=dlong, wth=wth)
}
