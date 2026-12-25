# Example_Walkthrough

## Introduction

In this walkthrough, we will go through the various use cases of
TangledFeatures and how it outperforms traditional feature selection
methods. We will also compare the raw accuracy of the package to other
methods including standard black box approaches.

TangledFeatures relies on the dataset input to be correct. If there are
categorical features please ensure that it is input as a factor. If done
correctly, the package will identify the correct correlation based
relationships between the variables.

In this example, we will be using the Boston housing prices data set.
There has been some cleaning beforehand so that all the variables are in
the correct orientation.

## Getting Started

TangledFeatures primarily relies on ggplot2 for visualization,
data.table for data manipulation, correlation for various correlation
methods and ranger for its Random Forest implementation. There are a few
other packages used to run certain features.

``` r

options(warn=-1)

suppressMessages(suppressWarnings(library(ranger)))
suppressMessages(suppressWarnings(library(igraph)))
suppressMessages(suppressWarnings(library(correlation)))
suppressMessages(suppressWarnings(library(data.table)))
suppressMessages(suppressWarnings(library(fastDummies)))
suppressMessages(suppressWarnings(library(ggplot2)))

suppressMessages(suppressWarnings(library(randomForest)))
suppressMessages(suppressWarnings(library(glmnet)))
suppressMessages(suppressWarnings(library(caret)))
suppressMessages(suppressWarnings(library(broom)))
suppressMessages(suppressWarnings(library(broom.mixed)))
suppressMessages(suppressWarnings(library(jtools)))
```

## Loading the Data

To read the data we can use the simple:

``` r

data <- TangledFeatures::Housing_Prices_dataset
data <- data[,-1]
```

Let’s call the package’s data cleaning function. It sets dummy columns,
cleans NAs and a host of other functions. You can check the ‘Data
Cleaning’ tab for further information. We also need to define the
dependent variable.

``` r

Data <- TangledFeatures::DataCleaning(Data = data, Y_var = 'SalePrice')
```

Let’s see the new columns

``` r

colnames(Data$Cleaned_Data)
#>   [1] "ms_sub_class"            "lot_frontage"           
#>   [3] "lot_area"                "overall_qual"           
#>   [5] "overall_cond"            "year_built"             
#>   [7] "year_remod_add"          "mas_vnr_area"           
#>   [9] "bsmt_fin_sf1"            "bsmt_fin_sf2"           
#>  [11] "bsmt_unf_sf"             "total_bsmt_sf"          
#>  [13] "x1st_flr_sf"             "x2nd_flr_sf"            
#>  [15] "low_qual_fin_sf"         "gr_liv_area"            
#>  [17] "bsmt_full_bath"          "bsmt_half_bath"         
#>  [19] "full_bath"               "half_bath"              
#>  [21] "bedroom_abv_gr"          "kitchen_abv_gr"         
#>  [23] "tot_rms_abv_grd"         "fireplaces"             
#>  [25] "garage_yr_blt"           "garage_cars"            
#>  [27] "garage_area"             "wood_deck_sf"           
#>  [29] "open_porch_sf"           "enclosed_porch"         
#>  [31] "x3ssn_porch"             "screen_porch"           
#>  [33] "pool_area"               "misc_val"               
#>  [35] "mo_sold"                 "yr_sold"                
#>  [37] "sale_price"              "ms_zoning_c_all"        
#>  [39] "ms_zoning_fv"            "ms_zoning_rh"           
#>  [41] "ms_zoning_rl"            "ms_zoning_rm"           
#>  [43] "street_grvl"             "street_pave"            
#>  [45] "alley_0"                 "alley_grvl"             
#>  [47] "alley_pave"              "lot_shape_ir1"          
#>  [49] "lot_shape_ir2"           "lot_shape_ir3"          
#>  [51] "lot_shape_reg"           "land_contour_bnk"       
#>  [53] "land_contour_hls"        "land_contour_low"       
#>  [55] "land_contour_lvl"        "utilities_all_pub"      
#>  [57] "utilities_no_se_wa"      "lot_config_corner"      
#>  [59] "lot_config_cul_d_sac"    "lot_config_fr2"         
#>  [61] "lot_config_fr3"          "lot_config_inside"      
#>  [63] "land_slope_gtl"          "land_slope_mod"         
#>  [65] "land_slope_sev"          "neighborhood_blmngtn"   
#>  [67] "neighborhood_blueste"    "neighborhood_br_dale"   
#>  [69] "neighborhood_brk_side"   "neighborhood_clear_cr"  
#>  [71] "neighborhood_collg_cr"   "neighborhood_crawfor"   
#>  [73] "neighborhood_edwards"    "neighborhood_gilbert"   
#>  [75] "neighborhood_idotrr"     "neighborhood_meadow_v"  
#>  [77] "neighborhood_mitchel"    "neighborhood_n_ames"    
#>  [79] "neighborhood_no_ridge"   "neighborhood_n_pk_vill" 
#>  [81] "neighborhood_nridg_ht"   "neighborhood_nw_ames"   
#>  [83] "neighborhood_old_town"   "neighborhood_sawyer"    
#>  [85] "neighborhood_sawyer_w"   "neighborhood_somerst"   
#>  [87] "neighborhood_stone_br"   "neighborhood_swisu"     
#>  [89] "neighborhood_timber"     "neighborhood_veenker"   
#>  [91] "condition1_artery"       "condition1_feedr"       
#>  [93] "condition1_norm"         "condition1_pos_a"       
#>  [95] "condition1_pos_n"        "condition1_rr_ae"       
#>  [97] "condition1_rr_an"        "condition1_rr_ne"       
#>  [99] "condition1_rr_nn"        "condition2_artery"      
#> [101] "condition2_feedr"        "condition2_norm"        
#> [103] "condition2_pos_a"        "condition2_pos_n"       
#> [105] "condition2_rr_ae"        "condition2_rr_an"       
#> [107] "condition2_rr_nn"        "bldg_type_1fam"         
#> [109] "bldg_type_2fm_con"       "bldg_type_duplex"       
#> [111] "bldg_type_twnhs"         "bldg_type_twnhs_e"      
#> [113] "house_style_1_5fin"      "house_style_1_5unf"     
#> [115] "house_style_1story"      "house_style_2_5fin"     
#> [117] "house_style_2_5unf"      "house_style_2story"     
#> [119] "house_style_s_foyer"     "house_style_s_lvl"      
#> [121] "roof_style_flat"         "roof_style_gable"       
#> [123] "roof_style_gambrel"      "roof_style_hip"         
#> [125] "roof_style_mansard"      "roof_style_shed"        
#> [127] "roof_matl_cly_tile"      "roof_matl_comp_shg"     
#> [129] "roof_matl_membran"       "roof_matl_metal"        
#> [131] "roof_matl_roll"          "roof_matl_tar_grv"      
#> [133] "roof_matl_wd_shake"      "roof_matl_wd_shngl"     
#> [135] "exterior1st_asb_shng"    "exterior1st_asph_shn"   
#> [137] "exterior1st_brk_comm"    "exterior1st_brk_face"   
#> [139] "exterior1st_c_block"     "exterior1st_cemnt_bd"   
#> [141] "exterior1st_hd_board"    "exterior1st_im_stucc"   
#> [143] "exterior1st_metal_sd"    "exterior1st_plywood"    
#> [145] "exterior1st_stone"       "exterior1st_stucco"     
#> [147] "exterior1st_vinyl_sd"    "exterior1st_wd_sdng"    
#> [149] "exterior1st_wd_shing"    "exterior2nd_asb_shng"   
#> [151] "exterior2nd_asph_shn"    "exterior2nd_brk_cmn"    
#> [153] "exterior2nd_brk_face"    "exterior2nd_c_block"    
#> [155] "exterior2nd_cment_bd"    "exterior2nd_hd_board"   
#> [157] "exterior2nd_im_stucc"    "exterior2nd_metal_sd"   
#> [159] "exterior2nd_other"       "exterior2nd_plywood"    
#> [161] "exterior2nd_stone"       "exterior2nd_stucco"     
#> [163] "exterior2nd_vinyl_sd"    "exterior2nd_wd_sdng"    
#> [165] "exterior2nd_wd_shng"     "mas_vnr_type_0"         
#> [167] "mas_vnr_type_brk_cmn"    "mas_vnr_type_brk_face"  
#> [169] "mas_vnr_type_none"       "mas_vnr_type_stone"     
#> [171] "exter_qual_ex"           "exter_qual_fa"          
#> [173] "exter_qual_gd"           "exter_qual_ta"          
#> [175] "exter_cond_ex"           "exter_cond_fa"          
#> [177] "exter_cond_gd"           "exter_cond_po"          
#> [179] "exter_cond_ta"           "foundation_brk_til"     
#> [181] "foundation_c_block"      "foundation_p_conc"      
#> [183] "foundation_slab"         "foundation_stone"       
#> [185] "foundation_wood"         "bsmt_qual_0"            
#> [187] "bsmt_qual_ex"            "bsmt_qual_fa"           
#> [189] "bsmt_qual_gd"            "bsmt_qual_ta"           
#> [191] "bsmt_cond_0"             "bsmt_cond_fa"           
#> [193] "bsmt_cond_gd"            "bsmt_cond_po"           
#> [195] "bsmt_cond_ta"            "bsmt_exposure_0"        
#> [197] "bsmt_exposure_av"        "bsmt_exposure_gd"       
#> [199] "bsmt_exposure_mn"        "bsmt_exposure_no"       
#> [201] "bsmt_fin_type1_0"        "bsmt_fin_type1_alq"     
#> [203] "bsmt_fin_type1_blq"      "bsmt_fin_type1_glq"     
#> [205] "bsmt_fin_type1_lw_q"     "bsmt_fin_type1_rec"     
#> [207] "bsmt_fin_type1_unf"      "bsmt_fin_type2_0"       
#> [209] "bsmt_fin_type2_alq"      "bsmt_fin_type2_blq"     
#> [211] "bsmt_fin_type2_glq"      "bsmt_fin_type2_lw_q"    
#> [213] "bsmt_fin_type2_rec"      "bsmt_fin_type2_unf"     
#> [215] "heating_floor"           "heating_gas_a"          
#> [217] "heating_gas_w"           "heating_grav"           
#> [219] "heating_oth_w"           "heating_wall"           
#> [221] "heating_qc_ex"           "heating_qc_fa"          
#> [223] "heating_qc_gd"           "heating_qc_po"          
#> [225] "heating_qc_ta"           "central_air_n"          
#> [227] "central_air_y"           "electrical_0"           
#> [229] "electrical_fuse_a"       "electrical_fuse_f"      
#> [231] "electrical_fuse_p"       "electrical_mix"         
#> [233] "electrical_s_brkr"       "kitchen_qual_ex"        
#> [235] "kitchen_qual_fa"         "kitchen_qual_gd"        
#> [237] "kitchen_qual_ta"         "functional_maj1"        
#> [239] "functional_maj2"         "functional_min1"        
#> [241] "functional_min2"         "functional_mod"         
#> [243] "functional_sev"          "functional_typ"         
#> [245] "fireplace_qu_0"          "fireplace_qu_ex"        
#> [247] "fireplace_qu_fa"         "fireplace_qu_gd"        
#> [249] "fireplace_qu_po"         "fireplace_qu_ta"        
#> [251] "garage_type_0"           "garage_type_2types"     
#> [253] "garage_type_attchd"      "garage_type_basment"    
#> [255] "garage_type_built_in"    "garage_type_car_port"   
#> [257] "garage_type_detchd"      "garage_finish_0"        
#> [259] "garage_finish_fin"       "garage_finish_r_fn"     
#> [261] "garage_finish_unf"       "garage_qual_0"          
#> [263] "garage_qual_ex"          "garage_qual_fa"         
#> [265] "garage_qual_gd"          "garage_qual_po"         
#> [267] "garage_qual_ta"          "garage_cond_0"          
#> [269] "garage_cond_ex"          "garage_cond_fa"         
#> [271] "garage_cond_gd"          "garage_cond_po"         
#> [273] "garage_cond_ta"          "paved_drive_n"          
#> [275] "paved_drive_p"           "paved_drive_y"          
#> [277] "pool_qc_0"               "pool_qc_ex"             
#> [279] "pool_qc_fa"              "pool_qc_gd"             
#> [281] "fence_0"                 "fence_gd_prv"           
#> [283] "fence_gd_wo"             "fence_mn_prv"           
#> [285] "fence_mn_ww"             "misc_feature_0"         
#> [287] "misc_feature_gar2"       "misc_feature_othr"      
#> [289] "misc_feature_shed"       "misc_feature_ten_c"     
#> [291] "sale_type_cod"           "sale_type_con"          
#> [293] "sale_type_con_ld"        "sale_type_con_li"       
#> [295] "sale_type_con_lw"        "sale_type_cwd"          
#> [297] "sale_type_new"           "sale_type_oth"          
#> [299] "sale_type_wd"            "sale_condition_abnorml" 
#> [301] "sale_condition_adj_land" "sale_condition_alloca"  
#> [303] "sale_condition_family"   "sale_condition_normal"  
#> [305] "sale_condition_partial"
```

As we can see post cleaning, we have created many new columns.

## Correlation and treating the data

We are able to identify the variable class for each variable and assign
it’s appropriate correlation relationship with other variables. Read
more in the Correlation section.

Let’s call the main package function.

``` r

Results <- TangledFeatures::TangledFeatures(Data = TangledFeatures::Housing_Prices_dataset[,-1], Y_var = 'SalePrice', Focus_variables = list(), corr_cutoff = 0.85, RF_coverage = 0.95,  plot = TRUE, fast_calculation = FALSE)
```

The function returns visualizations and metrics about the correlation as
well as other interesting outputs.

``` r

Heatmap_plot <- Results$Correlation_heatmap
plot(Heatmap_plot)
```

![](Example_Walkthrough_files/figure-html/Correlation%20Heatmap-1.png)

For visualization purposes, we are only working with the top 20
variables. We can take the various relationships and visualize them on a
single graph. TangledFeatures also returns the variables as well as the
correlation metric used between them.

From the graph we can broadly see that there are two clusters of
interrelated variables, basement related variables and garage related
variables. Additionally there are smaller clusters.

``` r

Igraph_plot <- Results$Graph_plot
plot(Igraph_plot)
```

![](Example_Walkthrough_files/figure-html/Correlation%20Graph-1.png)

TangledFeatures uses graph theory algorithms to define clusters of
interrelated variables. From the network plot we can see the two
clusters that we observed in the heatmap, as well as a few other
clusters.

Let’s see the correlation between the sales price and the other
variables. We are plotting only significant correlations above 0.4 and
below -0.4 for space.

``` r


cor_df <- as.data.frame(sort(cor(Data$Cleaned_Data)[,37]))
cor_df$Correlation <- cor_df[,1] 
cor_df <- cor_df[c(-1)]
cor_df$Variable <- rownames(cor_df) 
rownames(cor_df) <- NULL


cor_df_subset <- cor_df[abs(cor_df$Correlation) > 0.4,]
cor_df_subset <- cor_df_subset[order(-cor_df_subset$Correlation), ]
rownames(cor_df_subset) <- NULL
cor_df_subset$Variable <- as.factor(cor_df_subset$Variable)

p <- ggplot(data = cor_df_subset, aes(x = Correlation, y = Variable)) +
            geom_bar(stat="identity") +
            scale_y_discrete(limits = cor_df_subset$Variable)

plot(p)
```

![](Example_Walkthrough_files/figure-html/Correlation%20Vs%20Sales-1.png)

Although simple correlation is of course not indicative of a variable’s
behavior in a linear model, this is a good starting place to see the
relationships. Both garage and basement variables have both positive and
negative relationships on the dependent variable. Let’s observe the
positive relationship of Garage Area and the Sale price.

## Features selected by TangledFeatures

``` r

TangledFeatures_variables <- Results$Final_Variables
```

Let us input the given features into a linear model and observe the
behavior

``` r

# TangledFeatures keeps categorical features whole, so this model uses the data without dummy columns
Data_whole <- TangledFeatures::DataCleaning(Data = data, Y_var = 'SalePrice', dummies = FALSE)

formula_TangledFeatures <- as.formula(paste(paste("sale_price", '~'), paste(TangledFeatures_variables, collapse = "+")))
lm_TangledFeatures <- lm(formula_TangledFeatures, data = Data_whole$Cleaned_Data)

summary(lm_TangledFeatures)
#> 
#> Call:
#> lm(formula = formula_TangledFeatures, data = Data_whole$Cleaned_Data)
#> 
#> Residuals:
#>     Min      1Q  Median      3Q     Max 
#> -377765  -11649     405   11621  235234 
#> 
#> Coefficients: (1 not defined because of singularities)
#>                       Estimate Std. Error t value Pr(>|t|)    
#> (Intercept)         -1.441e+05  1.244e+05  -1.158 0.246932    
#> overall_qual         1.047e+04  1.160e+03   9.024  < 2e-16 ***
#> gr_liv_area          1.922e+01  1.776e+01   1.083 0.279215    
#> neighborhoodBlueste -1.407e+04  2.302e+04  -0.611 0.541263    
#> neighborhoodBrDale  -7.194e+03  1.155e+04  -0.623 0.533656    
#> neighborhoodBrkSide -1.173e+04  9.604e+03  -1.222 0.221977    
#> neighborhoodClearCr  3.368e+03  1.036e+04   0.325 0.745073    
#> neighborhoodCollgCr  7.826e+02  8.307e+03   0.094 0.924961    
#> neighborhoodCrawfor  8.758e+03  9.469e+03   0.925 0.355175    
#> neighborhoodEdwards -2.076e+04  9.015e+03  -2.303 0.021415 *  
#> neighborhoodGilbert -4.150e+03  8.748e+03  -0.474 0.635283    
#> neighborhoodIDOTRR  -2.468e+04  1.012e+04  -2.439 0.014852 *  
#> neighborhoodMeadowV -7.649e+03  1.244e+04  -0.615 0.538653    
#> neighborhoodMitchel -1.535e+04  9.334e+03  -1.645 0.100277    
#> neighborhoodNAmes   -1.391e+04  8.810e+03  -1.579 0.114524    
#> neighborhoodNoRidge  5.454e+04  9.652e+03   5.650 1.94e-08 ***
#> neighborhoodNPkVill -1.187e+04  1.345e+04  -0.883 0.377478    
#> neighborhoodNridgHt  2.874e+04  8.620e+03   3.334 0.000878 ***
#> neighborhoodNWAmes  -1.687e+04  9.088e+03  -1.856 0.063652 .  
#> neighborhoodOldTown -2.759e+04  9.094e+03  -3.034 0.002462 ** 
#> neighborhoodSawyer  -1.306e+04  9.274e+03  -1.408 0.159261    
#> neighborhoodSawyerW -4.590e+03  9.025e+03  -0.509 0.611089    
#> neighborhoodSomerst  1.336e+04  8.461e+03   1.580 0.114446    
#> neighborhoodStoneBr  5.000e+04  9.877e+03   5.062 4.71e-07 ***
#> neighborhoodSWISU   -1.987e+04  1.082e+04  -1.836 0.066607 .  
#> neighborhoodTimber   2.658e+01  9.455e+03   0.003 0.997758    
#> neighborhoodVeenker  1.973e+04  1.235e+04   1.597 0.110459    
#> total_bsmt_sf        1.062e+01  6.985e+00   1.520 0.128631    
#> x1st_flr_sf          2.344e+01  1.848e+01   1.268 0.204861    
#> garage_cars          1.396e+04  1.849e+03   7.547 8.02e-14 ***
#> exter_qualFa        -1.565e+04  1.155e+04  -1.355 0.175769    
#> exter_qualGd        -1.974e+04  5.794e+03  -3.406 0.000678 ***
#> exter_qualTA        -2.098e+04  6.416e+03  -3.270 0.001101 ** 
#> x2nd_flr_sf          2.376e+01  1.782e+01   1.334 0.182506    
#> kitchen_qualFa      -2.555e+04  7.343e+03  -3.479 0.000519 ***
#> kitchen_qualGd      -2.389e+04  4.284e+03  -5.575 2.97e-08 ***
#> kitchen_qualTA      -2.659e+04  4.815e+03  -5.522 3.99e-08 ***
#> bsmt_fin_sf1        -9.522e-01  5.644e+00  -0.169 0.866054    
#> year_remod_add       8.533e+01  6.326e+01   1.349 0.177581    
#> bsmt_qualEx          4.014e+04  8.751e+03   4.587 4.90e-06 ***
#> bsmt_qualFa          4.140e+03  8.688e+03   0.477 0.633769    
#> bsmt_qualGd          8.261e+03  7.804e+03   1.059 0.289986    
#> bsmt_qualTA          6.383e+03  7.472e+03   0.854 0.393104    
#> garage_yr_blt       -7.373e+00  2.424e+00  -3.042 0.002397 ** 
#> lot_area             4.966e-01  9.292e-02   5.345 1.06e-07 ***
#> fireplace_quEx       1.806e+04  6.903e+03   2.616 0.008985 ** 
#> fireplace_quFa       5.786e+03  5.617e+03   1.030 0.303146    
#> fireplace_quGd       6.845e+03  2.429e+03   2.819 0.004893 ** 
#> fireplace_quPo       4.788e+03  6.938e+03   0.690 0.490186    
#> fireplace_quTA       5.430e+03  2.582e+03   2.104 0.035600 *  
#> tot_rms_abv_grd      1.709e+03  1.075e+03   1.589 0.112208    
#> overall_cond         5.564e+03  9.078e+02   6.129 1.15e-09 ***
#> full_bath            5.688e+03  2.360e+03   2.410 0.016066 *  
#> ms_sub_class        -1.972e+02  2.514e+01  -7.844 8.63e-15 ***
#> bsmt_unf_sf         -8.835e+00  5.784e+00  -1.527 0.126888    
#> exterior1stAsphShn  -6.864e+03  3.148e+04  -0.218 0.827437    
#> exterior1stBrkComm  -7.685e+03  2.278e+04  -0.337 0.735939    
#> exterior1stBrkFace   1.736e+04  8.283e+03   2.095 0.036323 *  
#> exterior1stCBlock   -4.594e+03  3.243e+04  -0.142 0.887344    
#> exterior1stCemntBd   2.910e+03  8.715e+03   0.334 0.738552    
#> exterior1stHdBoard  -4.754e+02  7.447e+03  -0.064 0.949109    
#> exterior1stImStucc  -4.143e+04  3.186e+04  -1.301 0.193588    
#> exterior1stMetalSd   1.081e+03  7.199e+03   0.150 0.880687    
#> exterior1stPlywood   3.032e+03  7.819e+03   0.388 0.698233    
#> exterior1stStone    -1.824e+04  2.345e+04  -0.778 0.436792    
#> exterior1stStucco   -1.434e+04  9.218e+03  -1.556 0.119981    
#> exterior1stVinylSd   3.530e+03  7.339e+03   0.481 0.630627    
#> exterior1stWd Sdng  -9.191e+02  7.217e+03  -0.127 0.898672    
#> exterior1stWdShing  -4.454e+03  9.172e+03  -0.486 0.627304    
#> bsmt_fin_type1ALQ    9.429e+03  3.459e+03   2.726 0.006492 ** 
#> bsmt_fin_type1BLQ    9.583e+03  3.637e+03   2.635 0.008510 ** 
#> bsmt_fin_type1GLQ    1.365e+04  3.231e+03   4.224 2.56e-05 ***
#> bsmt_fin_type1LwQ    9.885e+02  4.412e+03   0.224 0.822777    
#> bsmt_fin_type1Rec    5.291e+03  3.691e+03   1.434 0.151937    
#> bsmt_fin_type1Unf           NA         NA      NA       NA    
#> bedroom_abv_gr      -2.918e+03  1.591e+03  -1.834 0.066858 .  
#> ---
#> Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
#> 
#> Residual standard error: 29950 on 1385 degrees of freedom
#> Multiple R-squared:  0.8651, Adjusted R-squared:  0.8579 
#> F-statistic:   120 on 74 and 1385 DF,  p-value: < 2.2e-16
```

The features selected all seem to indicate significance and more
importantly agree with the findings from our correlation analysis.

## Let’s see what simple Lasso gives

``` r

library(caret)
library(glmnet)

control = caret::trainControl(method = "cv",number=5)

set.seed(849)
lasso_caret <- caret::train(x = Data$Cleaned_Data[ , -c("sale_price")], y = Data$Cleaned_Data$sale_price, method = "glmnet",
                trControl=control, preProc = c("center","scale"),
                tuneGrid = expand.grid(alpha = 1,
                                       lambda = 0))

lasso_coef <- coef(lasso_caret$finalModel,lasso_caret$bestTune$lambda)
```

Let’s run a linear model with the variables we get from lasso

``` r

lasso_coef <- as.data.frame(as.matrix(lasso_coef))
lasso_coef$Var_names <- rownames(lasso_coef) 

# Column 1 holds the coefficients. Its name depends on the glmnet version
lasso_variables <- lasso_coef[which(lasso_coef[, 1] > 0),]$Var_names

formula_lasso <- as.formula(paste(paste("sale_price", '~'), paste(lasso_variables[-1], collapse = "+")))
lm_lasso <- lm(formula_lasso, data = Data$Cleaned_Data)

summary(lm_lasso)
#> 
#> Call:
#> lm(formula = formula_lasso, data = Data$Cleaned_Data)
#> 
#> Residuals:
#>     Min      1Q  Median      3Q     Max 
#> -310198  -11118     317   10745  244226 
#> 
#> Coefficients: (1 not defined because of singularities)
#>                           Estimate Std. Error t value Pr(>|t|)    
#> (Intercept)             -1.509e+06  1.854e+05  -8.139 9.13e-16 ***
#> lot_frontage            -1.579e+01  2.467e+01  -0.640 0.522300    
#> lot_area                 4.065e-01  9.303e-02   4.369 1.34e-05 ***
#> overall_qual             7.667e+03  1.067e+03   7.188 1.10e-12 ***
#> overall_cond             5.289e+03  9.228e+02   5.732 1.23e-08 ***
#> year_built               2.940e+02  6.757e+01   4.351 1.46e-05 ***
#> year_remod_add           5.860e+01  5.844e+01   1.003 0.316178    
#> mas_vnr_area             1.144e+01  5.235e+00   2.186 0.028991 *  
#> bsmt_fin_sf1             6.026e+00  2.861e+00   2.106 0.035392 *  
#> bsmt_fin_sf2             5.700e+00  8.844e+00   0.644 0.519372    
#> total_bsmt_sf            5.061e+00  4.856e+00   1.042 0.297519    
#> x2nd_flr_sf              1.266e+01  6.574e+00   1.926 0.054269 .  
#> gr_liv_area              4.163e+01  5.745e+00   7.247 7.20e-13 ***
#> bsmt_full_bath           6.170e+03  2.071e+03   2.979 0.002941 ** 
#> full_bath                6.795e+03  2.313e+03   2.938 0.003365 ** 
#> half_bath                1.969e+03  2.282e+03   0.863 0.388308    
#> tot_rms_abv_grd          2.009e+03  8.984e+02   2.236 0.025529 *  
#> fireplaces               6.863e+03  2.918e+03   2.352 0.018811 *  
#> garage_cars              8.547e+03  2.398e+03   3.564 0.000379 ***
#> garage_area             -1.065e+00  8.161e+00  -0.131 0.896176    
#> wood_deck_sf             1.232e+01  6.648e+00   1.852 0.064180 .  
#> open_porch_sf           -1.811e+01  1.277e+01  -1.419 0.156201    
#> enclosed_porch           1.627e+01  1.394e+01   1.167 0.243394    
#> x3ssn_porch              3.571e+01  2.506e+01   1.425 0.154341    
#> screen_porch             5.465e+01  1.389e+01   3.935 8.76e-05 ***
#> pool_area                1.119e+03  1.447e+02   7.728 2.15e-14 ***
#> misc_val                -1.224e-01  1.605e+00  -0.076 0.939220    
#> ms_zoning_fv             5.974e+03  7.520e+03   0.794 0.427157    
#> street_pave              2.279e+04  1.289e+04   1.768 0.077276 .  
#> alley_grvl               4.345e+02  4.504e+03   0.096 0.923169    
#> lot_shape_ir2            7.092e+03  4.711e+03   1.506 0.132398    
#> lot_shape_ir3           -2.528e+04  9.433e+03  -2.680 0.007455 ** 
#> land_contour_hls         5.756e+03  4.392e+03   1.311 0.190173    
#> utilities_all_pub        1.965e+04  2.871e+04   0.684 0.493841    
#> lot_config_corner        2.102e+03  1.972e+03   1.066 0.286513    
#> lot_config_cul_d_sac     1.001e+04  3.347e+03   2.990 0.002837 ** 
#> land_slope_mod           3.769e+03  3.990e+03   0.945 0.345002    
#> neighborhood_blmngtn     1.066e+04  7.613e+03   1.400 0.161723    
#> neighborhood_blueste     6.423e+03  2.008e+04   0.320 0.749113    
#> neighborhood_br_dale     1.464e+04  8.025e+03   1.825 0.068262 .  
#> neighborhood_brk_side    1.291e+04  4.376e+03   2.951 0.003226 ** 
#> neighborhood_crawfor     2.695e+04  4.525e+03   5.957 3.29e-09 ***
#> neighborhood_meadow_v    7.378e+03  8.981e+03   0.822 0.411501    
#> neighborhood_no_ridge    5.172e+04  5.214e+03   9.918  < 2e-16 ***
#> neighborhood_n_pk_vill   2.375e+04  9.827e+03   2.417 0.015791 *  
#> neighborhood_nridg_ht    3.932e+04  4.421e+03   8.894  < 2e-16 ***
#> neighborhood_sawyer_w    9.292e+03  3.961e+03   2.346 0.019138 *  
#> neighborhood_somerst     1.784e+04  6.805e+03   2.622 0.008853 ** 
#> neighborhood_stone_br    5.794e+04  6.216e+03   9.322  < 2e-16 ***
#> neighborhood_swisu       2.762e+01  6.126e+03   0.005 0.996403    
#> neighborhood_veenker     1.367e+04  8.897e+03   1.537 0.124622    
#> condition1_norm          1.123e+04  2.588e+03   4.338 1.55e-05 ***
#> condition1_pos_n        -1.034e+04  7.017e+03  -1.473 0.140993    
#> condition1_rr_an         1.313e+04  6.432e+03   2.041 0.041413 *  
#> condition2_artery       -6.706e+03  2.172e+04  -0.309 0.757613    
#> condition2_feedr        -1.034e+04  1.254e+04  -0.825 0.409797    
#> condition2_pos_a         7.212e+04  3.505e+04   2.057 0.039853 *  
#> condition2_rr_nn        -4.737e+02  2.004e+04  -0.024 0.981151    
#> bldg_type_1fam           2.587e+04  2.987e+03   8.661  < 2e-16 ***
#> bldg_type_2fm_con        1.130e+04  6.503e+03   1.737 0.082541 .  
#> house_style_1_5unf       1.827e+04  8.787e+03   2.079 0.037764 *  
#> house_style_1story       1.818e+04  3.883e+03   4.683 3.12e-06 ***
#> house_style_s_foyer      9.994e+03  6.149e+03   1.625 0.104311    
#> house_style_s_lvl        4.022e+03  4.968e+03   0.810 0.418351    
#> roof_style_gambrel      -3.923e+03  9.052e+03  -0.433 0.664768    
#> roof_style_mansard       1.031e+04  1.123e+04   0.918 0.358634    
#> roof_style_shed          1.781e+04  2.095e+04   0.850 0.395426    
#> roof_matl_membran        3.117e+04  2.936e+04   1.062 0.288491    
#> roof_matl_metal          1.207e+04  2.801e+04   0.431 0.666685    
#> roof_matl_tar_grv       -2.500e+04  9.557e+03  -2.616 0.008997 ** 
#> roof_matl_wd_shngl       7.739e+04  1.215e+04   6.367 2.65e-10 ***
#> exterior1st_asb_shng     2.119e+03  6.888e+03   0.308 0.758432    
#> exterior1st_brk_comm     1.345e+04  2.086e+04   0.645 0.519242    
#> exterior1st_brk_face     2.134e+04  4.432e+03   4.816 1.63e-06 ***
#> exterior1st_cemnt_bd     6.030e+03  1.670e+04   0.361 0.718044    
#> exterior1st_metal_sd     5.270e+03  2.662e+03   1.980 0.047930 *  
#> exterior1st_stone        9.110e+03  2.089e+04   0.436 0.662884    
#> exterior1st_stucco      -2.987e+03  6.426e+03  -0.465 0.642099    
#> exterior1st_wd_shing    -5.067e+02  5.868e+03  -0.086 0.931197    
#> exterior2nd_asph_shn     4.074e+03  1.665e+04   0.245 0.806727    
#> exterior2nd_cment_bd    -1.187e+03  1.695e+04  -0.070 0.944179    
#> exterior2nd_im_stucc     3.113e+04  9.091e+03   3.424 0.000636 ***
#> exterior2nd_vinyl_sd     7.006e+03  2.495e+03   2.808 0.005063 ** 
#> exterior2nd_wd_sdng      2.688e+03  2.714e+03   0.991 0.322089    
#> mas_vnr_type_stone       5.386e+02  3.090e+03   0.174 0.861665    
#> exter_qual_ex            1.064e+04  5.461e+03   1.949 0.051499 .  
#> exter_qual_fa            5.164e+03  9.327e+03   0.554 0.579897    
#> exter_cond_ex            6.154e+03  1.994e+04   0.309 0.757607    
#> exter_cond_fa            1.477e+03  6.414e+03   0.230 0.817944    
#> exter_cond_po            4.440e+03  2.873e+04   0.155 0.877211    
#> foundation_p_conc        5.506e+02  2.503e+03   0.220 0.825905    
#> foundation_stone         2.786e+03  1.190e+04   0.234 0.814969    
#> bsmt_qual_0              1.147e+03  8.007e+03   0.143 0.886164    
#> bsmt_qual_ex             2.381e+04  3.703e+03   6.430 1.78e-10 ***
#> bsmt_qual_fa             2.108e+03  5.268e+03   0.400 0.689156    
#> bsmt_cond_po             1.424e+04  2.237e+04   0.637 0.524495    
#> bsmt_exposure_av         6.678e+03  2.405e+03   2.777 0.005561 ** 
#> bsmt_exposure_gd         2.208e+04  3.303e+03   6.684 3.42e-11 ***
#> bsmt_fin_type1_0                NA         NA      NA       NA    
#> bsmt_fin_type1_blq       4.574e+03  2.655e+03   1.723 0.085133 .  
#> bsmt_fin_type1_glq       8.074e+03  2.394e+03   3.373 0.000766 ***
#> bsmt_fin_type2_alq       7.793e+03  7.344e+03   1.061 0.288859    
#> bsmt_fin_type2_glq       1.922e+03  9.064e+03   0.212 0.832114    
#> bsmt_fin_type2_unf       1.138e+03  4.006e+03   0.284 0.776338    
#> heating_gas_a           -7.886e+02  6.080e+03  -0.130 0.896822    
#> heating_wall             8.540e+03  1.600e+04   0.534 0.593701    
#> heating_qc_ex            2.803e+03  1.938e+03   1.446 0.148359    
#> heating_qc_fa           -1.468e+03  4.596e+03  -0.319 0.749418    
#> heating_qc_po           -2.025e+04  2.921e+04  -0.693 0.488215    
#> electrical_0             1.251e+04  2.756e+04   0.454 0.650008    
#> electrical_fuse_f        1.609e+02  5.983e+03   0.027 0.978549    
#> kitchen_qual_ex          2.695e+04  3.927e+03   6.864 1.03e-11 ***
#> kitchen_qual_fa          1.321e+03  5.374e+03   0.246 0.805923    
#> functional_min2          6.197e+03  6.088e+03   1.018 0.308957    
#> functional_typ           1.499e+04  3.995e+03   3.752 0.000183 ***
#> fireplace_qu_0           3.011e+03  3.722e+03   0.809 0.418751    
#> fireplace_qu_po          5.372e+03  6.512e+03   0.825 0.409549    
#> garage_type_basment     -3.150e+03  6.975e+03  -0.452 0.651667    
#> garage_type_car_port     4.101e+03  1.004e+04   0.409 0.682881    
#> garage_type_detchd       4.625e+02  2.276e+03   0.203 0.839018    
#> garage_finish_fin        1.316e+03  2.049e+03   0.643 0.520652    
#> garage_qual_ex           2.493e+04  1.687e+04   1.477 0.139791    
#> garage_cond_po          -1.569e+04  1.173e+04  -1.338 0.181209    
#> paved_drive_n           -9.129e+02  3.649e+03  -0.250 0.802481    
#> pool_qc_0                6.558e+05  8.528e+04   7.691 2.84e-14 ***
#> fence_mn_prv             3.334e+03  2.495e+03   1.336 0.181753    
#> misc_feature_othr        6.316e+03  2.040e+04   0.310 0.756858    
#> misc_feature_shed       -2.424e+02  4.419e+03  -0.055 0.956268    
#> sale_type_con            2.969e+04  1.990e+04   1.492 0.135969    
#> sale_type_con_ld         1.186e+04  9.798e+03   1.211 0.226201    
#> sale_type_con_li         6.335e+03  1.238e+04   0.512 0.609017    
#> sale_type_cwd            1.662e+04  1.415e+04   1.174 0.240666    
#> sale_type_new            1.852e+04  4.137e+03   4.476 8.26e-06 ***
#> sale_type_oth            9.190e+03  1.626e+04   0.565 0.572069    
#> sale_condition_adj_land  2.768e+04  1.480e+04   1.871 0.061593 .  
#> sale_condition_alloca   -6.236e+03  9.219e+03  -0.676 0.498848    
#> sale_condition_normal    6.988e+03  2.766e+03   2.527 0.011629 *  
#> ---
#> Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
#> 
#> Residual standard error: 26950 on 1324 degrees of freedom
#> Multiple R-squared:  0.8956, Adjusted R-squared:  0.8849 
#> F-statistic: 84.12 on 135 and 1324 DF,  p-value: < 2.2e-16
```

There are clearly a lot of variables. Most of them are insignificant and
the coefficient direction varies wildly from what we have seen in
correlation. This is a fairly bad model that seems to be significantly
over fitting.

## Let’s see what Random Forest RFE gives

``` r

control <- caret::rfeControl(functions = rfFuncs, 
                      method = "repeatedcv", # repeated cv
                      repeats = 2, # number of repeats
                      number = 2) # number of folds


result_rfe <- caret::rfe(x = Data$Cleaned_Data[ , -c("sale_price")], 
                   y = Data$Cleaned_Data$sale_price, 
                   sizes = c(1:35),
                   rfeControl = control)
result_rfe <- predictors(result_rfe)
```

This is about 10x slower than TangledFeatures. Let’s see the variable
behavior in a linear model.

``` r

formula_rfe <- as.formula(paste(paste("sale_price", '~'), paste(result_rfe, collapse = "+")))
lm_rfe <- lm(formula_rfe, data = Data$Cleaned_Data)

summary(lm_rfe)
#> 
#> Call:
#> lm(formula = formula_rfe, data = Data$Cleaned_Data)
#> 
#> Residuals:
#>     Min      1Q  Median      3Q     Max 
#> -503476  -14497   -1401   13157  269793 
#> 
#> Coefficients: (1 not defined because of singularities)
#>                        Estimate Std. Error t value Pr(>|t|)    
#> (Intercept)          -1.025e+06  1.485e+05  -6.897 7.94e-12 ***
#> gr_liv_area           1.599e+01  1.901e+01   0.841  0.40046    
#> overall_qual          1.567e+04  1.163e+03  13.473  < 2e-16 ***
#> total_bsmt_sf         1.772e+01  6.574e+00   2.696  0.00710 ** 
#> x1st_flr_sf           2.647e+01  1.947e+01   1.360  0.17406    
#> garage_cars           1.636e+04  2.895e+03   5.652 1.91e-08 ***
#> bsmt_fin_sf1          5.619e+00  5.808e+00   0.967  0.33346    
#> year_built            3.525e+02  6.386e+01   5.521 4.01e-08 ***
#> garage_area           2.203e+00  9.513e+00   0.232  0.81686    
#> x2nd_flr_sf           3.002e+01  1.922e+01   1.562  0.11853    
#> overall_cond          5.310e+03  1.014e+03   5.237 1.88e-07 ***
#> lot_area              4.693e-01  9.767e-02   4.805 1.71e-06 ***
#> exter_qual_ta        -3.182e+04  5.483e+03  -5.804 7.98e-09 ***
#> year_remod_add        1.702e+02  6.628e+01   2.568  0.01033 *  
#> neighborhood_crawfor  2.156e+04  5.139e+03   4.197 2.88e-05 ***
#> garage_yr_blt        -9.665e+00  3.162e+00  -3.056  0.00228 ** 
#> fireplace_qu_0       -1.580e+03  4.308e+03  -0.367  0.71379    
#> ms_zoning_rm         -2.513e+03  4.551e+03  -0.552  0.58098    
#> fireplaces            4.336e+03  3.415e+03   1.270  0.20438    
#> tot_rms_abv_grd       3.549e+02  1.028e+03   0.345  0.72988    
#> full_bath             8.723e+02  2.670e+03   0.327  0.74395    
#> kitchen_qual_gd      -2.787e+04  3.780e+03  -7.374 2.79e-13 ***
#> garage_type_attchd   -1.898e+02  3.496e+03  -0.054  0.95672    
#> ms_sub_class         -1.600e+02  2.454e+01  -6.518 9.83e-11 ***
#> kitchen_qual_ta      -2.742e+04  3.896e+03  -7.040 2.98e-12 ***
#> open_porch_sf         4.059e-01  1.471e+01   0.028  0.97800    
#> garage_type_detchd    7.496e+02  4.025e+03   0.186  0.85228    
#> central_air_y         3.061e+03  4.302e+03   0.711  0.47693    
#> central_air_n                NA         NA      NA       NA    
#> mas_vnr_area          2.390e+01  5.797e+00   4.123 3.95e-05 ***
#> ms_zoning_rl          2.058e+03  4.034e+03   0.510  0.61000    
#> exter_qual_gd        -2.194e+04  5.199e+03  -4.221 2.59e-05 ***
#> bsmt_unf_sf          -1.237e+01  5.693e+00  -2.174  0.02989 *  
#> half_bath            -1.919e+03  2.576e+03  -0.745  0.45650    
#> ---
#> Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
#> 
#> Residual standard error: 33410 on 1427 degrees of freedom
#> Multiple R-squared:  0.827,  Adjusted R-squared:  0.8232 
#> F-statistic: 213.2 on 32 and 1427 DF,  p-value: < 2.2e-16
```

Although a little better than lasso, we still have many variables that
are insignificant. Variables such as garage_area having a negative
coefficient also do not make sense.

## Comparisons

If we take a look at the coefficient behavior across three models for a
few variables, we can see that it is largely the same with one major
exception.

``` r

# Only variables that are in all three models can be compared
shared_variables <- Reduce(intersect, lapply(list(lm_TangledFeatures, lm_rfe, lm_lasso), function(model) names(coef(model))))

jtools::plot_summs(lm_TangledFeatures, lm_rfe, lm_lasso , coefs = 
                   setdiff(shared_variables, c("(Intercept)", "overall_qual")),
                   model.names = c("TangledFeatures", "Random Forest RFE", "Lasso"))
```

![](Example_Walkthrough_files/figure-html/Plotting%20and%20Comparing%20Coefficents-1.png)

We can see the coefficients as well as the confidence intervals for each
linear model.

Both Lasso and Random Forest make the garage_area variable negative, as
it is highly correlated with other variables. TangledFeatures takes the
variable interrelationships into account and generates the correct
variable effect. The confidence interval for the model from
TangledFeatures is tighter as well.

## Conclusion

We have seem the effects variables from TangledFeatures has on the
outcome compared to a few other simple feature techniques. There are
many ways to pick features for a linear/logistic model. As of right now,
TangledFeatures is the best alternative to traditional dimensionality
reduction techniques.
