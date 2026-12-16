# agroforestry_geospatial_benchmarking
Code and data products for manuscript: Performance of various geospatial land and tree cover products at the identification of agroforestry

This repository provides the analysis code used for the Machine et al. (in review) publication Performance of various geospatial land and tree cover products at the identification of agroforestry. If you utilise this work in any way, please ensure you cite the following paper:
- currently under review, please contact Arina Machine (am1355(at)leicester.ac.uk) if you wish to use this work whilst it is under review.

This repository also contains a publicly available map of agroforestry of the United Kingdom, which utilises data of landcovers from UKCEH ([requires license through Digimap UK] UKCEH 2022), ODSE ([freely available at link in manuscript] Witjes et al 2022), and tree cover from Meta-CHM ([freely available at link in manuscript] Tolan et al 2024), PS-CHM ([freely avaliable upon request to authors] Liu et al 2024), and TOW ([freely available at link in citation] Hunter 2025) and land parcels provided by OSMM [requires license through Digimap UK]. 

The file **agroforestry_map.tif** contains a map that outlines the % of agroforestry within 1km pixels of the United Kingdom. The map has 5 bands, relating to the 5 quality flags outlined in our manuscript. These quality flags outline the agreement between these input datasets according to the rules in the table below. We generally recommend using a quality flag of 3 and above (user and producer accuracy 82.7 and 76.5%) or 4 and above if minimising false positives is important for the use case (user and producer accuracies 96.3 and 53.0%). Therefore, if you wish to provide estimates of areas with quality flags 4 and 5, you need to add the fourth (Flag_4) and fifth (Flag_5) bands of the map.


<img width="1436" height="714" alt="image" src="https://github.com/user-attachments/assets/adb07f5b-1db6-4da7-8601-36c449a14a16" />

Due to the small number of study sites (25 total and 8 mature, which were used to validate the map and data inputs) we recommend caution when utilising the map. Values should be validated with data from the ground, and the map is best used as a guide for the location of possible agroforestry rather than a definitive resource for the location of all sites. On a country-wide scale the map provides reasonably good accuracy, but there are errors with individual sites. In addition, we do not recommend the use of the map for carbon accounting in its current state, as it cannot accurately distinguish between silvoarable and silvopastoral sites, which have significantly different carbon accounting.

The following code exists:
- analysis.R: the primary code used to produce the Figures and results presented in the manuscript
- deepforest folder: contains the deployment and fine-tuning of the deepforest models (Weinstein et al 2019, 2020)
- HPC: data from the HPC used to create the country-wide map of agroforesty

Contains Ordnance Survey data © Crown Copyright 2007, Licence number 100017572.

Due to licensing requirements and privacy concerns of land owners/managers, we cannot make all of the raw data utilised in our analysis publicly available. If you are interested in more information relating to the raw data or to reproduce our analysis please contact the first-author Arina Machine (am1355(at)leicester.ac.uk) and she will query data transfer and licensing.

References:
- Hunter, F., Ditchburn, B., Burns, N., Strong, C., 2025. NCEA: National Trees Outside Woodland Map - SD04102. The Research Agency of the Forestry Commission.
- Liu, S., Brandt, M., Nord-Larsen, T., Chave, J., Reiner, F., Lang, N., Tong, X., Ciais, P., Igel, C., Pascual, A., Guerra-Hernandez, J., Li, S., Mugabowindekwe, M., Saatchi, S., Yue, Y., Chen, Z., Fensholt, R., 2023. The overlooked contribution of trees outside forests to tree cover and woody biomass across Europe. Science Advances 9, eadh4097. https://doi.org/10.1126/sciadv.adh4097
- Tolan, J., Yang, H.-I., Nosarzewski, B., Couairon, G., Vo, H.V., Brandt, J., Spore, J., Majumdar, S., Haziza, D., Vamaraju, J., Moutakanni, T., Bojanowski, P., Johns, T., White, B., Tiecke, T., Couprie, C., 2024. Very high resolution canopy height maps from RGB imagery using self-supervised vision transformer and convolutional decoder trained on aerial lidar. Remote Sensing of Environment 300, 113888. https://doi.org/10.1016/j.rse.2023.113888
-UKCEH, 2022. The UKCEH Land Cover Map for 2021. https://www.ceh.ac.uk/sites/default/files/2022-08/LCM2021ProductDocumentation.pdf 
- Weinstein, B.G., Marconi, S., Bohlman, S., Zare, A., White, E., 2019. Individual Tree-Crown Detection in RGB Imagery Using Semi-Supervised Deep Learning Neural Networks. Remote Sensing 11. https://doi.org/10.3390/rs11111309
- Weinstein, B.G., Marconi, S., Bohlman, S.A., Zare, A., White, E.P., 2020. Cross-site learning in deep learning RGB tree crown detection. Ecological Informatics 56, 101061. https://doi.org/10.1016/j.ecoinf.2020.101061
- Witjes, M., Parente, L., van Diemen, C.J., Hengl, T., Landa, M., Brodský, L., Halounova, L., Križan, J., Antonić, L., Ilie, C.M., Craciunescu, V., Kilibarda, M., Antonijević, O., Glušica, L., 2022. A spatiotemporal ensemble machine learning framework for generating land use/land cover time-series maps for Europe (2000–2019) based on LUCAS, CORINE and GLAD Landsat. PeerJ 10, e13573. https://doi.org/10.7717/peerj.13573


