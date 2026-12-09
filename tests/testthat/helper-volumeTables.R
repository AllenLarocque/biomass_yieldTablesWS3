# helper-volumeTables.R: fixture parameter tables for biomassVolumeConversion, the 0.3.x conversion
# kept as the regression reference, and a runner for the whole module.
#
# The fixture CSV lines are copied verbatim from biomassVolumeConversion's tests
# (tests/testthat/helper-boudewyn.R at 4b22ff2), themselves copied from the source files (NFI
# Appendix 2, current and 2007 sets; merchantabilityParams.csv). Keys used here: BC/9/101 (Pice_mar)
# and BC/9/105 (Pice_gla), the module's mock species. No test downloads anything.
# Fixture tables, copied verbatim from the source CSV files (NFI Appendix 2 current set; the 2007
# `_v2` set; merchantabilityParams.csv, sha256 4798147544...). Keys (juris_id/ecozone/canfi_species):
#   current set and tableMerch: BC/9/100, BC/9/101, BC/9/105, BC/13/105, BC/9/204, BC/9/1201, AB/9/105, AB/9/1201 (100/BC/9 is cap-only in tableMerch);
#   2007 set: the same plus AB/9/1500, AB/9/1550, BC/13/1001, BC/13/1802, NS/7/401;
#   Table 5: the genera (current) or predominant-genus classes (2007) those keys use.
# Header quirks (leading spaces, canfi_spec, jur/eco, quoted fields, ragged rows) are kept on purpose
# so that the loader's normalisation is exercised. No network: tests write these lines to a temp folder.
ytFixtureCsv <- list(
  `appendix2_table3.csv` = c(
    "juris_id,ecozone,canfi_species,genus,species,variety,a,b,volm,count,rmse",
    "AB,9,105,PICE,GLA,,0.4656486298,0.9774880674,648.11789773999999,403,4.1208626982999998",
    "AB,9,1201,POPU,TRE,,0.5081216409,0.9724404427,802.89670489000002,247,2.9715351776999999",
    "BC,9,100,PICE,SPP,,0.5362757473,0.9568454140,398.34442386000001,10,1.3980688319000001",
    "BC,9,101,PICE,MAR,,0.5304209791,0.9761058492,402.45365206000002,16,2.2313315507999998",
    "BC,9,105,PICE,GLA,,0.6755711703,0.9145318106,762.47661989000005,533,5.4799412072999996",
    "BC,9,204,PINU,CON,,0.8734178488,0.8858435276,602.98422591999997,409,5.3517145971",
    "BC,9,204,PINU,CON,LAT,0.8734178488,0.8858435276,602.98422591999997,409,5.3517145971",
    "BC,9,1201,POPU,TRE,,0.9492330567,0.8729564501,689.20102503999999,536,5.0689651954999997",
    "BC,13,105,PICE,GLA,,0.4300060490,0.9843833732,2727.8035257000001,264,19.572767840000001"
  ),
  `appendix2_table4.csv` = c(
    "juris_id,ecozone,canfi_species,genus,species,variety,a,b,k,cap,volm,count,rmse",
    "AB,9,105,PICE,GLA,,1.2877105535,-0.0428992640,0.0000000100,1.2288791160000001,658.35024884999996,32,0.051234240799999997",
    "AB,9,1201,POPU,TRE,,8.7372930301,-0.6627437330,0.7158536827,4.1107421990999997,802.89670489000002,33,0.084227220899999997",
    "BC,9,100,PICE,SPP,,99.9999999900,-1.6847387270,1.0007008148,1.0879630134,398.34442386000001,3,0.012767195800000001",
    "BC,9,101,PICE,MAR,,30.3421114170,-0.8481735050,0.7845537508,9.6656326607,402.45365206000002,9,0.22912534270000001",
    "BC,9,105,PICE,GLA,,57.3861980550,-1.3718783110,1.0789067050,4.9314276416,762.47661989000005,25,0.22665645770000001",
    "BC,9,204,PINU,CON,LAT,18.4905951250,-0.8168861150,0.7447597904,4.2803015243000004,602.98422591999997,21,0.093613515199999997",
    "BC,9,204,PINU,CON,,18.4905951250,-0.8168861150,0.7447597904,4.2803015243000004,602.98422591999997,21,0.093613515199999997",
    "BC,9,1201,POPU,TRE,,40.1050238020,-1.0309468150,0.8297184845,5.6609669897000003,689.20102503999999,27,0.069943085700000004",
    "BC,13,105,PICE,GLA,,33.2493565100,-1.0124065030,0.9371777718,6.6250994050000003,2727.8035257000001,41,0.092235668800000004"
  ),
  `appendix2_table6.csv` = c(
    "juris_id,ecozone,canfi_species,genus,species,variety,a1,a2,a3,b1,b2,b3,c1,c2,c3,count",
    "AB,9,105,PICE,GLA,,-1.5981420000,0.0003142000,-0.0783749000,-0.0129903000,-0.0002611000,-0.3055929000,1.0653100000,0.0000239000,-0.6183025000,403",
    "AB,9,1201,POPU,TRE,,-1.1764680000,-0.0006155000,-0.0263404000,-3.0398930000,-0.0008428000,0.2310108000,-2.1669660000,0.0011159000,-0.2858151000,247",
    "BC,9,100,PICE,SPP,,-2.3352580000,0.0005555000,0.0528214000,-0.6659288000,0.0001360000,-0.2041460000,0.6195002000,0.0011124000,-0.6352975000,10",
    "BC,9,101,PICE,MAR,,-1.0736740000,-0.0001113000,-0.1720169000,-1.3668420000,-0.0006010000,-0.0547481000,-0.7353759000,-0.0004488000,-0.2326027000,16",
    "BC,9,105,PICE,GLA,,-1.9779030000,-0.0004069000,0.0183103000,-0.5624909000,-0.0006567000,-0.2039605000,-0.2357621000,-0.0005384000,-0.3749542000,533",
    "BC,9,204,PINU,CON,,-1.8218750000,-0.0001614000,-0.0595662000,-0.9984587000,-0.0007890000,-0.1769124000,-0.8914505000,-0.0011905000,-0.2790404000,409",
    "BC,9,204,PINU,CON,LAT,-1.8218750000,-0.0001614000,-0.0595662000,-0.9984587000,-0.0007890000,-0.1769124000,-0.8914505000,-0.0011905000,-0.2790404000,409",
    "BC,9,1201,POPU,TRE,,-1.0064560000,-0.0002876000,-0.0675527000,-2.0188320000,-0.0009973000,0.0314381000,-2.1827290000,-0.0008020000,-0.2125665000,536",
    "BC,13,105,PICE,GLA,,-1.3794210000,-0.0000011100,-0.1162814000,-0.3108952000,0.0000709000,-0.2501483000,0.3965391000,0.0000118000,-0.4898143000,264"
  ),
  `appendix2_table7.csv` = c(
    "juris_id,ecozone,canfi_species,genus,species,variety,vol_min,vol_max,p_sw_low,p_sb_low,p_br_low,p_fl_low,p_sw_high,p_sb_high,p_br_high,p_fl_high",
    "AB,9,105,PICE,GLA,,7.6630926566,658.3502488500,0.4497097243,0.0747312508,0.2039357582,0.2716232667,0.7594824475,0.1135363871,0.0866798942,0.0403012713",
    "AB,9,1201,POPU,TRE,,0.6614660513,802.8967048900,0.6965377970,0.2051170980,0.0497082564,0.0486368485,0.7614503305,0.1200898182,0.0869329563,0.0315268951",
    "BC,9,100,PICE,SPP,,57.5055309120,398.3444238600,0.6710873560,0.0834306376,0.1493952520,0.0960867544,0.7198721509,0.1193443853,0.1147190812,0.0460643826",
    "BC,9,101,PICE,MAR,,3.0928694189,402.4536520600,0.5682959034,0.1354956489,0.1289550713,0.1672533763,0.7357702976,0.0855107277,0.1059713988,0.0727475759",
    "BC,9,105,PICE,GLA,,2.3185330682,762.4766198900,0.5272825216,0.0755908384,0.1998881617,0.1972384783,0.8018797636,0.0918761285,0.0714371289,0.0348069790",
    "BC,9,204,PINU,CON,,1.5518663450,602.9842259200,0.6058099950,0.0875728803,0.1598653982,0.1467517265,0.8283220405,0.0829615418,0.0610170864,0.0276993313",
    "BC,9,204,PINU,CON,LAT,1.5518663450,602.9842259200,0.6058099950,0.0875728803,0.1598653982,0.1467517265,0.8283220405,0.0829615418,0.0610170864,0.0276993313",
    "BC,9,1201,POPU,TRE,,0.0982862974,689.2010250400,0.6464433154,0.2116564314,0.0903566987,0.0515435545,0.7746634641,0.1492730636,0.0635577223,0.0125057501",
    "BC,13,105,PICE,GLA,,3.4721823981,2727.8035257000,0.4655818338,0.0914136041,0.1999615177,0.2430430443,0.7970253024,0.0797018789,0.0979001578,0.0253726609"
  ),
  `appendix2_table6_tb.csv` = c(
    "juris_id, ecozone,canfi_spec,genus,species,variety,a1,a2,a3,b1,b2,b3,c1,c2,c3,count",
    "AB,9,105,PICE,GLA,,-1.619452,0.0009733,-0.0988202,-0.6090675,-0.0009805,-0.2039749,-1.195725,-0.0021176,-0.1712661,403",
    "AB,9,1201,POPU,TRE,,-1.062501,-0.0008673,-0.0548917,-2.832979,-0.0010086,0.1977748,-1.410144,0.0026366,-0.4847424,247",
    "BC,9,100,PICE,SPP,,-2.610998,0.0006937,0.11865,0.4304063,0.0018907,-0.4923736,2.022969,0.0040448,-1.040476,10",
    "BC,9,101,PICE,MAR,,-0.3882573,-0.0015244,-0.2461167,-0.4243181,-0.0010089,-0.2235968,1.925968,-0.0005056,-0.7366694,16",
    "BC,9,105,PICE,GLA,,-1.636758,-0.0001043,-0.0675085,2.238456,0.0014101,-0.8453446,2.78926,0.0012796,-1.057199,533",
    "BC,9,204,PINU,CON,,-1.493238,0.0001484,-0.1416927,1.100567,0.0007515,-0.6671939,0.8622756,-0.0005424,-0.6842791,409",
    "BC,9,204,PINU,CON,LAT,-1.493238,0.0001484,-0.1416927,1.100567,0.0007515,-0.6671939,0.8622756,-0.0005424,-0.6842791,409",
    "BC,9,1201,POPU,TRE,,-0.749571,-0.0002299,-0.1281359,-1.340708,-0.000901,-0.1185534,-1.947569,-0.0018248,-0.2463548,536",
    "BC,13,105,PICE,GLA,,-1.146373,0.000113,-0.1758742,0.2371294,0.0003902,-0.3859562,2.132933,0.0006172,-0.8716828,264"
  ),
  `appendix2_table7_tb.csv` = c(
    "juris_id, ecozone,canfi_spec,genus,species,variety,biom_min,biom_max,p_sw_low,p_sb_low,p_br_low,p_fl_low,p_sw_high,p_sb_high,p_br_high,p_fl_high",
    "AB,9,105,PICE,GLA,,3.7115324025,381.67930927,0.5827302315,0.0935011625,0.2030564251,0.1207121809,0.7582053,0.1208149296,0.0841373132,0.0368424572",
    "AB,9,1201,POPU,TRE,,2.0595979569,454.92131373,0.6704785962,0.2077685678,0.0579432559,0.06380958,0.7502666616,0.1248147181,0.0938018252,0.0311167951",
    "BC,9,100,PICE,SPP,,49.859233446,243.4291721,0.6662563631,0.0814858917,0.1567271514,0.0955305938,0.7174927001,0.120061614,0.1156886484,0.0467570375",
    "BC,9,101,PICE,MAR,,2.5835,256.36599814,0.2971099921,0.1219096975,0.1232452572,0.4577350533,0.7342189845,0.0856166193,0.1068386003,0.0733257958",
    "BC,9,105,PICE,GLA,,8.6259389381,423.33988484,0.3080514612,0.0502132348,0.3214580694,0.3202772346,0.7865416507,0.0972842807,0.0798647943,0.0363092743",
    "BC,9,204,PINU,CON,,0.0371764937,339.34653074,0.3351059902,0.059866624,0.3425070415,0.2625203444,0.8209167687,0.0847600058,0.0646181541,0.0297050714",
    "BC,9,204,PINU,CON,LAT,0.0371764937,339.34653074,0.3351059902,0.059866624,0.3425070415,0.2625203444,0.8209167687,0.0847600058,0.0646181541,0.0297050714",
    "BC,9,1201,POPU,TRE,,5.5989700221,386.39108322,0.6155855995,0.2146949332,0.1211398409,0.0485796264,0.7642666285,0.1537888556,0.0695705439,0.0123739719",
    "BC,13,105,PICE,GLA,,0.9390077785,1273.1691079,0.2734514642,0.0635311263,0.1743426707,0.4886747388,0.7859705833,0.0819700528,0.1035467972,0.0285125667"
  ),
  `appendix2_table5.csv` = c(
    "\"juris_id\",\"ecozone\",\"canfi_genus\",\"genus\",\"a\",\"b\",\"k\",\"cap\",\"volm\",\"count\",\"rmse\"",
    "AB,9,1,PICE,7.99065,-0.93520,0.940352,1.3740727732,658.3502,33,0.056286",
    "AB,9,9,POPU,26.62298,-1.23980,0.955938,1.7688225269,636.0553,29,0.026183",
    "BC,9,1,PICE,2.19977,-1.13986,0.994399,1.0229021259,542.7139,18,0.005723",
    "BC,9,2,PINU,4.92796,-1.48570,0.998624,1.0258737982,315.1777,13,0.004868",
    "BC,9,9,POPU,100.00000,-2.15263,0.998571,1.0233627224,562.7311,26,0.001889",
    "BC,13,1,PICE,0.33706,-0.90511,0.998761,1.0183828287,2605.2795,65,0.003839"
  ),
  `appendix2_table3_v2.csv` = c(
    "jur,ecozone,species,volm,count,a,b,model,rmse",
    "BC,9,100,,,0.7947,0.90631,S(9-105),",
    "BC,9,101,380,11,0.91381,0.89889,Developed,8",
    "BC,9,105,525,40,0.7947,0.90631,Developed,7.2",
    "BC,9,204,593,95,0.75769,0.93061,Developed,6.5",
    "BC,9,1201,460,90,0.8951,0.92428,Developed,8",
    "BC,13,105,,,0.38463,1.02515,S(13-106),",
    "BC,13,1001,1084,108,0.9795,0.95567,Developed,79.1",
    "BC,13,1802,1002,98,0.58557,0.97738,Developed,13.8",
    "AB,9,105,648,409,0.46902,0.97653,Developed,4.6",
    "AB,9,1201,560,242,0.50825,0.97237,Developed,3.1",
    "AB,9,1500,,,0.83507,0.90048,S(9-G10),",
    "AB,9,1550,,,0.83507,0.90048,S(9-G10)",
    "NS,7,401,641,41,0.67307,0.92206,Developed,8.4"
  ),
  `appendix2_table4_v2.csv` = c(
    "jur,ecozone,species,volm,count,a,b,k,cap,model,rmse",
    "BC,9,100,,,5.31717,-0.31625,0,1.692,S(9-105),",
    "BC,9,101,370,8,26.7407,-0.92364,1.16872,6.635,Developed,0.4305",
    "BC,9,105,390,7,5.31717,-0.31625,0,1.692,Developed,0.0931",
    "BC,9,204,350,16,20.94688,-0.91535,0.90123,14.91,Developed,0.2586",
    "BC,9,1201,430,19,26.52754,-0.80597,0.57463,6.701,Developed,0.1717",
    "BC,13,105,,,16.30091,-0.78697,0.90166,5.923,S(13-106),",
    "BC,13,1001,1210,6,17.5788,-0.95981,0.97378,5.016,Developed,0.0011",
    "BC,13,1802,990,41,60.05647,-1.13867,0.9387,11.963,Developed,0.0772",
    "AB,9,105,650,32,1.28332,-0.04223,0,1.226,Developed,0.0492",
    "AB,9,1201,810,30,9.90809,-0.64128,0.61987,4.64,Developed,0.1132",
    "AB,9,1500,,,25.07966,-0.78065,0.26171,2.929,S(9-G10),",
    "AB,9,1550,,,25.07966,-0.78065,0.26171,2.929,S(9-G10)",
    "NS,7,401,,,0,-2897570.962,1.00293,1.003,S(PE-7-401)"
  ),
  `appendix2_table6_v2.csv` = c(
    "jur,eco,species,count,a1,a2,a3,b1,b2,b3,c1,c2,c3,r_sw,r_sb,r_br,r_fl",
    "BC,9,100,,-2.13858,-0.00063,0.06846,0.84377,-0.00058,-0.44448,0.3068,-0.00061,-0.44932,,,,",
    "BC,9,101,11,-0.9439,-0.00019,-0.19243,-1.85106,-0.00347,0.14892,-0.80163,-0.00208,-0.15082,0.054,0.014,0.031,0.037",
    "BC,9,105,40,-2.13858,-0.00063,0.06846,0.84377,-0.00058,-0.44448,0.3068,-0.00061,-0.44932,0.064,0.021,0.059,0.027",
    "BC,9,204,95,-1.60642,-0.00003,-0.1205,-0.99092,-0.00035,-0.25162,-1.0307,-0.00046,-0.29694,0.054,0.013,0.042,0.02",
    "BC,9,1201,90,-1.05369,-0.00006,-0.06603,-1.71356,-0.00051,-0.06187,-2.45381,-0.00258,-0.08284,0.04,0.019,0.04,0.018",
    "BC,13,105,,-1.07341,0.00011,-0.17291,1.06544,0.00027,-0.43841,0.65877,0.00028,-0.4111,,,,",
    "BC,13,1001,108,-2.28544,0.00022,-0.05148,-0.82522,0.00056,-0.29695,-0.29501,0.00104,-0.50417,0.044,0.01,0.022,0.016",
    "BC,13,1802,98,-1.96747,-0.00009,0.01675,0.61014,0.00046,-0.4324,-0.67878,0.00063,-0.33985,0.027,0.006,0.022,0.016",
    "AB,9,105,409,-1.43576,0.00041,-0.1124,0.14117,-0.0001,-0.3433,0.76919,-0.00014,-0.55583,0.026,0.015,0.019,0.018",
    "AB,9,1201,242,-1.13628,-0.00062,-0.03278,-2.93931,-0.00046,0.19199,-1.88762,0.00181,-0.37141,0.02,0.02,0.022,0.01",
    "AB,9,1500,,-1.69776,-0.0014,0.01591,-3.67166,-0.00884,0.65958,-2.35163,0.00599,-0.23641,,,,",
    "AB,9,1550,,-1.69776,-0.0014,0.01591,-3.67166,-0.00884,0.65958,-2.35163,0.00599,-0.23641",
    "NS,7,401,41,-1.27045,0.00001,-0.10275,-0.75023,-0.00018,-0.08501,-1.1693,0.00001,-0.17982,0.03,0.007,0.026,0.013"
  ),
  `appendix2_table7_v2.csv` = c(
    "jur,ecozone,species,vol_min,vol_max,p_sw_low,p_sb_low,p_br_low,p_fl_low,p_sw_high,p_sb_high,p_br_high,p_fl_high,model",
    "BC,9,100,8,525,0.433,0.06,0.321,0.186,0.773,0.1,0.082,0.045,S(9-105)",
    "BC,9,101,2,380,0.553,0.148,0.115,0.184,0.769,0.089,0.078,0.064,Developed",
    "BC,9,105,8,525,0.433,0.06,0.321,0.186,0.773,0.1,0.082,0.045,Developed",
    "BC,9,204,1,593,0.618,0.101,0.149,0.132,0.839,0.077,0.051,0.034,Developed",
    "BC,9,1201,1,460,0.647,0.201,0.105,0.048,0.747,0.169,0.073,0.012,Developed",
    "BC,13,105,1,2369,0.286,0.072,0.378,0.264,0.687,0.08,0.127,0.107,S(13-106)",
    "BC,13,1001,6,1205,0.654,0.059,0.141,0.146,0.788,0.073,0.082,0.057,Developed",
    "BC,13,1802,4,1002,0.473,0.069,0.343,0.115,0.724,0.104,0.107,0.066,Developed",
    "AB,9,105,8,648,0.457,0.082,0.22,0.24,0.757,0.114,0.088,0.041,Developed",
    "AB,9,1201,1,803,0.687,0.208,0.051,0.055,0.745,0.116,0.098,0.04,Developed",
    "AB,9,1500,21,155,0.705,0.132,0.127,0.035,0.706,0.113,0.13,0.051,S(9-G10)",
    "AB,9,1550,21,155,0.705,0.132,0.127,0.035,0.706,0.113,0.13,0.051,S(9-G10)",
    "NS,7,401,2,671,0.542,0.124,0.216,0.118,0.674,0.098,0.162,0.065,Developed"
  ),
  `appendix2_table5_v2.csv` = c(
    "jur,ecozone,genus,volm,count,a,b,k,cap,model,rmse",
    "BC,9,1,,,100,-2.53701,0.99954,1.043,S(12-1),",
    "BC,9,2,,,3.98935,-1.49181,0.99799,1.034,S(12-2),",
    "BC,9,9,,,100,-2.24387,0.99994,1.03,S(12-9),",
    "BC,13,1,2370,78,0.74087,-0.85381,0.99681,1.049,Developed,0.0197",
    "BC,13,7,1810,64,100,-1.74725,0.99328,1.249,Developed,0.0288",
    "BC,13,12,1010,30,0.06278,-0.27607,0.9875,1.012,Developed,0.0069",
    "AB,9,1,650,32,11.55899,-1.05701,0.95037,1.387,Developed,0.0538",
    "AB,9,9,570,26,22.03504,-1.1742,0.94352,1.742,Developed,0.0251",
    "AB,9,12,,,100,-1.02495,0.09598,1.867,S(9-10),",
    "AB,9,13,,,100,-1.02495,0.09598,1.867,S(9-10),",
    "NB,7,4,,,0,0,1,1,No need,"
  ),
  `merchantabilityParams.csv` = c(
    "id,juris_id,ecozone,canfi_species,genus,species,variety,a,b,k,cap,rmse",
    "88,AB,9,105,PICE,GLA,\"\",0.0611853212941119,0,0.98188797527207,0.813749690250249,0.0233501151642549",
    "112,AB,9,1201,POPU,TRE,\"\",0.0205827331130681,3.28737925687062,1,0.243265072720673,0.00930302356362374",
    "263,BC,9,100,PICE,SPP,\"\",,,,0.976697536400976,0.0265732251272044",
    "264,BC,9,101,PICE,MAR,\"\",0.0118674697224471,31.8207667068197,1,0.103459342508013,0.0109465243008687",
    "267,BC,9,105,PICE,GLA,\"\",0.036572698297781,18.4040721505151,0.901750408881067,0.202781034758436,0.0201545380900991",
    "274,BC,9,204,PINU,CON,LAT,0.0204487174457325,20.3501731563064,1,0.233628400785045,0.0103738884422659",
    "275,BC,9,204,PINU,CON,\"\",0.0204487174457325,20.3501731563064,1,0.233628400785045,0.0103738884422659",
    "301,BC,9,1201,POPU,TRE,\"\",0.0235007160336878,33.4842741717263,1,0.176648265538287,0.00811410055120172",
    "392,BC,13,105,PICE,GLA,\"\",0.0160021036967354,17.0756376634357,0.976475773420085,0.150941131425937,0.0194613727751432"
  )
)

# Writes the fixture CSV files to a fresh folder. `dropRows`: a named character vector, file name ->
# fixed text; lines of that file containing it are left out (e.g. to take a key out of
# merchantabilityParams.csv).
ytFixtureDir <- function(dropRows = character()) {
  d <- tempfile("ytFixture")
  dir.create(d)
  for (f in names(ytFixtureCsv)) {
    lines <- ytFixtureCsv[[f]]
    if (f %in% names(dropRows)) lines <- lines[!grepl(dropRows[[f]], lines, fixed = TRUE)]
    writeLines(lines, file.path(d, f))
  }
  d
}

# merchVolumeTables() without prepInputs(): the table sets `methods` declare, read from the files
# in `dir` by the package's own reader (internal .readTableSets(), as the package's tests do), so
# the result is the same tables object, with attr "paramVersion". prepInputs() is left out because,
# with no internet, it waits about 20 s per file even when the file and its CHECKSUMS entry are
# present. Used directly, and as a mock of merchVolumeTables() in runYT().
ytLocalTables <- function(methods = names(biomassVolumeConversion::merchVolumeMethods()), dir,
                          tableMerch = NULL) {
  ns <- asNamespace("biomassVolumeConversion")
  src <- ns$.tableSources
  ms <- ns$.resolveMethods(methods)
  sets <- intersect(names(src), unique(unlist(lapply(ms, ns$.methodTableSets))))
  paths <- lapply(setNames(nm = sets), function(s) setNames(file.path(dir, src[[s]]), names(src[[s]])))
  ns$.readTableSets(paths)
}

# The tables object for the fixture files (all registered methods: every set), loaded once per test
# session. Never touches a shared input folder.
.ytFixtureCache <- new.env()
ytFixtureTables <- function() {
  if (is.null(.ytFixtureCache$tables)) .ytFixtureCache$tables <- ytLocalTables(dir = ytFixtureDir())
  .ytFixtureCache$tables
}

# The Boudewyn parameters (Tables 3 to 7) of one key in the fixture tables' current set
ytParams <- function(canfi_species, juris_id = "BC", ecozone = 9L, tables = ytFixtureTables()) {
  CBMutils::boudewynParamsM3(canfi_species, juris_id, ecozone,
                             bTables = tables$nfi_current[paste0("table", 3:7)])
}

# boudewynBiomassToVol() of module version 0.3.2 (exact inverse with the blend, its own age
# zeroing), kept here, test-only, as the regression reference for volumeConversion =
# "boudewynInverse". Same body; the parameters are passed in instead of read from the module's
# own copy of the tables.
boudewynBiomassToVol_v032 <- function(ageB, params, minMerchAge = 15L) {
  if (length(minMerchAge) != 1 || is.na(minMerchAge)) stop("minMerchAge must be a single non-missing number")
  minMerchAge <- as.integer(minMerchAge)
  B <- ageB$B_gm2 / 100                                 # g/m2 -> t/ha
  inv <- CBMutils::AGBtoM3(B, params)
  vol <- inv$vol
  amb <- which(inv$ambiguous %in% TRUE)
  if (length(amb) > 0) {
    edges <- vapply(amb, function(i) {
      v <- seq(inv$vol[i], inv$volMax[i], length.out = 401)
      f <- CBMutils::m3ToAGB(v, params)
      lo <- optimize(function(x) CBMutils::m3ToAGB(x, params), range(v[max(1, which.min(f) - 1):min(401, which.min(f) + 1)]))$objective
      hi <- optimize(function(x) CBMutils::m3ToAGB(x, params), range(v[max(1, which.max(f) - 1):min(401, which.max(f) + 1)]), maximum = TRUE)$objective
      c(min(lo, f), max(hi, f))
    }, numeric(2))
    w <- (B[amb] - edges[1, ]) / (edges[2, ] - edges[1, ])
    vol[amb] <- inv$vol[amb] + pmin(pmax(w, 0), 1) * (inv$volMax[amb] - inv$vol[amb])
  }
  young <- ageB$age < minMerchAge
  vol[young] <- 0
  unresolved <- is.na(vol)
  if (any(unresolved)) {
    warning("boudewynBiomassToVol: ", sum(unresolved), " age(s) with missing or unreachable biomass; ",
            "volume set to 0 and flagged low confidence")
    vol[unresolved] <- 0
  }
  data.frame(age = ageB$age, vol_m3ha = pmax(0, vol),
             lowConfidence = (inv$lowConfidence & !young & vol > 0) %in% TRUE | unresolved)
}

# The biomass trajectories of the module's mock dev types (both species, both ecoregions)
ytMockTrajectories <- function(maxAge = 300L) {
  dts <- expand.grid(speciesCode = c("Pice_mar", "Pice_gla"), ecoregion = c("ECO_1", "ECO_2"),
                     stringsAsFactors = FALSE)
  setNames(lapply(seq_len(nrow(dts)), function(i)
    as.data.frame(simulateStand(dts$speciesCode[i], "med", dts$ecoregion[i], mock_species(),
                                mock_speciesEcoregion(), maxAge = maxAge))),
    paste(dts$speciesCode, dts$ecoregion, sep = "|"))
}

# Runs the whole module (simInit + spades, start = end = 1: init and one updateCurves) on the mock
# cohorts, with the fixture tables in inputPath. The module's merchVolumeTables() call is answered
# by ytLocalTables() (same arguments, no prepInputs()). Returns the simList.
# mockTables = FALSE runs the real merchVolumeTables() (only for a method without tables: no fetch).
# end: the end year; updateCurves runs at 1, 11, 21, ... (ws3PeriodLength 10).
runYT <- function(params = list(), objects = list(), inputPath = ytFixtureDir(),
                  outputPath = tempfile("ytOut"), mockTables = TRUE, end = 1) {
  if (mockTables)
    testthat::local_mocked_bindings(merchVolumeTables = ytLocalTables, .package = "biomassVolumeConversion")
  withr::local_options(spades.useRequire = FALSE, spades.moduleCodeChecks = FALSE,
                       reproducible.inputPaths = NULL)
  sim <- SpaDES.core::simInit(
    times = list(start = 1, end = end), modules = "biomass_yieldTablesWS3",
    params = list(.globals = list(ws3PeriodLength = 10L), biomass_yieldTablesWS3 = params),
    objects = c(list(cohortData = mock_cohortData(), species = mock_species(),
                     speciesEcoregion = mock_speciesEcoregion()), objects),
    paths = list(modulePath = normalizePath(file.path("..", "..", "..")), inputPath = inputPath,
                 outputPath = outputPath, cachePath = tempfile("ytCache")))
  SpaDES.core::spades(sim, debug = FALSE)
}

# Continues a simList from runYT() to year `end`, after `edit(sim)` changed its objects.
continueYT <- function(sim, end, edit = identity) {
  withr::local_options(spades.useRequire = FALSE, spades.moduleCodeChecks = FALSE,
                       reproducible.inputPaths = NULL)
  sim <- edit(sim)
  SpaDES.core::end(sim) <- end
  SpaDES.core::spades(sim, debug = FALSE)
}
