/* Sample of 60 rows of hmeq.csv, inlined so the script is self-contained */
%let lib = work;
data &lib..credit;
	infile datalines dsd truncover;
	input BAD LOAN MORTDUE VALUE REASON :$7. JOB :$7. YOJ DEROG DELINQ CLAGE NINQ CLNO DEBTINC;
datalines;
1,1100,25860,39025,HomeImp,Other,10.5,0,0,94.366666667,1,9,
1,4100,58500,65000,HomeImp,Other,8,1,2,63.933333333,2,15,
0,5100,,28291,DebtCon,Other,2,0,0,277.94456081,1,14,23.644691283
1,5900,25972,41856,DebtCon,Other,2,0,2,157.96001139,3,27,40.628278175
0,6500,33639,37345,HomeImp,ProfExe,11,0,0,191.0756559,0,13,24.227319339
1,7000,64300,119500,HomeImp,Other,1,1,0,54.833333333,0,8,
0,7600,49926,58588,DebtCon,,5,,1,64.660106948,,16,35.051896774
0,8100,66691,82768,DebtCon,,4,0,0,184.19341758,0,15,32.396509487
0,8500,50031,57276,DebtCon,Office,0,0,0,171.21281473,0,21,35.158702571
0,8900,77261,96434,DebtCon,ProfExe,3,0,0,144.03700388,0,26,33.908465844
0,9400,,30455,HomeImp,Office,18,0,0,194.61421604,0,16,39.000064863
0,9800,47126,57365,DebtCon,Other,0,0,1,91.141218712,0,19,38.657640295
1,10000,66399,78000,,ProfExe,0.9,0,0,112.6,0,15,
1,10400,51200,76125,DebtCon,Other,12,0,0,132.36666667,0,16,
0,10800,125732,184667,DebtCon,Other,7,0,0,212.22346879,0,19,33.920789966
0,11100,52029,71376,HomeImp,Other,4,0,1,250.25216481,2,16,38.483648445
1,11600,44623,,HomeImp,ProfExe,13,6,2,178.09322168,0,29,21.334651908
0,12000,30777,43157,DebtCon,Other,8,,0,151.69943102,7,28,38.177742947
0,12200,91000,114053,DebtCon,Other,11,0,0,173.5,0,27,
0,12600,80612,93802,DebtCon,Mgr,5,0,0,141.61314558,2,26,40.74903888
1,12900,46266,62000,DebtCon,Other,7,0,0,77.133333333,5,18,
0,13200,71775,80480,DebtCon,Other,0,0,0,240.64357656,3,25,29.267992416
0,13600,41000,73440,DebtCon,Mgr,4,0,0,125.76666667,1,9,
0,14000,99652,113012,,Office,17,1,0,255.96142794,0,16,35.453810357
0,14400,111914,142105,DebtCon,ProfExe,3,0,0,284.51696603,1,46,32.911384663
1,14900,57557,80611,DebtCon,Other,12,0,0,103.10650454,0,7,39.840875348
1,15000,55300,81000,DebtCon,Other,5.3,8,0,259.73333333,4,30,
0,15300,59083,96073,DebtCon,ProfExe,8,0,0,194.00548665,0,19,20.487979653
1,15700,60316,80000,DebtCon,Mgr,0.2,1,0,85.2,1,23,
0,16000,98338,115759,DebtCon,Other,8,0,0,296.07626178,1,19,30.062735712
0,16400,58664,89589,DebtCon,Office,27,0,0,211.44110206,0,21,34.256364885
0,16800,102838,111319,DebtCon,Office,1,0,0,257.3285966,0,34,27.57659689
0,17200,62514,96633,HomeImp,ProfExe,25,1,0,224.76435905,1,24,36.702340701
0,17600,56090,103992,HomeImp,Other,1,0,2,46.875135751,1,10,39.081826438
1,18000,12900,21500,HomeImp,Office,5,3,0,109.56666667,0,33,
0,18500,46555,69186,DebtCon,ProfExe,19,0,0,187.23013253,0,22,38.188143858
1,18900,,75252,DebtCon,,,,,,,,42.919604974
0,19500,9475,30000,DebtCon,Other,0,1,0,33.466666667,2,4,
0,20000,39000,62000,DebtCon,Office,6,0,0,170.43333333,2,27,
0,20400,83188,113181,DebtCon,Mgr,25,,0,321.56093961,1,42,37.69667921
1,20900,122807,150896,DebtCon,Other,5,0,0,123.4795377,2,13,30.424481104
0,21400,7259,24770,DebtCon,Other,,0,0,62.26356587,2,18,41.576700518
0,21900,51861,68951,DebtCon,ProfExe,10,0,0,188.97861712,0,42,38.999754155
0,22400,71051,102374,HomeImp,Office,14,0,0,137.1896556,0,14,36.122068493
0,22900,,81255,DebtCon,Sales,3,0,0,405.86784833,0,22,23.542129915
0,23500,,131203,HomeImp,Other,0,0,0,318.84712976,3,21,31.084155792
0,24100,57041,92081,DebtCon,Other,7,0,0,230.05972968,0,19,35.896708642
1,24800,37200,67000,DebtCon,Other,10,1,8,242.46666667,4,23,
0,25100,26889,47061,DebtCon,Other,28,0,0,318.90133251,,13,31.32456596
0,25700,103598,144594,DebtCon,Mgr,19,0,0,217.94482804,0,13,41.135649383
0,26500,112059,179599,DebtCon,Sales,15,0,0,313.2053014,0,30,36.359104168
0,27300,53223,86696,DebtCon,Office,0,0,0,96.070687876,0,22,34.517790505
0,28100,96160,128767,DebtCon,Office,10,0,1,154.67285803,0,29,41.117944577
0,29400,119256,160683,DebtCon,ProfExe,6,0,0,109.12119697,3,27,33.301762888
0,31300,188655,298090,DebtCon,Other,28,0,0,153.0868546,0,22,40.296770712
0,33600,79877,118554,DebtCon,Mgr,9,0,0,78.327767713,1,35,25.012020369
0,37400,96798,145550,DebtCon,Other,12,0,0,63.901676947,1,35,40.594851726
0,41600,,48319,DebtCon,Other,,5,,113.79890685,,20,29.041253408
0,48900,41260,102771,HomeImp,Self,8,0,0,192.2261774,3,35,41.218714523
1,61400,46126,83800,,Other,33,0,1,339.9,1,23,
;
run;

data &lib..New_base;
	set &lib..credit;
	
						/** -- Traitement des variables Continues : imputation par la median -- **/

	if LOAN = . then LOAN = 16300.00;
	if MORTDUE = .  then MORTDUE = 65019.00;
	if VALUE = . then VALUE = 89235.50;
	if YOJ = . then YOJ = 7.00;
	if CLAGE = . then CLAGE = 173.47;
	if CLNO = . then CLNO = 20.00;
	if DEBTINC = . then DEBTINC = 34.82;

						/** -- Traitement des variables Binaire : imputation par la valeur modale -- **/

	if DEROG = . then DEROG = 0;
	if DELINQ = . then DELINQ = 0;
	if NINQ = . then NINQ = 0;

						/** -- Traitement des variables Categorielle : imputation par la classe Unkown-- **/

	if REASON = " " then REASON = "Unkown";
	if JOB = " " then JOB = "Unkown";

run;
data &lib..echantillon_analyse;
	set &lib..New_base ;
	LVT = MORTDUE / VALUE;
RUN;
data &lib..echantillon_final;
	set &lib..echantillon_analyse;

	/* Construction des classe pour la variable DEBTINC */
	if 5.07 <= DEBTINC < 34.82 and 34.82 < DEBTINC < 41.33 then DEBTINC_class = "grp1 " ;
	else if DEBTINC = 34.82 then DEBTINC_class = "grp2" ;
	else if 41.33 <= DEBTINC <= 203.31 then DEBTINC_class = "grp3" ;
	else DEBTINC_class = "grp4";

	/* Construction des classe pour la variable DEROG */
	if DEROG = 0 and 34.82 < DEROG < 41.33 then DEROG_class = "grp1 " ;
	else if DEROG = 1 then DEROG_class = "grp2" ;
	else if 2 <= DEROG <= 10 then DEROG_class = "grp3" ;
	else DEROG_class = "grp4" ;

	/* Construction des classe pour la variable DELINQ */
	if DELINQ =0 then DELINQ_class = "grp1" ;
	else if DELINQ = 1  then DELINQ_class = "grp2" ;
	else if  2 <= DELINQ <= 15 then DELINQ_class = "grp3";
	else DELINQ_class = "grp4";

	/* Construction des classe pour la variable NINQ */
	if 0<= NINQ <= 1 then NINQ_class = "grp1" ;
	else if 2 <= NINQ <= 3 then NINQ_class = "grp2" ;
	else if  4 <= NINQ <= 17 then NINQ_class = "grp3" ;
	else NINQ_class = "grp4";

	/* Construction des classe pour la variable VALUE  */
	if 8000 <= VALUE <= 46045 and 89235.5 <= VALUE <= 96637 then VALUE_class = "grp1" ;
	else if 46053 <= VALUE <= 89231 and 119019 <= VALUE <= 855909 then VALUE_class = "grp2" ;
	else if 96642 <= VALUE <= 119000 then VALUE_class = "grp3";
	else VALUE_class = "grp4";

	/* Construction des classe pour la variable CLNO  */
	if 15 <= CLNO <= 16 and 24 <= CLNO <= 26 then CLNO_class = "grp1" ;
	else if 9 <= CLNO <= 14 and 17 <= CLNO <= 23 and 27 <= CLNO <= 71 then CLNO_class = "grp2" ;
	else if 0 <= CLNO <= 8 then CLNO_class = "grp3";
	else CLNO_class = "grp4";

	/* Construction des classe pour la variable LOAN */
	if 1100 <= LOAN <= 7000 then LOAN_class = "grp1";
	else if 7100 <= LOAN <= 11000 and  14900 <= LOAN <= 16300 and  32800 <= LOAN <= 89900 then LOAN_class = "grp2";
	else if 11100 <= LOAN <= 14800 and 18400 <= LOAN <= 20700 and 23400 <= LOAN <= 28200 then LOAN_class = "grp3" ; 
	else if 16400 <= LOAN <= 18300 and 20800 <= LOAN <= 23300 and 26300 <= LOAN <= 32700 then LOAN_class = "grp4";
	else LOAN_class = "grp5";

	/* Construction des classe pour la variable YOJ */
	if 6.5 <= YOJ <= 7 and 22 <= YOJ <= 41  then YOJ_class = "grp1";
	else if 5 <= YOJ <= 6 and 7.2 <= YOJ <= 8 and 8.3 <= YOJ <= 9.9 and 16 <= YOJ <= 21 then YOJ_class = "grp2";
	else if 0 <= YOJ <= 1.9 and 10 <= YOJ <= 15 then YOJ_class ="grp3";
	else if 2 <= YOJ <= 4.6 then YOJ_class ="grp4";
	else YOJ_class ="grp5";

	/* Construction des classe pour la variable CLAGE */
	if 0 <= CLAGE <= 81.22 then CLAGE_class = "grp1";
	else if 81.23 <= CLAGE <= 156.67 then CLAGE_class = "grp2";
	else if 156.68 <= CLAGE <= 184.55 then CLAGE_class = "grp3";
	else if 184.56 <= CLAGE <= 256.63 then CLAGE_class = "grp4";
	else if 256.64 <= CLAGE <= 1168.23 then CLAGE_class = "grp5";
	else CLAGE_class = "grp6";

	/* Construction des classe pour la variable JOB */
	if JOB in ("Mgr","Other") then JOB_class = "MGR - OTHER" ;
	else if JOB in ("Sales","Self") then JOB_class = "SALES - SELF" ;
	else if JOB in ("Unkown") then JOB_class = "Unkown" ;
	else JOB_class = "OFFICE - PROFEXE" ;

	/* Construction des classe pour la variable REASON */
	if REASON in ("HOMELMP") then REASON_class = "HOMELMP" ;
	else REASON_class = "DebtCon - Unkown" ;

	/* Construction des classe pour la variable LVT */
	if 0.57 <= LVT <= 0.63 and 0.76 <= LVT <= 0.78 and 0.85 <= LVT <= 0.93 then LVT_class = "grp1" ;
	else if 0.64 <= LVT < 0.67 and 0.81 <= LVT <= 0.85 then LVT_class = "grp2";
	else if 0.68 <= LVT < 0.7 and 0.73 < LVT <= 0.76 and 0.79 <= LVT <= 0.81 then LVT_class = "grp3";
	else if  0.02 <= LVT <= 0.56 and  0.71 <= LVT <= 0.73 and  0.94 <= LVT <= 7.38 then LVT_class = "grp4" ;
	else LVT_class = "grp5";

	selected = 1;
run ;
data training testing; 
	set &lib..echantillon_final nobs = nobs; 
	if _n_ <= .80*nobs then output &lib..training; 
	else output &lib..testing; 
run;

								 /******************/
								/** Modélisation **/
							   /******************/
	
%let var_selected = DEBTINC_class DEROG_class DELINQ_class LOAN_class 
VALUE_class YOJ_class LVT_class CLNO_class JOB_class REASON;
		/** -- Modèle logistique -- **/

PROC LOGISTIC DATA=&lib..training ;
class &var_selected./PARAM=glm ;
MODEL BAD (event='1') = &var_selected./ 
	LINK= LOGIT 										/*specification du modele utiliser ici logit*/
	ALPHA= 0.05 										/*seuil pour la construction d'IC*/
	selection = stepwise 								/*methode de selection des varaible*/
	outroc=Tab_Roc_train  								/*output d'uen table pour la constructio de la courbe de roc*/
	ctable   								            /*output d'uen table de matrice de confusion*/
	sle=0.05   								            /*seuil de significativité de variable à retenir dans le modele*/
	rsquare   								            /*obtention du R² pour l'evaluation du modèle*/
	lackfit; 											/*obtention de la la statistique de lift pour l'evaluation du modèle*/
	OUTPUT OUT = &lib..resultat_train					/*preciser le fait qu'on souhaite obtenir les resultat en sortie dans une table*/
	PROB = probpred_train 								/*probabilité permettant de decidé de la classe predite*/
	XBETA = Y_etoile_train								/*valeur des coef permetant de calculer le odds ration en faisant odd = exp(Y_etoile_train)*/
	PREDICTED=Y_pred_train;  							/*valeur des Y_pred*/
RUN;


								 /**************************/
								/**  Analyse du Modèle   **/
