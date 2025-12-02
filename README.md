# mypond-zooplankton
Zooplankton communities are shaped by fish and urban cover in private garden and public urban ponds

Description of the data and file structure

Title: Zooplankton communities are shaped by fish and urban cover in private garden and public urban ponds
Thu-Hương Huỳnh1,2,3, Csaba F. Vad1,3, Barbara Barta1,3, Beáta Szabó1,3, Bence Buttyán4, Andrew J. Hamer1,3, Irene Tornero5,6, Zsuzsanna Márton1,3, Márton Uhrin1,2,3, Zsófia Horváth1,3. 

1Institute of Aquatic Ecology, HUN-REN Centre for Ecological Research, Budapest, Hungary

2Doctoral School of Biology, Institute of Biology, Eötvös Loránd University, Budapest, Hungary

3National Multidisciplinary Laboratory for Climate Change, HUN-REN Centre for Ecological Research, Budapest, Hungary

4Department of Biology, Lund University, Lund, Sweden

5GRECO, Institute of Aquatic Ecology, University of Girona

6Department of Zoology, Faculty of Biology, University of Seville, Seville, Spain

Corresponding author: Thu-Hương Huỳnh; huynh.huong@ecolres.hu

## Abstract

As cities expand globally, the ratio of artificial to natural freshwater habitats is increasing. Yet, while urban ponds in public areas have been the subject of an increasing number of biodiversity studies, the biota of garden ponds, particularly their zooplankton communities, remains largely unknown. We tested whether smaller, privately managed garden ponds can support zooplankton communities comparable to larger urban ponds and contribute to urban aquatic biodiversity. We also assessed how garden and urban ponds respond to urbanisation and fish presence in terms of density, diversity, and community composition. Garden ponds hosted lower local and regional richness compared to urban ponds, particularly for Cladocera and Copepoda, and were more strongly dominated by Rotifera. Even so, more than half of all zooplankton species were shared between the two pond types, with unique species in each. Urbanisation increased rotifer and reduced microcrustacean density in urban ponds, while garden pond communities were largely unaffected, likely due to buffering by surrounding private greenery. Species richness did not show any relationship with urbanisation in either pond type. Among local environmental variables, fish presence played an important role in shaping zooplankton communities in both urban and garden ponds. Our study provides the first systematic study of garden pond zooplankton and highlights the complementary roles of urban and garden ponds in maintaining aquatic biodiversity within urban landscapes.


## Brief summary

These datasets contain the Rcodes and the raw data, including: (1) zooplankton species data, (2) Water physico-chemiscal data, (3) Cordinators of the ponds where we collected the samples, (4) Landscape cover data which were extracted from the Ecosystem Map in Hungary. Details can be found in the script and and .txt files

### Files and variables

File: fisheffect_figure7.R

Description:  This is the code to produce the figure 7 in the manuscript. This codes include the GML models, and extract the estimated mean to comapare the effects of fish and pond type on zooplankton density for three groups: Copepoda, Cladocera, and Rotifer

File: indicator_plot.R

Description: This code is using the IndVal() from 'multipatt' function to identify species significantly associated with each pond type. After that we generated the barplot to visualize the density of  the identified indicator species in the two pond types.

File: lm_figure5.R

Description: This is use to test the effects of urban cover on zooplankton density and species richness, we ran multiple linear regression models and visualised the fitted lines with the ‘geom_smooth(method=’lm’)’ function. We also included the interaction term between the urban cover and pond types.

File: Mobr_figure3.R

Description: We compare zooplankton diversity between garden and urban ponds based on observed species richness using the ‘get_mob_stats’ function from the ‘mobr’ package

File: Newurbancalcuation_lm.R

Description:   This is the calculation of the propotion of urban cover within 1 km buffer

File: physocochemiscal.R

Description: We do the pre-selection for the environmental data using cor() and VIF

File: Ternary_plot.R

Description: We compare the relative share of the three main zooplankton groups (Rotifera, Cladocera, Copepoda) across pond types, we generated a ternary diagram with the ‘ggtern’ function from the ‘ggtern’ package using the relative abundance in each sample

File: Vendiagram.R

Description: We visualise the number of shared and unique zooplankton species between garden and urban ponds, we created Venn diagrams using the ‘venn.diagram’ function

File: physicochemiscal.txt

Description:  This data includes al the measurement variables both on-site and in the labotory 

Variables

Type: Type of the ponds: Garden vs. Urban

Code: The pond ID

Open water: The propotion of area free of macrophytes

Chla: maximum fluorescence yield, Chla; a.u.) as a proxy for total phytoplankton biomass with a handheld fluorometer

Age: 

Temp:

DO:

TOC:

TP:

TN:

Na:

Mg:

K:

Ca:

Cl:

SO4:

Al:

As:

B:

Ba:

Cr :

Cu:

Fe :

Li :

Mn:

Ni:

Pb:

Zn :

pH:

conductivity :

Size:

File: coords.txt

Description: This data contain the information of 90 pond cordinations

Variables

Pond ID:

Type:

Lat:

Lon:

File: env.txt

Description: This data includes the detail of the env data which was used for the dbRDA analysis

Variables

Pond ID:

Type:

OW:

Fish:

Age:

Nat:

Conc:

Pr:

ChlA:

TOC:

TN:

TP:

pH:

Cond:

Dep:

Area:

File: newurban.txt

Description: This is the calucation of % of urban cover

Variables

ID:

Type :

urbanpx:

urban%:

File: zooplankton.txt

Description: The density of all the zooplankton species 

Variables

ID:

Type:

Function:

AnuFis:

AscVol:

AspBri:

Blesp:

BraAng:

BraCal:

BraDiv:

BraQua:

BraUrc:

BraVar:

BraPli:

Brasp:

CepMis:

CepGib:

CepTin:

CepOvi:

CepSte:

CepBig:

Cepsp:

ColAdr:

ColCol:

Colsp:

LecArc:

LecBul:

LecLun:

LecRis:

LecUla:

LecCor:

LecCur:

LecTud:

LecUng:

Lecsp:

LepAcu:

LepOva:

LepPat:

LepEll:

Lepsp:

EucDil:

Eucsp:

EosEhr:

FilLon:

Filter:

Filsp:

Hexsp:

KerTes:

KerVal:

KerCoc:

KerQua:

KerTec:

PolRem:

PlaQua:

MonArn:

MonAeq:

MytVen:

MytMuc:

Mytsp:

NotAcu:

NoCau:

NotSqu:

Pomsp:

TesEll:

TesPan:

Tessp:

TriPoc:

TriBic:

Trisp:

SquMut:

SynPec:

SynSty:

Synsp:

Rotsp:

AloCos:

AloGul:

AloInt:

AloRec:

Alosp:

BosTri:

BosPin:

CerLat:

CerPul:

CerRen:

Cersp:

ChySph:

ChyOva:

Chysp:

DapAmb:

DapCul:

DapCur:

DapLon:

DapMag:

DapPul:

Dapsp:

IlySor:

MoiMic:

PleAnd:

PleDen:

ScaMuc:

SimVet:

SimExp:

Clasp:

EudGra:

MixKup:

Calsp:

Harsp:

Ancsp:

CycIni:

CycStr:

CycViv:

Cycsp :

CryBic:

DiaBic:

EucSer:

EucMac:

EurVel:

MacAlb:

MesLeu:

MegVir:

MicVar:

ParFim:

TheCra:

TheOit:

Cyclopoidasp:

Nausp:

Code/software

You can find the code in the files
