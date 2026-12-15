<img width="449" height="77" alt="image" src="https://github.com/user-attachments/assets/06c2d988-d878-49dd-9d36-576cf89d473a" />Šiame projekte analizuojami realūs pacientų klinikiniai duomenys: amžius, lytis, cholesterolio lygis, kraujo spaudimas ir kiti veiksniai, susiję su širdies ligomis. Pagrindinis duomenų rinkinio kintamasis - širdies ligos diagnozė (serga / neserga), jos pagrindu buvo atliekamas statistinių hipotezių tikrinimas.

Tikrinamos dviejų rūšių hipotezės: 
- hipotezė apie dviejų imčių vidurkių lygybę, pavyzdžiui, reikėjo išsiaiškinti, ar amžiaus vidurkiai tarp vyrų ir moterų sutampa; šiam faktui patikrinti nesunku realizuoti Stjudento t testą dviem imtims; 
- hipotezė apie požymių nepriklausomumą, pavyzdžiui, reikėjo patikrinti, ar sergamumas širdies ligomis priklauso nuo paciento lyties; tokioms hipotezėms buvo pritaikytas chi-kvadrato testas.

Skačiavimams atlikti buvo naudojama programavimo kalba „R“, tačiau svarbu paminėti, kad šiame projekte ne tik pritaikomos „R“ funkcijos, gaunami rezultatai ir suformuluojamos išvados. Tai atliekama tik išsamiai aprašius teoriją apie hipotezių tikrinimą. Teorinėje dalyje galima rasti nemažai informacijos, kaip tikrinti vieno ar kito tipo hipotezę: kokią statistiką reikia apskaičiuoti ir kodėl, kokiais būdais galima priimti ar atmesti hipotezę ir panašiai. Siekiant parodyti teorijos ir praktikos ryšį hipotezės buvo patikrintos dviem būdais: 
- naudojant teorines formules statistikai apskaičiuoti, kritinei sričiai sudaryti; 
- naudojant „R“ standartines funkcijas „t.test()“ ar „chisq.test()“.

Buvo įsitikinta, kad tiek teoriniai skaičiavimai, tiek specialiai sukurtos funkcijos duoda tą patį rezultatą.

Programavimo kalba „R“ - daugiausia statistiniams metodams skirta kalba, todėl natūralu, kad ji turi tam tikrų apribojimų grafiniam duomenų pavaizdavimui. Todėl faile „Duomenu-rinkinio-vizualizacija.pdf“ suteikiama šiek tiek daugiau „vaizdinės“ informacijos apie duomenų rinkinį. Pateikiamos kelios diagramos, kurios savotiškai atskleidžia ryšį tarp kintamųjų ir kurios leidžia susidaryti bendrą įspūdį apie duomenų rinkinį. Grafikams kurti buvo panaudotos specialiai tam sukurtos programos „Flourish“ ir „Orange“.
