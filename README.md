# Kaanon ja kontrapunkti – ensimmäinen toteutus

R-ohjelma etsii 2–4-äänisiä kaanoneita ja eri teemojen kontrapunkteja. Uusi toteutus on itsenäinen eikä tarvitse vanhaa MusicTheoryScriptsForR.R-tiedostoa. Alkuperäistä algoritmia ei muuteta.

## Käynnistys

Avaa R tässä projektikansiossa ja suorita:

```r
shiny::runApp('.')
```

Käyttöliittymässä voi ladata MIDI-, MusicXML- tai pakatun MXL-tiedoston, valita teemajaon, äänimäärän, I/R/RI-muunnokset, rytmikertoimet, viiveet, transpositiot ja korjausasetukset. O on aina käytössä. Tulokset näkyvät taulukkona ja sävelkorkeuskuvana. Kaikki palautetut ratkaisut voi ladata yhdessä MIDI- tai MusicXML-tiedostossa. Raportin voi ladata erikseen. RStudiossa voi käyttää myös **Tallenna MusicXML projektikansioon** -painiketta: se kirjoittaa oikean `.musicxml`-tiedoston suoraan projektin `output/`-kansioon ja näyttää tiedoston koko polun. Yksilöllinen tiedostonimi estää vanhojen tulosten korvaamisen. Selainlataukset käyttävät erikseen määritettyä tiedostotyyppiä, ja ne rekisteröidään myös painikkeiden ollessa näkymän ulkopuolella.

Tarvitaan R, Shiny-paketti ja komentopolusta löytyvä Python 3. MusicXML-vienti ei tarvitse Python 3.9:n `math.lcm`- tai `ElementTree.indent`-funktioita, joten myös vanhempi RStudion löytämä Python toimii. Tiedostojen luku ja vienti käyttävät vain Pythonin vakiokirjastoa. Käyttöliittymä tekee haun paikallisessa R-prosessissa, joten se odottaa haun valmistumista aikarajaan asti.

## Hakujen palauttaminen

Shiny tallentaa syötteen ja hakutulokset projektin `output/searches/`-kansioon.
Selainikkunan sulkeminen tai yhteyden katkeaminen ei pysäytä hakua. Kun avaat
sovelluksen uudelleen, uusin haku tai sen tulokset avautuvat automaattisesti.
Aiemmat haut löytyvät kohdasta **Tallennetut haut**. Samasta kohdasta voit
tyhjentää tulosnäkymän tai poistaa uusimman haun automaattisen avaamisen.
Näkymän tyhjentäminen säilyttää haut levyllä ja antaa käynnissä olevan
haun jatkua.

Ratkaisu- ja ratkaisupankkihaku tallentaa ensimmäisen hyväksytyn ratkaisun sekä
sen jälkeen uusia ratkaisuja noin viiden sekunnin välein. Jos hakuprosessi
keskeytyy ennen lopputuloksen tallennusta, sovellus voi palauttaa viimeksi
tallennetut osatulokset. **Pysäytä generointi** tallentaa tavallisen
ratkaisuhaun tai ratkaisupankin generoinnin hakutilan tulosten lisäksi.
Valitse **Jatka pysäytettyä hakua**, kun pysäytys on valmistunut. Voit myös
avata aiemman haun kohdasta **Tallennetut haut** ja jatkaa siitä.

Jatko käyttää alkuperäistä syötettä, hakujärjestystä ja sääntöjä. Aiemmat
ratkaisut ja laskurit säilyvät. Alkuperäinen aika- ja ehdokasraja antaa
jokaiselle jatkoajolle uuden budjetin. Sama toiminto on käytettävissä, jos
haku jäi kesken näihin rajoihin. Jatkaminen edellyttää tallennettua
hakutilaa, joka syntyy hallitussa pysäytyksessä tai haun päättyessä
rajaan. Suorasta ketjuhausta, pankin liitoshausta ja vanhoista hauista
voi avata tallennetut tulokset.

## Haun suorituskyky

**Karsi liian lyhyet yhteissoinnit ajoitusluokittain** ohittaa saman ajoituksen
peräkkäisiä transpositioita yhdessä, kun edes teemojen kattama yhteinen
aikaväli ei voi täyttää yhteissoinnin vähimmäiskestoa. Mahdollisille
ehdokkaille tehdään edelleen kaikki sävelkorkeudesta riippuvat tarkistukset.
Ensimmäisten hylkäyssyiden jakauma voi muuttua, koska ajoituksen yläraja
tarkistetaan aiemmin.

**Rinnakkaisia liitostarkistajia** on käytettävissä ratkaisupankkia
ketjutettaessa macOS:ssä ja Linuxissa. Oletusarvo 1 sopii pienille
ratkaisupankeille. Isossa pankissa voi kokeilla esimerkiksi arvoa 2 tai 4.
Jatkot käsitellään samassa vuorottelujärjestyksessä kuin yhden prosessin
haussa. Aikarajalla ehtivien liitosten määrä voi vaihdella.

C-kiihdytyksen sisältävän hakumoottorin voi asentaa projektin juuresta
komentorivillä. Asennus edellyttää R:n käyttämää C-kääntäjää.

```sh
R CMD INSTALL .
```

Asennettua tavukäännettyä moottoria voi käyttää R:ssä kutsulla
`kaanon::kaanon_generate(teemat, asetukset)`. Shiny käyttää asennetun
paketin C-rutiineja automaattisesti ja lukee hakulogiikan projektin
lähdekoodista. Voit vertailla puhdasta R-toteutusta asettamalla ennen
käynnistystä `Sys.setenv(KAANON_NATIVE = "0")`. Palauta automaattinen valinta
kutsulla `Sys.unsetenv("KAANON_NATIVE")`. Asenna paketti uudelleen, kun
sen C-lähdekoodia päivitetään.

## Säkeet peräkkäisinä kaanoneina

Valinta **Säkeet peräkkäisinä kaksiäänisinä kaanoneina** käsittelee yhden syötemelodian säkeet niiden alkuperäisessä järjestyksessä. Anna **Tahteja säejaksossa**, esimerkiksi 5: säkeet alkavat tahdeista 1, 6, 11 jne. Lopputauot säilyvät jaksoissa. Kokonaan tyhjät jaksot ohitetaan kuten tavallisessa teemajaossa. Valitse monistemmaisesta tiedostosta yksi melodialinja.

Valinta **Sama alkuintervalli kaikissa säkeissä** on oletuksena käytössä. Kun sen poistaa, kullekin säkeelle kokeillaan erikseen transpositiolistan alkuintervalleja. Jokainen säe on edelleen oma kaksiääninen kokonaisuutensa, mutta kokonaisuus ei silloin ole yhden kiinteän transposition kaanon. Säekohtaiset transpositiot kirjataan asetuksiin ja MusicXML-/MIDI-merkintöihin. Muuten tasavertaisten ketjujen järjestyksessä suositaan pienempää äänten sävelkorkeusliikettä säerajojen yli. Tämä on pehmeä tasapistesääntö, ei uusi hylkäysperuste. Sisääntuloviive, sallittu O/I/R/RI-muoto ja rytmikerroin voivat vaihdella säkeittäin. Tila käyttää aina kahta ääntä ja kaanonhakua; tavalliset ääni- ja hakuvalinnat väistyvät tämän tilan ajaksi.

**Sallittuja harmoniavirheitä kussakin säkeessä** on säekohtainen raja. Jos raja on 2 ja säkeitä 4, kokonaisuuden virhesumma saa olla esimerkiksi 8, kun jokaisessa säkeessä on enintään 2 virhettä. Muut hyväksymissäännöt sekä mahdolliset sävelkorjaukset tarkastetaan kullekin säkeelle erikseen. Säerajojen välisiä melodisia hyppyjä ja äänenkuljetusliikkeitä ei tässä tilassa arvioida yhtenä jatkuvana kaanonmuotona.

Säkeet yhdistetään yhdeksi MIDI- tai MusicXML-ratkaisuksi ilman ylimääräisiä välitaukoja, kun vastaääni mahtuu säejaksoon. Jos vastaäänen viive tai augmentaatio pidentää säettä jakson yli, seuraava säe aloitetaan vasta edellisen molempien äänten loputtua seuraavalta vapaalta tahtirajalta. Näin nuotit eivät mene saman stemman sisällä päällekkäin. Alkuperäisiä nuottikestoja ei lyhennetä. Ratkaisujen välinen vientitauko koskee kokonaisia säeketjuja.

Kaikille säkeille on löydyttävä ratkaisu valitun intervalliperiaatteen mukaan; keskeneräistä ketjua ei palauteta kokonaisena ratkaisuna. Säehaku etenee kahdessa vaiheessa. Ensin `first_solution`-kierros etsii vain yhden hyväksyttävän vaihtoehdon kullekin säkeelle ja jakaa sekä ajan että ehdokasbudjetin jäljellä olevien säehakujen kesken. Kun kaikki säkeet on ratkaistu, ensimmäinen kokonainen ketju säilytetään heti. Vasta sen jälkeen `improvement`-kierros käyttää jäljellä olevan budjetin lisävaihtoehtoihin ja hyvyysjärjestyksen parantamiseen. Lisähaku ei voi hävittää jo löydettyä kokonaista ratkaisua. Yhteistä transpositiota vaativassa tilassa tämä tehdään kullekin kokeiltavalle transpositiolle; vaihtuvassa tilassa kaikille säkeille etsitään ensin ratkaisu sallituista intervalleista.

Debugraportissa ensimmäisen kierroksen `result_limit` tarkoittaa onnistunutta pysäytystä yhden paikallisen ratkaisun löydyttyä. Raportti näyttää myös ensimmäisen kokonaisen ketjun löytymisajan. Koko haun lopetussyy erottaa `candidate_limit`-ehdokasrajan ja `scan_time_limit`-aikarajan paikallisten hakujen kesken jäämisestä. Aikarajalla tyhjä tulos ei todista, ettei yhteistä transpositiota voisi löytyä. Yhdistelmiä pidetään rajattu, hyvyysjärjestyksessä valittu määrä: tämä on löytyneiden säeratkaisujen yhdistely, ei kaikkien mahdollisten ketjujen tyhjentävä optimointi. `phrase_search_complete` tarkoittaa säekohtaisten hakujen valmistumista valituilla rajoilla; `search_limit` kertoo kesken jääneistä hauista.

R-rajapinta: `kaanon_phrase_chain(syote, bars=5, options=kaanon_options(voices=2, mode='canon', max_harmony_errors=2), same_transposition=FALSE)` (TRUE pitää alkuintervallin yhteisenä). Tulos on tavallinen vientikelpoinen tulosolio; kunkin kokonaisuuden `phrases`-kenttä sisältää erillisten säkeiden ajat, asetukset ja arviot. MusicXML- ja MIDI-merkinnät näyttävät myös myöhempien säkeiden alut. Kaikki uudet käyttöliittymävalinnat tallentuvat asetuksiin.

## Päällekkäiset äänet viennissä

**Kirjoita samanaikaiset identtiset äänet vain kerran** poistaa ratkaisun kokonaiset unisonokahdennukset nuotinnoksesta. Valinta **Yhdistä myös samanaikaiset oktaavikahdennukset** tekee saman, kun säveljonojen ero on koko ajan sama määrä oktaaveja. Käyttöliittymässä molemmat ovat oletuksena käytössä; R-viennissä vastaavat parametrit ovat `merge_duplicates=TRUE` ja `merge_octaves=FALSE` (oktaavien yhdistäminen vaatii erillisen TRUE-arvon).

Verrataan koko äänen alkuaikoja, kestoja ja sävelkorkeuksia. Pelkkä sama teeman nimi tai osittainen samankaltaisuus ei riitä. Eri alkuajalla tuleva kaanonääni säilyy. Ensimmäinen vastaavista äänistä jää kirjoitettavaksi alkuperäiseen rekisteriinsä; jäljelle jäävät äänet numeroidaan peräkkäin. Vanhasta hakutuloksesta vientiin tehtävä pienempiääninen alivariantti säilyy. Uusi haku ei enää hyväksy unisono- tai oktaavikaksinnusta erillisen äänen paikalle. Jos samassa tiedostossa on myös aidosti neliäänisiä ratkaisuja, yhteisessä partituurissa voi edelleen olla neljä viivastoa, mutta kahdennettua ääntä ei kirjoiteta uudelleen.

Tämä muutos koskee MIDI- ja MusicXML-vientiä. Haku, hyvyysjärjestys sekä virhe- ja muutosluvut perustuvat edelleen alkuperäiseen ratkaisuun. Vientimerkintä näyttää kirjoitetun ja alkuperäisen äänimäärän sekä yhdistettyjen äänten kartan. RDS-raportissa alkuperäinen aineisto säilyy `notes`-kentässä ja kirjoitettava aineisto `export_notes`-kentässä. Valinnat tallentuvat asetuksiin.

## Hyvyysjärjestys ja parhaiden vienti

Kaikki hyväksyttävät ratkaisut järjestetään ennen näytettävän enimmäismäärän rajaamista. Vähemmän harmoniavirheitä on aina parempi. Sen jälkeen voi valita painotuksen:

- **Säilytä teema mahdollisimman tarkasti** (`ranking='balanced'`): vähemmän muutettuja lähdesäveliä, pienempi kokonaismuutos, suurempi kestopainotettu konsonanssi ja pidempi kaikkien äänten yhteissointi.
- **Suosi konsonoivaa yhteissointia** (`ranking='consonance'`): suurempi kestopainotettu konsonanssi, vähemmän lähdesävelmuutoksia, pienempi kokonaismuutos ja pidempi yhteissointi.
- **Suosi pitkää kaikkien äänten yhteissointia** (`ranking='overlap'`): pidempi yhteissointi, vähemmän lähdesävelmuutoksia, pienempi kokonaismuutos ja suurempi konsonanssi.

Kriteerit ovat tärkeysjärjestyksessä: aiempi kriteeri ratkaisee ennen seuraavaa. Painotus valitaan ennen hakua. Täysin tasavertaiset ratkaisut säilyttävät löytöjärjestyksensä. Hyvyys tarkoittaa näitä mitattavia ominaisuuksia; arvio ei ole yleinen sävellyksellisen laadun mittari.

**Näytä enintään parasta ratkaisua** rajaa hausta palautettavan listan. Viennin erillinen **Vie enintään näin monta parasta ratkaisua** (oletus 10) määrää MIDI-, MusicXML- ja raporttitulosteiden määrän listan alusta. Vientimäärää voi muuttaa ilman uutta hakua. R-rajapinnassa vastaava valinta on `kaanon_write(tulos,polku,best_n=10)`. Jos ratkaisuja on vähemmän, viedään kaikki saatavilla olevat.

Ratkaisumäärään pysäyttävä nopea haku kannattaa jättää pois, kun halutaan vertailla laajempaa joukkoa. Parhaat tarkoittavat aina parhaimpia haussa löytyneiden joukosta, eivät todistetusti koko hakuavaruuden parhaita.

## Neliääninen kontrapunktiketju

Valitse sivupalkista **Neliääninen kontrapunktiketju**. Aseta **Ratkaisupankin enimmäiskoko** ja valitse **Muodosta ratkaisut**. Haku käyttää valittuja muotoja ja rytmikertoimia myös nelikon aloitusteemassa. Syötteen voi jakaa lyhyemmiksi teemoiksi poistamalla valinnan **Koko melodia yhtenä teemana**.

**Arvo haun alun teemajärjestys** arpoo kerran, missä järjestyksessä teemat tulevat ensimmäisen nelikkohaun kokeiluihin. Teemat säilyttävät tunnuksensa, ja arvottu järjestys näkyy diagnostiikassa. Suorassa ketjuhaussa arvonta koskee aloitusnelikkojen hakua. Seuraavan nelikon avaa edelleen ketjun viimeinen tarkka teemavariantti.

**Arvo pariehdokkaiden kokeilujärjestys** arpoo teemamuotojen, rytmikertoimien, viiveiden ja transpositioiden kokeilujärjestyksen uuden osahaun alussa. Keskeneräinen osahaku jatkaa samalla järjestyksellä seuraavalla vuorolla.

Ratkaisupankin haku vuorottelee heti alusta kaikkien sallittujen aloitusvarianttien välillä. Jokainen aloitus jatkaa siitä, mihin sen edellinen hakuvuoro jäi. Aika- ja ehdokasraja koskevat koko hakua. Jos löydettyjä nelikoita on enemmän kuin pankkiin mahtuu, pankki säilyttää vuorotellen eri aloitusten ratkaisuja ja suosii kunkin aloituksen kohdalla eri lopetuksia. **Ratkaisupankin teemavariantit** näyttää hakuvuoron saaneiden aloitusten määrän sekä pankissa olevien nelikkojen aloitukset ja yksiselitteiset lopetukset.

Valitse sen jälkeen tavoitepituus ja **Vapaa**, **Kasvava** tai **Vähenevä** sävelmäärä. **Ketjuta pankin ratkaisut** käyttää viimeksi luotua pankkia, joten voit kokeilla eri suuntia ilman uutta kontrapunktihakua. Kasvava ja vähenevä vaativat tiukan eron jokaisen kahden peräkkäisen nelikon välillä. Määrä on kunkin alkuperäisen nelikon nuottiesiintymien määrä ennen yhteisen teeman yhdistämistä. Tulostaulukko näyttää määrät järjestyksessä.

**Salli yli neljä yhtäaikaista ääntä liitoksissa** antaa uuden nelikon
kolmelle muulle äänelle omat äänipaikat. Yhteinen teema kirjoitetaan kerran.
Yhdistelmä tarkistetaan kokonaisuutena, vaikka uusi nelikko päättyisi ennen
aiemman satsin loppua. Harmoniavirhebudjetti on yhden nelikon raja kerrottuna
ketjun jaksojen määrällä. Yhteissoinnin vähimmäiskestoon lasketaan kohdat,
joissa soi vähintään neljä ääntä. Äänten risteämiskielto ja ääniparien
yhteissoivien nuottien vähimmäismäärä tarkistetaan nelikkoja luotaessa.
Tulostaulukko näyttää yhtä aikaa soivien äänten enimmäismäärän.

**Salli liitokset äänten taukoihin** sallii seuraavan nelikon nuotteja aiemman
nelikon äänen taukoihin, kun saman äänipaikan nuotit mahtuvat soimaan
peräkkäin. Ohjelma tarkistaa sävelhypyt myös silloin, kun ääni palaa
uuden nelikon nuotista aiemman nelikon seuraavaan nuottiin. Koko yhdistetyn
katkelman ja sijoitetun nelikon musiikkisäännöt tarkistetaan, ja eri
nelikoiden yhteissoinnille sovelletaan liitoskohdassa yhden nelikon
harmoniavirherajaa. Valinnan voi ottaa käyttöön myös valmiin pankin
ketjutuksessa.

Ketjutus pitää rajatun määrän vaihtoehtoja varianttien välisille siirtymille. Esimerkiksi nelikko, joka päättyy varianttiin `T3 / RI / 2x`, hakee jatkoa nelikoista, jotka alkavat juuri sillä muodolla ja rytmikertoimella. Tavoitepituuden jäädessä saavuttamatta sovellus näyttää pisimmät löydetyt ketjut tai yksittäiset nelikot. **Näytä ratkaisupankki** palauttaa alkuperäiset hakutulokset. Diagnostiikka näyttää varianttisiirtymien kattavuuden ja liitosyritysten määrän.

Kun vähintään kaksijaksoinen ketju on näkyvissä, **Etsi jatkonelikot** tekee uuden nelikkohaun ketjujen viimeisistä varianteista. Haussa käytetään pankin luomishetken sävellyssääntöjä sekä käyttöliittymän nykyistä aikarajaa. Löydetyt uudet nelikot lisätään samaan pankkiin erillisenä eränä. Valitse sitten **Ketjuta pankin ratkaisut**.

Vaihtoehto **Jatka ketjua haun aikana** rakentaa ketjun suoraan, kun painat **Muodosta ratkaisut**. Haku etsii aloitusnelikon ja tekee sitten uuden äänipareihin perustuvan nelikkohaun, jonka aloitus on ketjun viimeinen teemavariantti. Se kerää enintään viisi nelikkoa, jotka toimivat myös ketjun perään sijoitettuina, ja voi palata kokeilemaan muita hyväksyttyjä vaihtoehtoja, jos ketju ei jatku. Tässä tilassa kasvava tai vähenevä sävelmäärä on toive. Jos sopivaa sävelmäärää ei löydy, haku voi jatkua muulla nelikolla. Koko haulla on yhteinen aika- ja ehdokasraja. R-rajapinnassa sama toiminto on `kaanon_search_counterpoint_chain()`.

Suora jatkohaku karsii jo ääniä valittaessa haarat, joiden äänille ei löydy vapaita äänipaikkoja tai joiden sävelhypyt ylittävät rajan kaikissa vapaissa äänipaikoissa. Korjaustilassa sävelhypyt tarkistetaan liitoksessa korjatuilla sävelillä. Diagnostiikka erittelee äänten ajoitus- ja sävelhyppykarsinnat.

Suoran ketjuhaun osahaut jakavat ääniparien ja nelikoiden hyväksytyt ja hylätyt arviot, kun muunnokset, äänipaikat ja metri täsmäävät. Liitos arvioidaan suhteessa kyseiseen ketjuun. Välimuisti on yhteinen yhden käynnistyksen ajan, ja diagnostiikka kertoo sen osumamäärät. Jos viisi ensimmäistä aloitusnelikkoa eivät tuota riittävää ketjua, haku voi palata etsimään uusia aloitusnelikoita jäljellä olevalla budjetilla.

Viimeisenä alkava teema jatkuu seuraavan jakson aloitusteemana samassa äänessä ja soi liitoksessa kerran. Teeman rytmin, kestojen ja sävelkorkeuksien on täsmättävä kohdistuksen jälkeen. Haku voi transponoida koko seuraavan jakson ja vaihtaa muiden äänten paikkoja. Se tarkistaa, että kukin ääni pysyy yksiäänisenä, ja arvioi sijoitetun jakson sekä koko ketjun valituilla säännöillä. Koko ketjun harmoniavirhebudjetti on jaksokohtainen budjetti kerrottuna jaksojen määrällä. Ketjun metristen tarkistusten lähtökohtana on ensimmäisen jakson metri. MIDI- ja MusicXML-viennissä jaksot merkitään niiden aloituksiin.

R-rajapinnassa muodosta pankki kutsulla `kaanon_generate(teemat, asetukset, opening_variants=TRUE)` ja ketjuta se esimerkiksi kutsulla `kaanon_counterpoint_chain(teemat, asetukset, bank=pankki, segments=4, direction="increasing")`. Asetusten ja pankin pitää olla neljän äänen kontrapunktihakua varten. Jos pankkia ei anneta, funktio tekee myös nelikoiden haun.

## Nopeutettu haku

Lähtöteemoja käsitellään vuorotellen noin 0,1 sekunnin / enintään 100 muunnoskokeilun erissä. Jokaisen teeman hakupino ja seuraava kokeiltava muunnos säilyvät vuorojen välillä. Kaikille teemoille annetaan vuoro, jos kokonaisaika tai ehdokasraja ei täyty jo ennen sitä.

Teemamuunnokset muodostetaan laiskasti ja säilytetään muistissa. Jo valittujen äänten yhteinen soiva aika tarkastetaan ennen harmoniaa: jos se on liian lyhyt, haara ei voi kelvata lisä-ääniäkään lisäämällä. Ääniparien harmonia- ja äänenkuljetustulokset tallennetaan välimuistiin, ja uusia ääniä liitetään vain yhteisen harmoniavirhebudjetin sallimissa rajoissa. Lopullinen kokonaisuus käy aina läpi alkuperäisen kokonaisarvioinnin, mukaan lukien sointujoukkorajoitukset ja yhteissointien lukumäärä. Sävelkorjaushaussa parien alkuperäisiä virheitä ei käytetä ehdottomaan karsintaan, koska ne voivat korjaantua.

Valintaruutu **Pysäytä, kun enimmäismäärä ratkaisuja on löytynyt** (`stop_after_results=TRUE`) lopettaa haun heti ratkaisumäärän täyttyessä. Tila on tällöin `result_limit`. Oletuksena valinta on pois päältä, jolloin haku käyttää annetut rajat ja järjestää löydetyt ratkaisut kuten aiemmin. Nopea pysäytys ei lupaa löytää koko hakuavaruuden parhaita ratkaisuja.

Tulosolion `stats` kertoo käydyt lähtöteemat, muunnos- ja parivälimuistien osumat sekä aikakarsintojen määrän. Automaattinen vertailutesti varmistaa pienissä 2–4-äänisissä hauissa samat ratkaisut kuin kaikkien kokonaisten yhdistelmien suorassa läpikäynnissä.

## Miksi ratkaisuja ei löydy?

Tulosten alla avautuva **Miksi ratkaisuja ei löytynyt? / Haun diagnostiikka** näyttää lopetussyyn, käytetyt rajat, käydyt lähtöteemat ja yleisimmät karsintasyyt: kaksinnukset, ääniala, yhteissoinnin kesto ja lukumäärä, rinnakkaisliikkeet, risteämiset, hypyt ja harmoniavirheraja. Esimerkeissä näkyvät teema, lisättävä ääni, muunnos, rytmikerroin, viive, transpositio sekä mahdollinen virheen aika neljäsosina teeman/säkeen alusta.

Luvut kuvaavat haun karsittuja osahaaroja, eivät koko hakuavaruuden hylättyjen lopullisten ratkaisujen määrää. Varhaisessa karsinnassa kirjataan ensimmäinen ratkaiseva syy; samalla ehdokkaalla voi olla muitakin ongelmia. Välimuistissa olevankin päätöksen käyttö uudessa haarassa lasketaan kyseisen haaran karsinnaksi. Esimerkkejä säilytetään rajattu määrä, jotta lokitus ei kasva rajatta.

Säekaanonhaussa raportti näyttää jokaisen tehdyn säehaun alkuperäisen aloitustahdin, transposition (NA = vaihtuvat vaihtoehdot), ehdokas- ja ratkaisumäärät sekä lopetussyyn. Nollaan jäänyt säe estää koko ketjun muodostumisen. Kesken jäänyt säehaku ei todista ratkaisua mahdottomaksi; myöhempiä säkeitä ei välttämättä ole ehditty tutkia.

**Lataa debugraportti** toimii myös silloin, kun ratkaisuja on nolla. R-rajapinnassa vastaavat tiedot saa `kaanon_debug(tulos)`-funktiolla tai `tulos$diagnostics`-kentästä. Vanhoista ennen tämän ominaisuuden lisäämistä syntyneistä tuloksista tietoja ei voida palauttaa jälkikäteen.

## Haun seuranta

Nelikon alukkeiden joukkoluokkatarkistuksessa **Alukkeiden toleranssi (MIDI-tikkiä)** voi käsitellä 1–3 tikin sisällä alkavat MIDI-sävelet yhteisenä alukkeena. Toleranssi käyttää syötetiedoston tikkiresoluutiota. Esimerkiksi 480 tikin neljäsosalla kolmen tikin toleranssi on 3/480 neljäsosaa. Saman ryhmän ensimmäisen ja viimeisen nuotin ero voi olla enintään valittu toleranssi. Asetus vaikuttaa vain aluketarkistukseen.

Valitse **Ei kokonaisaikarajaa**, jos haluat haun jatkuvan tavoitteen, ehdokasrajan tai hakuvaihtoehtojen loppumiseen asti. Haku toimii taustalla. **Pysäytä generointi** päättää käynnissä olevan haun ja näyttää siihen mennessä löytyneet nelikot tai pisimmät ketjut. Suora ketjuhaku vuorottelee aloitusten välillä myös ilman kokonaisaikarajaa.

Oletusaikaraja on 240 sekuntia. Haun aikana päivittyvä Shiny-mittari näyttää vaiheen (teemayhdistelmät, sävelkorjaukset tai järjestäminen), kuluneen ajan, aikarajan, lähtöteeman numeron, tutkittujen kokonaisten ehdokkaiden määrän ja löytyneet ratkaisut. Korjausvaiheessa näytetään myös käsiteltyjen korjausehdokkaiden määrä. Palkki kuvaa käytettyä aikabudjettia; se ei ole hakupuun valmistumisprosentti eikä arvio jäljellä olevasta työajasta. Haku voi valmistua ennen aikarajaa.

R-rajapinnassa `kaanon_generate(..., progress=function(p) {...})` välittää samat tiedot ilman Shiny-riippuvuutta. Päivityksiä rajoitetaan noin viiteen sekunnissa vaiheenvaihtojen lisäksi.

## Asetusten säilyminen

Kaikki haku- ja vientiasetukset tallentuvat automaattisesti projektikansion `kaanon-asetukset.json`-tiedostoon heti valintojen muuttuessa. Tallennus ei vaadi hakua eikä ohjelman hallittua sulkemista. Asetukset palautuvat myös RStudion tai tietokoneen uudelleenkäynnistyksen jälkeen. Viimeisin muutettu asetusvalikoima on yhteinen tämän projektin ikkunoille. Nuottitiedosto valitaan uudelleen; hakutuloksia ei palauteta automaattisesti.

Jos asetustiedosto puuttuu tai on vioittunut, sovellus käynnistyy oletuksilla.

## Käyttö R-funktioilla

```r
source('R/kaanon.R')
syote <- kaanon_read('/polku/teemat.musicxml')
teemat <- kaanon_themes(syote, bars=4)
# Yksi pitkä melodia kokonaisuudessaan: bars=NULL.
# Valitse tarvittaessa syötteen stemmat: kaanon_read(polku, voices=c(1,2)).

asetukset <- kaanon_options(
  voices=3, mode='canon', forms=c('I','R','RI'),
  factors=c(0.5,1,2), delays=seq(1,8,by=0.5),
  transpositions=c(-12,-7,0,7,12),
  repair=TRUE, repair_mode='strict', max_shift=2,
  max_changes=4, repair_nodes=500,
  max_harmony_errors=0, max_results=10, seconds=30
)
tulos <- kaanon_generate(teemat,asetukset)
print(tulos)
if(length(tulos$results)) {
  kaanon_write(tulos,'tulokset.musicxml',gap_bars=1,time=c(4,4),tempo=60)
  kaanon_write(tulos,'tulokset.mid')
}
```

`examples/demo.R` muodostaa pienen esimerkin ilman syötetiedostoa. Suorita `Rscript examples/demo.R`. Esimerkkitulosteet ovat `examples/`-kansiossa.

## Musiikilliset periaatteet

- Aika mitataan neljäsosina; lähtötiedoston tempo ei vaikuta rytmien suhteisiin. MIDI-viennin tarkkuus on 9600 ticksiä neljäsosaa kohti.
- Kiinteä teemajako käyttää nuotinnoksen todellisia tahtirajoja. Esimerkiksi neljän tahdin teemat alkavat tahdeista 1, 5, 9 jne. Lopputauot säilyvät teemajakson pituudessa. Kokonaan tyhjä jakso ohitetaan. Teemarajan ylittävä nuotti katkaistaan rajan kohdalta.
- Yhden teeman tilassa koko valitun stemman ajallinen kehys säilyy. Monistemmaisessa syötteessä jokainen stemma muodostaa oman teemansa.
- I on kromaattinen inversio ensimmäisen sävelen ympäri. Akseli pysyy korjauksessa kiinteänä. R peilaa nuotit kestoineen koko teemajakson sisällä, jolloin lopputauko siirtyy alkuun. RI yhdistää nämä.
- Ensimmäinen ääni käyttää alkuperäistä teemaa alkuperäisellä korkeudella ja rytmillä. Muiden äänten parametrit ovat suhteessa siihen. Kaanonhaussa kaikki äänet ovat saman lähdeteeman johdannaisia; kontrapunktihaussa niitä voidaan valita eri teemoista.
- Saman säveljonon samanaikaiset unisono- ja oktaavikaksinnukset katsotaan yhdeksi teemaksi. Identtiset alkuajat ja kestot sekä koko ajan vakio, 12:lla jaollinen sävelkorkeusero tunnistetaan riippumatta teeman nimestä tai muunnostunnuksesta. Kaksinnus ei täytä erillisen äänen paikkaa: neliäänisessä haussa vaaditaan neljä näin erotettavaa ääntä. Eri alkuajalla tuleva kaanonääni säilyy erillisenä. Sama sääntö tarkastetaan myös korjausten jälkeen, eikä harmoniavirheiden salliminen ohita sitä. Oktaavitranspositiot valitaan eksplisiittisesti transpositiolistasta; ohjelma ei siirrä ääniä automaattisesti rekisteriin.
- Harmonia tarkastetaan kaikissa alkamis- ja päättymiskohdissa. Nuotti soi aikavälillä `[alku, loppu)`. Jokainen äänipari tarkastetaan.
- Oletuskonsonanssit ovat intervalliluokat 0, 3, 4, 7, 8 ja 9. Neljäsosametrin heikot loma- ja sivusävelet voidaan sallia R-rajapinnan `dissonances=TRUE`-valinnalla: asteittainen liike, konsonoivat päätepisteet ja liikkeen ajan paikallaan pysyvä toinen ääni vaaditaan. Pidätyssääntöjä ei ole vielä toteutettu.
- Käyttöliittymän **Salli epäiskujen intervallit asteikkoliikkeessä** (`allow_weak_steps=TRUE`) hyväksyy dissonoivan intervallin, kun jommankumman äänen kyseinen nuotti on yhtenäisen nousevan tai laskevan asteikkoliikkeen keskellä: tulo ja lähtö ovat kumpikin 1–2 puolisävelaskelta samaan suuntaan ilman taukoja. Intervallin lajia, toisen äänen paikallaan pysymistä tai ympäröivien intervallien konsonanssia ei tällöin vaadita. Sääntö toimii kaikissa äänipareissa 2–4-äänisessä satsissa, eikä hyväksyttyä dissonanssia lasketa harmoniavirheeksi.
- Epäiskut määritetään oletuksena automaattisesti (`metric_mode='auto'`) ensimmäisen äänen lähdeteeman tahtilajeista ja tahtirajoista. 3/4-, 3/8- ja muissa kolmen yksikön tahdeissa toinen ja kolmas isku ovat heikkoja; 4/4-tahdissa toinen ja neljäs isku ovat heikkoja. 6/8- ja 12/8-tahtien vahvat iskut ovat pisteellisten neljäsosien aluissa; 9/8:ssa ensimmäinen pääisku on vahva ja kaksi seuraavaa heikkoja. Alijaot ovat heikkoja. Teemajaossa metritiedot kohdistetaan teeman alkuun, vajaa alkutahti käsitellään kohotahtina ja tahtilajinvaihdokset huomioidaan. Jos satsi jatkuu lähdeteeman tahtikartan loppua pidemmälle, viimeistä tahtilajia jatketaan.
- Valinnalla `metric_mode='manual'` voi yhä määrittää oman vahvojen iskujen välin `strong_beat_period`-arvolla neljäsosina ensimmäisen äänen alusta. Arvo 2 vastaa 4/4-tahdin iskuja 1 ja 3; arvo 3 vastaa 3/4-tahdin ensimmäisiä iskuja. Jos suoraan `kaanon_evaluate`-funktiota kutsuttaessa ei anneta `meter`-tahtikarttaa, käytetään tätä säännöllistä ruudukkoa. Epäiskun nuotti ei saa jatkua seuraavan vahvan iskun yli. Sivusäveliä, hyppyjä tai tauon katkaisemaa liikettä sääntö ei hyväksy.
- Äänenkuljetusrajoitukset (esimerkiksi rinnakkaiskvintit) ja mahdollinen koko sävelluokkajoukon `allowed_sets`-rajaus ovat edelleen voimassa. Optio koskee intervallien harmoniavirheitä; se ei kytke näitä erillisiä rajoja pois.
- Rinnakkaiset kvintit ja oktaavit tunnistetaan samansuuntaisesta liikkeestä. Edellinen soiva intervalli muistetaan ääniparikohtaisesti myös nuottien päättymistapahtumien yli. MIDI-artikulaation lyhyet katkot eivät siten nollaa kieltoa: oletustoleranssi on 0,125 neljäsosaa (`parallel_gap_tolerance` R-rajapinnassa). Pidempi tauko katkaisee vertailun. Tämä tunnistus on erillinen epäiskudissonanssien hyväksymisestä, eikä harmoniavirheiden salliminen ohita rinnakkaiskieltoa. Rekisteri, suurin hyppy ja valinnainen risteämiskielto ovat ehdottomia sääntöjä. Risteämiskiellossa ääni 1 on ylin.
- `min_sonorities` määrittää yhteissointien vähimmäislukumäärän. Oletus 0 poistaa lukumäärärajan. Kaksiäänisessä lasketaan eri soivat nuottiparit, myös uusi nuotti aiemmin alkaneen, edelleen soivan nuotin kanssa. Pitkä muuttumaton sointi lasketaan kerran. Saman sävelkorkeuden uudelleen soittaminen on uusi nuotti ja muodostaa uuden parin.
- Kolmi- ja neliäänisessä `sonority_mode='intervals'` laskee kaikki eri nuottiparit, myös osittaisen yhteissoinnin aikana. `sonority_mode='chords'` laskee tilanteet, joissa kaikki valitun äänimäärän äänet soivat: kolmiäänisessä kolme, neliäänisessä neljä. Kunkin nuottiyhdistelmän lasketaan esiintyvän kerran; pelkkä sävelen päättyminen ei lisää jo lasketun parin määrää. Neljän äänen yhtäaikainen uusi sointu tuottaa yhden sointitapahtuman tai kuusi intervalliparia valinnan mukaan. Luku kertoo nuottiyhdistelmien määrän, ei erilaisten intervalliluokkien määrää. Harmonian hyväksyttävyys ja sallittu virheraja tarkastetaan edelleen erikseen.
- Sekä lukumäärärajan että kestorajan on täytyttävä. Lukumäärää ei yritetä kasvattaa sävelkorkeuksia korjaamalla, koska korjaukset eivät muuta rytmiä.
- `min_overlap` vaatii, että kaikki valitut äänet soivat samanaikaisesti vähintään annetun ajan. Tauoilla ei voi kiertää tätä vaatimusta.
- **Yhteissoivia nuotteja vähintään kummassakin äänessä** (`min_pair_notes`) asettaa oman rajan jokaiselle ääniparille. Kummankin äänen nuoteista lasketaan ne, jotka soivat osan kestostaan toisen äänen kanssa. Jokainen nuotti lasketaan kerran. Yksi pitkä nuotti neljää lyhyttä vasten antaa määriksi 1 ja 4. Arvo 0 poistaa vaatimuksen.
- R-rajapinnassa `allowed_sets` rajaa koko soivan harmonian. Avaimet muodostetaan `kaanon_pc_key(c(60,64,67))`-funktiolla. Luokitus on transposition suhteen sama; se ei samaista inversioita eikä käytä vanhan ohjelman FNID-tunnuksia. Rajaus koskee myös kahden sävelluokan harmonioita.
- Yhtenäinen sama kielletty intervalli samassa ääniparissa on yksi harmoniavirhe. Eri ääniparien rikkomukset lasketaan erikseen. Myös mahdollinen kielletty kokonaisjoukko lasketaan erikseen. Raportti näyttää tyypin, ajan, äänet ja nuottirivit.

## Korjausten toiminta ja haun rajat

Tiukassa korjauksessa lähdeteeman samaa säveltä muutetaan kaikissa sen johdannaisissa. Inversion muutossuunta kääntyy. Rytmit, kestot ja sisääntulot pysyvät samoina. Vapaassa tilassa äänten nuotteja voi muuttaa erikseen; muutettu kaanon merkitään `modified_counterpoint`-tyyppiseksi.

Haku tarkastaa ensin muunnosvaihtoehdot ilman sävelkorjauksia. Korjaustilassa tähän varataan enintään 60 % kokonaisajasta. Sen jälkeen korjattavia ehdokkaita käsitellään pienissä vuorottelevissa erissä: hakutila säilytetään erien välillä. Ensimmäinen vaikea ehdokas ei näin kuluta koko haun aikaa. Tilasto kertoo löydettyjen ratkaisujen kokonaismäärän myös silloin, kun palautettujen tulosten enimmäismäärä rajaa listaa.

Korjaushaku laajentaa ongelmakohtiin osallistuvien sävelten muutoksia yhden puolisävelaskelen askelin molempiin suuntiin. Kaikki muutoksen vaikutukset arvioidaan uudelleen. Tilojen järjestys suosii ensin ehdottomien rikkomusten poistamista, sitten harmoniavirherajaa, muutettujen lähdesävelten määrää, kokonaismuutosta ja suurinta muutosta.

**Korjaus on heuristinen:** ensimmäinen löydetty hyväksyttävä korjaus palautetaan ehdokasta kohti. Se ei todista pienintä mahdollista korjausta, eikä kaikkia välivaiheessa virheettömiksi muuttuneita nuotteja enää laajenneta. `max_shift`, `max_changes`, `repair_nodes` ja yhteinen aikaraja rajoittavat hakua. Muutosehdokkaiden laajennus ja yhden tilan arviointi voivat ylittää aikarajan hieman.

Haun tila on:

- `exhaustive`: valitut geometriset vaihtoehdot on käsitelty ilman korjaushakua.
- `geometry_exhausted_heuristic_repair`: muunnosvaihtoehdot on käsitelty, mutta korjaukset olivat heuristisia.
- `search_limit`: aikaraja tai kokonaisien ehdokkaiden raja pysäytti haun.

Tyhjä tulos aikarajalla tai heuristisessa korjaushaussa **ei todista ratkaisun mahdottomuutta**. Hakujärjestys voi vaikuttaa aikarajalla löydettyihin tuloksiin.

Tulokset järjestetään harmoniavirheiden määrän, muutettujen lähdesävelten määrän, kokonaismuutoksen ja lopuksi konsonanssin perusteella. Konsonanssi tarkoittaa tässä kestopainotettua hyväksyttyjen intervalliparien osuutta. Se ei ole vanhan ohjelman HUCV-mittari. Saman nuottiaineiston kaksoiskappaleet poistetaan; erillistä vaihtoehtojen monipuolisuusoptimointia ei vielä ole.

## Tiedostomuotojen rajaukset

MusicXML-luku tukee partwise-muotoa, tahtilajinvaihdoksia, taukoja, moniäänisen notaation erillisiä stemmoja, sidoksia, kohotahteja ja transponoivien instrumenttien soivia sävelkorkeuksia. Kussakin valitussa melodiastemmassa saa soida vain yksi sävel kerrallaan. Eri osien tahtirajojen pitää vastata toisiaan. Korunuotit ja mikrointervallit hylätään selkeällä ilmoituksella.

MIDI-luku tukee formaatteja 0/1 ja nuottipohjaista PPQ-aikaa. Jos sama sävel käynnistyy samalla raidalla ja kanavalla uudelleen ennen edellistä note-off-viestiä, note-off päättää vanhimman vielä aktiivisen alukkeen. Kaikki päällekkäiset MIDI-nuotit sijoitetaan erillisiin yksiäänisiin stemmoihin sävelkorkeudesta riippumatta. Uudet stemmat numeroidaan alkuperäisten raitojen ja kanavien stemmojen jälkeen. Sustain-pedaalin käyttö hylätään, koska se muuttaisi soivien sävelten kestoja. Ohjelma ei tulkitse pitch bend -viestejä, sävelasteikkoja tai MIDI-instrumenttien sointivärejä. Syötteen on oltava sävelkorkeuksiltaan tavallista 12-sävelistä melodia-aineistoa.

MusicXML-vienti kirjoittaa enintään neljä yksiviivastoista osaa, tauot ja tahtien yli sidotut nuotit sekä ratkaisujen kuvaukset. Jokaisen ratkaisun alussa ylimmällä viivastolla on harjoitusmerkki (esim. Ratkaisu 1) ja samat generointitiedot kuin MIDI-merkkitekstissä: muutosmäärät, virheet ja kaikkien äänten teema/muoto/rytmikerroin/viive/transpositio. Sävelten enharmoniset kirjoitusasut, dynamiikat, artikulaatiot ja alkuperäinen sivuasettelu eivät vielä säily. Vienti käyttää valittua kiinteää tahtilajia ja tempoa. Nuottien kestot kirjoitetaan täsmällisinä MusicXML-kestoina; vaativan rytmin graafinen ryhmittely jää nuotinnusohjelmalle.

R-rajapinnan vienti tallentaa lisäksi tekstiraportin ja koko tulosolion `.rds`-muodossa. Seuraava ratkaisu alkaa tahtirajalta viimeisen soivan nuotin päättymisen ja valitun tauon jälkeen.

## Tarkistukset

```sh
Rscript tests/test_kaanon.R
Rscript tests/test_korjaukset.R
Rscript tests/test_app.R
Rscript tests/test_search_fairness.R
Rscript tests/test_settings.R
Rscript tests/test_sonorities.R
Rscript tests/test_weak_steps.R
python3 tests/test_python_compat.py
Rscript tests/test_progress.R
Rscript tests/test_search_optimized.R
Rscript tests/test_ranking.R
Rscript tests/test_export_voices.R
Rscript tests/test_octave_rule.R
Rscript tests/test_phrase_chain.R
Rscript tests/test_counterpoint_chain.R
Rscript tests/test_parallel_gaps.R
Rscript tests/test_diagnostics.R
Rscript tests/test_phrase_coverage.R
```

Testit kattavat teemajaon ja lopputauot, O/I/R/RI-muunnokset, rytmikertoimet, harmoniaa ja rinnakkaisliikettä, tiukan kaanonmuodon korjauksen, 2–4 ääntä sekä MIDI- ja MusicXML-takaisinluvun. Automaattiset testit eivät vielä korvaa MusicXML:n ulkoista nuotinnusohjelmassa tehtävää visuaalista tarkistusta.
