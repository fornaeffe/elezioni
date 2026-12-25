# Default historical memberships

The [authored scenario](../data/politics-default-scenario.json) owns the
component identities and the membership and M01 fractions of each named
option. Choice IDs link to the pinned election and poll observations. This file
records why the initial rows were chosen. The references document the original
review. The table in the scenario is maintained by hand.

## Editing a source

1. Prepare the observations and review the new source and catalogue pins.
2. Locate the options by source ID, question ID and choice ID. Add a scenario
   row for each named option the models will use. Declare any new component
    identities in `subjects.components`. Check that a component occurs only once
    among options offered together and that the source can distinguish the
    fitted or pooled basis. In a poll this means all options of the question.
    For elections, the pinned catalogue records the distinct original choice
    sets checked by the compilers.
3. Store each option's M01 fractions in that row. Use weight 1 for a singleton.
   Use equal fractions for an otherwise unresolved joint allocation when that
   assumption is appropriate. Keep every original reported count or share and
   document the reasoning and its sources here. Poll “Other” is the complement
   of the named options among components with eligible support at that date.

A source with incomplete memberships cannot be used by a model. Catalogue
preparation carries forward published labels and observations independently of
the scenario. Packaging validates and projects the authored rows.

## Baseline conventions

The first table preserves the effective installed v1 default over 296 election
choices and 439 named options in 51 poll questions. An otherwise unresolved
ballot label keeps its own identity. Joint lists use the smallest set of
distinguishable identities needed across the panel. Renames can share an
identity when the evidence supports continuity. Smaller unresolved partners
stay within a group. These choices describe political support for modelling
purposes. They imply no individual voter transfers.

Special candidate or ticket ballots reuse the national list correspondences
where applicable, with named local participants where documented. M02 keeps
each original count as a joint observation over its members and applies the
same observability and pooling rules as for ordinary lists. Identified local
participants without a separate fitted trajectory are pooled in
`historical-rest`. The standalone Team K observation keeps its historical
identity and the explicit M01 link to the future Team K fallback.

### Special ballots

| Scope | Correspondence | Evidence or rationale |
| --- | --- | --- |
| 2008–2022, exact national labels | For example M5S → `m5s`, Lega → `lega`, PDL → `fi-pdl`, and SVP–PATT → `svp-patt` | Apply the same alias or election-specific joint membership as on ordinary ballots. The 2008 Azione Sociale candidacy has its own identity. [Camera candidate list](https://leg16.camera.it/application/xmanager/projects/camera/file/elezioni2008/CandidatiValledAosta.pdf) |
| Valle d’Aosta 2008 and 2013 | Vallée d’Aoste uses UV, Stella Alpina and Fédération Autonomiste. Autonomie Liberté Démocratie uses PD and a grouped local component. | [Consiglio Valle XII](https://www.consiglio.vda.it/storia/le-legislature-dal-dopoguerra-a-oggi/legislatura-12), [Consiglio Valle XIII](https://www.consiglio.vda.it/storia/le-legislature-dal-dopoguerra-a-oggi/legislatura-13), [2013 ALD candidate](https://www.consiglio.vda.it/fr/app/consiglieri/curriculum?id=1078) |
| Valle d’Aosta 2018 | Tradition et Progrès uses PD, UV, UVP and EPAV. The FI–FdI ticket also includes Movimento Nuova Valle d’Aosta. Pour Tous uses ALPE, Stella Alpina and Pour Notre Vallée. | [Regional ballot](https://www.regione.vda.it/amministrazione/Elezioni/Dati_e_risultati/elezioni/VotiLista_i.aspx?idele=134&ord=1&setcar=n), [Pour Tous candidates' statement](https://aostasera.it/notizie/politica/il-cambiamento-passa-attraverso-due-rappresentanti-indipendenti-e-non-vincolati-a-forze-nazionali/) |
| Valle d’Aosta 2022 | Valle d’Aosta Aperta uses M5S, SI, Area Democratica–Gauche Autonomiste and ADU. Vallée d’Aoste–Autonomie Progrès Fédéralisme uses PD-IDP, Azione, Italia Viva, UV, Alliance Valdôtaine, VdA Unie and Stella Alpina. | [List filings](https://www.ansa.it/valledaosta/notizie/2022/08/23/elezioni-valle-daosta-ammesse-tutte-le-nove-liste-candidate_8eb2e43c-f972-4011-b201-8750df0ed1ba.html), [Area Democratica statement](https://www.regione.vda.it/notizie/details_i.asp?id=460628) |
| Camera and Senate 2022, special centre-right ticket | FdI, FI, Lega and the ordinary 2022 Noi Moderati components | The exact same ticket uses the same members and M01 composition in both chambers. The 2024 inclusion of IdV does not extend to this 2022 ticket. [Original labels](https://elezionistorico.interno.gov.it/) |
| Trentino-Alto Adige Senate 2022 | PD–+Europa–AVS uses the ordinary Senate memberships. Alleanza Democratica per l’Autonomia adds Azione, Italia Viva and the local Campobase component. | [Interior Ministry, Bolzano](https://dait.interno.gov.it/documenti/Politiche2022_Eletti_Senato_Italia.pdf#page=21), [Consiglio provinciale, Trento](https://www.consiglio.provincia.tn.it/news/pubblicazioni/periodici/Documents/0281%20CPC%20web.pdf#page=20), [campaign accounts](https://docs.publicnow.com/viewDoc?filename=36222%5CEXT%5C6288D463964FC27976042646A5509797FE1E35B3_1AD456113A838999FA99E6EF7F4FCD893B30753A.PDF#page=31) |

### Poll options

- Reported party and coalition answers follow the election identities below
  where they cover the same grouping. The normalized historical panel keeps
  the originally reviewed readings of the reported shares and answer labels.
- Poll PD includes `art1` from 2019. The 2018 +Europa grouping includes
  Centro Democratico. The 2022 AVS grouping includes `possible`. Other
  covered AVS vintages use the Green and SI components. The 2026 Potere al
  Popolo answer uses its residual identity. The older joint answer includes
  PRC and PCI. The reported Noi Moderati answer omits UDC when the same
  questionnaire offers UDC separately.
- Contemporary named answers without established historical support use
  individual `poll-only-*` identities. The early poll panel consistently links
  the named PD, M5S, Lega, FdI and FI options to their scenario identities.
  Poll sample modelling, reported residual shares and explicit exclusions
  retain their separate observation-processing policies.

### M01 fractions

The default records the current fractions explicitly, including singleton
allocations and equal splits. Ten reviewed nonuniform joint allocations come
from [the legacy comparison policy](../data/legacy-comparison-policy.json).
Special rows with the same composition as an ordinary list use that list's
fractions. For the 2022 centre-right, Bolzano centre-left and Campobase
tickets, the default adapts the previous
[future-poll comparison](../data/legacy-comparison-future-polls.json) weights
to the historical members and normalizes them. Campobase has an estimated
relative weight of 10 before normalization. The other unresolved joint
fractions are equal. These are M01 allocation assumptions. Team K retains its
100% allocation to `new:team-k`.

## Election correspondence review

The labels below document the review used in the initial table. Scope-specific
correspondences describe the choice for the named event. A joint list groups
the listed identities. The scenario gives the current assignment.

| Scope | Ballot label | Components | Evidence | Rationale |
| --- | --- | --- | --- | --- |
| Identity | PARTITO DEMOCRATICO / PARTITO DEMOCRATICO - ITALIA DEMOCRATICA E PROGRESSISTA | `pd` | [`official-label`](#official-label), [`pd-2019`](#pd-2019) | PD remains an opaque identity for associated candidates and unrequested historical internal splits. Do not retroactively invent Azione in 2019. |
| Identity | IL POPOLO DELLA LIBERTA' / FORZA ITALIA | `fi-pdl` | [`official-label`](#official-label) | Provisional statistical PDL/FI continuity. The model retains FdI as a separate observed component. PDL remains grouped. |
| Identity | MOVIMENTO 5 STELLE BEPPEGRILLO.IT / MOVIMENTO 5 STELLE | `m5s` | [`official-label`](#official-label) |  |
| Identity | LEGA NORD / LEGA / LEGA SALVINI PREMIER / LEGA PER SALVINI PREMIER | `lega` | [`official-label`](#official-label) |  |
| Identity | FRATELLI D'ITALIA / FRATELLI D'ITALIA - ALLEANZA NAZIONALE / FRATELLI D'ITALIA CON GIORGIA MELONI | `fdi` | [`official-label`](#official-label) | AN in the later FDI ballot label does not create an additional independent component. |
| Identity | DI PIETRO ITALIA DEI VALORI / ITALIA DEI VALORI | `idv` | [`official-label`](#official-label) |  |
| Identity | UNIONE DI CENTRO | `udc` | [`official-label`](#official-label) |  |
| Identity | SINISTRA ECOLOGIA LIBERTA' | `sel-si` | [`sel-history`](#sel-history), [`si-history`](#si-history) | SD, SEL and SI share one grouped identity in this basis. |
| Identity | PARTITO SOCIALISTA | `psi-civici` | [`official-label`](#official-label), [`insieme-2018`](#insieme-2018) | Joint options group PSI with civic partners including Area Civica. |
| Identity | VERDI EUROPEI-GREEN ITALIA | `verdi` | [`official-label`](#official-label) | Green Italia stays within the grouped Green component. |
| Identity | PARTITO COMUNISTA ITALIANO | `pci-pdci` | [`official-label`](#official-label) | PdCI/PCI lineage is distinct from the Rizzo Partito Comunista. |
| Identity | PARTITO COMUNISTA | `pc-rizzo` | [`official-label`](#official-label) | Never alias to PARTITO COMUNISTA ITALIANO. |
| Identity | Used in joint options | `prc` | [`official-label`](#official-label) | PRC is observed through joint lists, with changing separately supported partners. |
| Identity | Used in joint options | `possible` | [`leu-2018`](#leu-2018), [`possible-green-2019`](#possible-green-2019), [`possible-avs-2022`](#possible-avs-2022) | Required independently of Articolo Uno because their 2019 ballot memberships differ. No unsupported 2024 AVS membership is inferred. |
| Identity | Used in joint options | `art1` | [`leu-2018`](#leu-2018), [`art1-pd-2019`](#art1-pd-2019), [`leu-pd-2022`](#leu-pd-2022) | Retained beneath the later PD label following the approved merger rule. |
| Identity | PARTITO COMUNISTA DEI LAVORATORI | `pcl` | [`official-label`](#official-label) |  |
| Identity | PARTITO DI ALTERNATIVA COMUNISTA | `pda-comunista` | [`official-label`](#official-label) |  |
| Identity | DIE FREIHEITLICHEN | `freiheitlichen` | [`official-label`](#official-label) |  |
| Identity | FIAMMA TRICOLORE | `fiamma` | [`official-label`](#official-label) |  |
| Identity | LA DESTRA | `la-destra` | [`official-label`](#official-label) |  |
| Identity | FORZA NUOVA | `forza-nuova` | [`official-label`](#official-label) |  |
| Identity | MOVIMENTO PER L'AUTONOMIA ALL.PER IL SUD | `mpa` | [`official-label`](#official-label) |  |
| Identity | PARTITO PENSIONATI | `pensionati` | [`official-label`](#official-label) |  |
| Identity | CENTRO DEMOCRATICO | `centro-democratico` | [`official-label`](#official-label), [`centro-2018`](#centro-2018) |  |
| Identity | SCELTA CIVICA CON MONTI PER L'ITALIA | `scelta-civica` | [`official-label`](#official-label) |  |
| Identity | FARE PER FERMARE IL DECLINO | `fare` | [`official-label`](#official-label) |  |
| Identity | ALTERNATIVA POPOLARE | `ncd-ap` | [`official-label`](#official-label) | Provisional NCD/AP statistical continuity. Small Civica Popolare partners remain opaque. |
| Identity | Used in joint options | `noi-residual` | [`noi-history`](#noi-history), [`official-label`](#official-label) | Opaque Noi con Italia/Noi Moderati residual, excluding separately modeled UDC and IdV. No unidentifiable separate Lupi/Toti/Brugnaro components. |
| Identity | +EUROPA / +EUROPA - ITALIA IN COMUNE - PDE ITALIA | `piu-europa` | [`official-label`](#official-label), [`sue-2024`](#sue-2024) | The liberal and radical block groups Radicali, Libdem, Italia in Comune and PDE. The 2018 CD joint membership overrides this alias. |
| Identity | AZIONE - SIAMO EUROPEI | `azione` | [`official-label`](#official-label), [`azione-iv-2022`](#azione-iv-2022) |  |
| Identity | Used in joint options | `italia-viva` | [`azione-iv-2022`](#azione-iv-2022), [`sue-2024`](#sue-2024) |  |
| Identity | SVP / SVP - PATT / SUDTIROLER VOLKSPARTEI (SVP) - PATT / SÜDTIROLER VOLKSPARTEI (SVP) | `svp-patt` | [`official-label`](#official-label) | SVP and PATT share one grouped identity in this panel. |
| Identity | PRI / PARTITO REPUBBLICANO ITALIANO - ALA | `pri` | [`official-label`](#official-label) | PRI and ALA share one identity for their joint ballot. |
| Identity | P.LIBERALE ITALIANO / LIBERALI PER L'ITALIA - PLI | `pli` | [`official-label`](#official-label) |  |
| Identity | PS D'AZ. | `pda-sardo` | [`official-label`](#official-label) |  |
| Identity | MOVIMENTO P.P.A. / PPA MOVIMENTO POLITICO PENSIERO AZIONE | `ppa` | [`official-label`](#official-label) |  |
| Identity | PARTITO ANIMALISTA | `animalisti` | [`official-label`](#official-label) |  |
| Identity | 10 VOLTE MEGLIO | `dieci-vm` | [`official-label`](#official-label) |  |
| Identity | ITALEXIT PER L'ITALIA | `italexit` | [`official-label`](#official-label) |  |
| Identity | IL POPOLO DELLA FAMIGLIA | `popolo-famiglia` | [`official-label`](#official-label) |  |
| Identity | CASAPOUND ITALIA / CASAPOUND ITALIA - DESTRE UNITE | `casapound` | [`official-label`](#official-label) | Destre Unite partners stay inside the CasaPound group. |
| Identity | ITALIA SOVRANA E POPOLARE / DEMOCRAZIA SOVRANA POPOLARE | `isp-dsp` | [`isp-dsp`](#isp-dsp) | DSP's own archive supports continuity of the grouped cartel. The older PC ballot retains its own identity. |
| Joint option | LA DESTRA - FIAMMA TRICOLORE | `la-destra`, `fiamma` | [`official-label`](#official-label) |  |
| Joint option | LA SINISTRA L'ARCOBALENO | `prc`, `pci-pdci`, `verdi`, `sel-si` | [`arcobaleno-2008`](#arcobaleno-2008) |  |
| Joint option | RIFOND.COM. - SIN.EUROPEA - COM.ITALIANI | `prc`, `pci-pdci` | [`official-label`](#official-label) |  |
| Joint option | SINISTRA E LIBERTA'  | `sel-si`, `verdi`, `psi-civici` | [`sel-history`](#sel-history) |  |
| Joint option | LA DESTRA-MPA- PENSIONATI -ALL.DI CENTRO | `la-destra`, `mpa`, `pensionati` | [`official-label`](#official-label) | Unresolved Alleanza di Centro partners remain within the opaque Destra block. |
| Joint option | GRANDE SUD - MPA | `grande-sud`, `mpa` | [`official-label`](#official-label) |  |
| Joint option | RIVOLUZIONE CIVILE | `prc`, `pci-pdci`, `verdi`, `idv` | [`rc-2013`](#rc-2013) | The four named party components absorb the civic support. |
| Joint option | L'ALTRA EUROPA CON TSIPRAS | `prc`, `sel-si` | [`sel-history`](#sel-history), [`si-history`](#si-history) |  |
| Joint option | LEGA NORD-DIE FREIHEITLICHEN-BASTA EURO | `lega`, `freiheitlichen` | [`official-label`](#official-label), [`lega-freiheit-2014`](#lega-freiheit-2014) |  |
| Joint option | NUOVO CENTRO DESTRA - UDC | `ncd-ap`, `udc` | [`official-label`](#official-label) |  |
| Joint option | SCELTA EUROPEA | `scelta-civica`, `fare`, `centro-democratico` | [`scelta-2014`](#scelta-2014) |  |
| Joint option | NOI CON L'ITALIA - UDC | `noi-residual`, `udc`, `scelta-civica` | [`official-label`](#official-label), [`noi-2018-members`](#noi-2018-members) | Retains the already modeled Scelta Civica identity. Fare! is not the older Fare per Fermare il Declino. |
| Joint option | CIVICA POPOLARE LORENZIN | `ncd-ap`, `idv` | [`civica-2018`](#civica-2018) | Other centrist partners stay inside NCD/AP. Centro Democratico appears with +Europa. |
| Joint option | ITALIA EUROPA INSIEME | `psi-civici`, `verdi` | [`insieme-2018`](#insieme-2018) |  |
| Joint option | ITALIA AGLI ITALIANI | `forza-nuova`, `fiamma` | [`official-label`](#official-label) | Provisional joint-list reading. Verify with the campaign document during review. |
| Joint option | PER UNA SINISTRA RIVOLUZIONARIA | `pcl`, `scr` | [`scr-2018`](#scr-2018) | PCL and Sinistra Classe Rivoluzione are the joint members. PdAC has its own identity. |
| Joint option | LIBERI E UGUALI | `sel-si`, `possible`, `art1` | [`leu-2018`](#leu-2018) | Three components are necessary because they join different ballots in 2019. |
| Joint option | POTERE AL POPOLO! | `prc`, `pci-pdci`, `pap-residual` | [`pap-2018`](#pap-2018) | Founding-cartel decomposition. The civic core is one opaque block. |
| Joint option | LA SINISTRA | `prc`, `sel-si` | [`si-history`](#si-history) |  |
| Joint option | POPOLO DELLA FAMIGLIA - ALTERNATIVA POPOLARE | `popolo-famiglia`, `ncd-ap` | [`official-label`](#official-label) |  |
| Joint option | ALLEANZA VERDI E SINISTRA | `verdi`, `sel-si` | [`avs-2022`](#avs-2022), [`si-history`](#si-history) |  |
| Joint option | AZIONE - ITALIA VIVA - CALENDA | `azione`, `italia-viva` | [`azione-iv-2022`](#azione-iv-2022) |  |
| Joint option | IMPEGNO CIVICO LUIGI DI MAIO - CENTRO DEMOCRATICO | `impegno-residual`, `centro-democratico` | [`impegno-2022`](#impegno-2022) |  |
| Joint option | NOI MODERATI/LUPI - TOTI - BRUGNARO - UDC | `noi-residual`, `udc`, `scelta-civica` | [`official-label`](#official-label), [`noi-history`](#noi-history), [`noi-2018-members`](#noi-2018-members) | Retains the historical Scelta Civica component beneath the successor opaque federation block. |
| Joint option | PARTITO ANIMALISTA - UCDL - 10 VOLTE MEGLIO | `animalisti`, `dieci-vm` | [`official-label`](#official-label) | The animalist and civic block includes UCDL. |
| Joint option | UNIONE POPOLARE CON DE MAGISTRIS | `prc`, `pap-residual` | [`official-label`](#official-label) | Provisional PRC/PaP core split. DemA is retained in the opaque civic block. |
| Joint option | FORZA ITALIA - NOI MODERATI - PPE | `fi-pdl`, `noi-residual`, `udc`, `scelta-civica`, `idv` | [`official-label`](#official-label), [`noi-history`](#noi-history), [`noi-2018-members`](#noi-2018-members) | The row carries the historical UDC, Scelta Civica and IdV components into the later federation. |
| Joint option | PARTITO ANIMALISTA - ITALEXIT PER L'ITALIA | `animalisti`, `italexit` | [`official-label`](#official-label) |  |
| Joint option | STATI UNITI D'EUROPA | `italia-viva`, `piu-europa`, `psi-civici` | [`sue-2024`](#sue-2024) | Libdem and Radicali stay within the liberal and radical block. |
| camera-2018 | +EUROPA | `piu-europa`, `centro-democratico` | [`centro-2018`](#centro-2018) |  |
| european-2019 | EUROPA VERDE | `verdi`, `possible` | [`possible-green-2019`](#possible-green-2019) |  |
| european-2019 | PARTITO DEMOCRATICO | `pd`, `art1` | [`art1-pd-2019`](#art1-pd-2019) |  |
| camera-2022 | PARTITO DEMOCRATICO - ITALIA DEMOCRATICA E PROGRESSISTA | `pd`, `art1` | [`leu-pd-2022`](#leu-pd-2022) |  |
| camera-2022 | ALLEANZA VERDI E SINISTRA | `verdi`, `sel-si`, `possible` | [`possible-avs-2022`](#possible-avs-2022) |  |
| european-2024 | PARTITO DEMOCRATICO | `pd`, `art1` | [`art1-pd-2019`](#art1-pd-2019), [`leu-pd-2022`](#leu-pd-2022) | Retains the historical Art1 component beneath the merged PD label. |
| european-2024 | PACE TERRA DIGNITA' | `prc`, `ptd-residual` | [`prc-2024`](#prc-2024) |  |

### Review limitations

- The table records modelling assumptions about continuity and grouped support.
- Articolo Uno and Possibile are separate because their 2019 memberships differ. Their later presence and the extent of associated civic partners need review before assigning additional allocations.
- Official results establish the published joint label. Internal memberships require separate evidence. Rows explicitly marked provisional need the cited campaign/history evidence refined before substantive calibration claims.
- The start of modelled support follows the first eligible observation. A cutoff-specific future split still requires cutoff-available distinguishing information.
- Never infer PATT, Green Italia, Libdem, AN or every small federation member as a separate parameter merely because its name appears in a logo or organizational history.

### References

<a id="official-label"></a>

- **official-label**. Original list labels and counts. Each generated row additionally carries its exact pinned archive source ID and hash. [Source](https://elezionistorico.interno.gov.it/)

<a id="avs-2022"></a>

- **avs-2022**. The joint AVS programme displays Europa Verde and Sinistra Italiana as constituent parties. [Source](https://www.sinistraitaliana.si/wp-content/uploads/2022/09/Programma-Alleanza-Verdi-e-Sinistra.pdf)

<a id="azione-iv-2022"></a>

- **azione-iv-2022**. Italia Viva's 19 August 2022 presentation explicitly names the Azione-Italia Viva-Calenda list. [Source](https://www.italiaviva.it/elezioni_politiche_2022_i_candidati)

<a id="sue-2024"></a>

- **sue-2024**. The PSI presentation names PSI, Italia Viva, Piu Europa, Libdem and Radicali. Constituents without independently needed or distinguishable support remain inside the opaque liberal/radical block. [Source](https://www.partitosocialista.it/i-candidati-socialisti-nella-lista-stati-uniti-deuropa/)

<a id="noi-history"></a>

- **noi-history**. Noi Moderati describes its 2022 federation, 2023 party formation and 2024 federation with Italia dei Valori. [Source](https://www.noimoderati.it/il-partito)

<a id="sel-history"></a>

- **sel-history**. SEL followed Sinistra e Liberta after the Greens and Socialists left. SEL supported Tsipras in 2014 and joined SI in 2017. [Source](https://www.treccani.it/enciclopedia/sinistra-ecologia-e-liberta/)

<a id="si-history"></a>

- **si-history**. SEL/SI continuity, LeU 2018, SI plus PRC in La Sinistra 2019, and SI plus Europa Verde in AVS 2022/2024. [Source](https://www.treccani.it/enciclopedia/sinistra-italiana/)

<a id="arcobaleno-2008"></a>

- **arcobaleno-2008**. The contemporary election study identifies PRC, PdCI, Verdi and Sinistra Democratica in Sinistra Arcobaleno. [Source](https://oaj.fupress.net/index.php/qoe/article/download/10200/9032)

<a id="possible-green-2019"></a>

- **possible-green-2019**. Possibile describes the joint Europa Verde list for the 2019 European election. [Source](https://www.possibile.com/europee2019/)

<a id="leu-2018"></a>

- **leu-2018**. LeU is described as Articolo Uno, Possibile and Sinistra Italiana. [Source](https://www.cnos-fap.it/sites/default/files/newsletter/%5Bsite-date-yyyy%5D/%5Bsite-date-month%5D/scheda_liste_e_coalizioni_-_23_gennaio_2018.pdf)

<a id="scelta-2014"></a>

- **scelta-2014**. The candidate document names Scelta Civica, Centro Democratico and Fare in Scelta Europea. [Source](https://static.lav.it/oldsite/files/NEW%20Adesioni%20elezioni%20europee%202014.pdf)

<a id="insieme-2018"></a>

- **insieme-2018**. A Green assembly report describes the 2018 joint ballot of Greens, Socialists and Area Civica. [Source](https://www.europaverdetrentino.org/DOCUMENTI/ASS_20_11_21_Coppola.pdf)

<a id="centro-2018"></a>

- **centro-2018**. The study explicitly places Centro Democratico with +Europa in 2018. Do not assign it to Civica Popolare. [Source](https://www.iris.santannapisa.it/retrieve/42db3566-7247-4f6b-8c9f-902e473572c9/2018.%20I%20gruppi%20parlamentari%20all%27esordio%20della%20XVIII%20Legislatura.%20Osservatorio%20sulle%20fonti%2C%203%2C%202018.pdf)

<a id="impegno-2022"></a>

- **impegno-2022**. Centro Democratico describes the joint Impegno Civico project with Luigi Di Maio. [Source](https://www.ilcentrodemocratico.it/2022/08/02/tabacci-impegno-civico-e-investimento-su-futuro/)

<a id="lega-freiheit-2014"></a>

- **lega-freiheit-2014**. The report reproduces the new Lega symbol and names the F of Die Freiheitlichen. [Source](https://www.huffingtonpost.it/2014/03/31/lega-nord-salvini--nuovo-simbolo-basta-euro_n_5063054.html)

<a id="pd-2019"></a>

- **pd-2019**. A unitary PD-Siamo Europei presentation is not proof that the later-born Azione already existed as a separate support component. [Source](https://partitodemocratico.it/presentazione-canditati-lista-unitaria-pd-siamo-europei-elezioni-europee-2019/)

<a id="possible-avs-2022"></a>

- **possible-avs-2022**. Possibile describes signing the 2022 AVS ballot agreement with Bonelli and Fratoianni. [Source](https://www.possibile.com/il-25-settembre-ci-saremo-insieme-ad-alleanza-verdi-e-sinistra-ora-diamoci-una-possibilita/)

<a id="art1-pd-2019"></a>

- **art1-pd-2019**. Articolo Uno joined the PD list in 2019 while Possibile joined Europa Verde. The different 2019 options support two separate LeU components. [Source](https://www.carteinregola.it/perunapoliticatrasparentedemocratica/come-funziona-selsinistra-italiana-12-gennaio/sinistra-ecologia-e-liberta-cronologia/)

<a id="prc-2024"></a>

- **prc-2024**. The party's 2024 accounts explicitly record PRC participation in the Pace Terra Dignita joint list. [Source](https://www.rifondazione.it/primapagina/rendiconto2024.pdf)

<a id="leu-pd-2022"></a>

- **leu-pd-2022**. Articolo Uno joined PD-IDP for 2022 while SI joined AVS. The organizational decomposition remains provisional. [Source](https://it.wikipedia.org/wiki/Liberi_e_Uguali)

<a id="scr-2018"></a>

- **scr-2018**. The founding press release identifies PCL and Sinistra Classe Rivoluzione, NOT PdAC, as the partners in Per una Sinistra Rivoluzionaria. [Source](https://rivoluzione.red/sinistra-rivoluzionaria-presentazione-comunicatostampa/)

<a id="pap-2018"></a>

- **pap-2018**. The 2018 electoral list includes PRC, PCI and a civic/organizational core. Distinguish the contemporary electoral cartel from its later organization. [Source](https://it.wikipedia.org/wiki/Potere_al_Popolo%21)

<a id="rc-2013"></a>

- **rc-2013**. Rivoluzione Civile brought together PRC, PdCI, Verdi and IdV, alongside civic participants. [Source](https://it.wikipedia.org/wiki/Rivoluzione_Civile)

<a id="civica-2018"></a>

- **civica-2018**. The contemporary chronology places AP, IdV and other centrist organizations in Civica Popolare and Centro Democratico in +Europa. [Source](https://www.nomos-leattualitaneldiritto.it/wp-content/uploads/2018/01/Annuale-2017.pdf)

<a id="noi-2018-members"></a>

- **noi-2018-members**. The 2018 joint-list account includes UDC and Scelta Civica in Noi con Italia. Fare! in this cartel is not Fare per Fermare il Declino. [Source](https://www.sipotra.it/wp-content/uploads/2019/04/Il-CEST-%E2%80%93-Centro-per-l%E2%80%99Eccellenza-e-gli-Studi-Transdisciplinari.pdf)

<a id="isp-dsp"></a>

- **isp-dsp**. DSP's own transparency archive includes its 2022 election under Italia Sovrana e Popolare, supporting a provisional opaque-cartel continuity rather than a fictitious wholly new independent 2024 support component. [Source](https://partitodsp.it/elezioni-trasparenti/)
