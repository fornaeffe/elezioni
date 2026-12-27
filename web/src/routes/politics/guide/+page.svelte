<script lang="ts">
  import { resolve } from '$app/paths';
</script>

<svelte:head>
  <title>Guida al simulatore delle elezioni politiche</title>
  <meta name="description" content="Come impostare uno scenario, simulare le elezioni politiche e leggere i risultati, con approfondimenti su modelli, dati e scrutinio." />
</svelte:head>

<article>
  <h1>Guida al simulatore delle elezioni politiche</h1>
  <p>
    Il simulatore permette di esplorare come diverse ipotesi sul voto e sulle candidature
    possano tradursi in seggi alla Camera e al Senato. Puoi scegliere tra Rosatellum e
    Riforma 2026, modificare lo scenario e confrontare molti esiti possibili.
    I calcoli vengono eseguiti nel tuo browser.
  </p>

  <h2>Come funziona</h2>
  <p>
    Lo <strong>scenario</strong> descrive liste, coalizioni, candidature, territori di
    presentazione e ipotesi sulle quote di voto. Per collegare le
    liste del futuro scenario a quelle delle elezioni passate immaginiamo che
    esistano componenti politiche stabili, che possono presentarsi ad una elezione
    individualmente con la propria lista, oppure in una lista comprendente più
    componenti, oppure non presentarsi.
  </p>
  <p>
    Il <strong>generatore dei voti</strong> usa risultati storici, sondaggi e riferimenti
    impostati nello scenario per costruire possibili distribuzioni territoriali del voto.
    Sono disponibili due modelli, M01 e M02, con assunzioni statistiche diverse; M02 è il modello
    predefinito. Ogni simulazione estrae un possibile esito, poi lo
    <strong>scrutinio</strong> applica la legge selezionata per attribuire i seggi.
    Ripetendo il procedimento si ottengono distribuzioni di risultati e frequenze degli esiti.
  </p>

  <h2>Per iniziare</h2>
  <ol>
    <li>
      Parti dallo scenario predefinito oppure usa <strong>Carica scenario</strong> per
      aprire un file salvato. Scegli la data dell’elezione, la legge e le camere da rinnovare.
    </li>
    <li>
      Controlla liste e coalizioni che si presume si presenteranno alle prossime
      elezioni. Puoi indicare per ciascuna lista una quota di riferimento, oppure
      lasciarla vuota per far sì che sia il modello a stimare la quota dai dati 
      storici.
    </li>
    <li>
      Scegli il numero di simulazioni e avvia il calcolo. La preparazione dei dati e del
      modello può richiedere tempo. Più simulazioni rendono più stabili le frequenze
      osservate, ma richiedono più tempo e risorse.
    </li>
    <li>
      Esamina riepiloghi, grafici, tabelle e messaggi. Puoi scaricare lo scenario e
      conservare i risultati tramite le esportazioni disponibili.
    </li>
  </ol>

  <h2>Come leggere i risultati</h2>
  <p>
    Controlla sempre gli avvisi e quante simulazioni hanno risultati disponibili. 
    Alcuni passaggi
    dello scrutinio adottano soluzioni provvisorie documentate per casi problematici.
    Se modifichi lo scenario dopo un’esecuzione, i risultati già prodotti restano
    associati allo scenario originale; avvia un nuovo calcolo per valutare le modifiche.
  </p>

  <h3>Compositore di maggioranze</h3>
  <p>
    Nella sezione Parlamento, clicca un pallino per selezionare o deselezionare
    l’intera lista, oppure l’intera coalizione nella vista per coalizioni.
    Puoi usare anche i pulsanti della legenda, con mouse, tocco o tastiera,
    comprese le voci senza pallini. Un anello evidenzia i gruppi selezionati;
    un anello tratteggiato indica una coalizione selezionata in parte.
    Cliccare una coalizione parziale completa la selezione, cliccarla di nuovo
    la svuota. Cambiare ramo o raggruppamento conserva le scelte.
  </p>
  <p>
    Al centro del grafico, la selezione mostra la somma dei seggi medi («media»),
    la mediana della somma dei seggi («mediana») e la probabilità di maggioranza
    («maggioranza») nel ramo selezionato. La media usa i valori prima
    dell’arrotondamento dei pallini; la mediana e la probabilità coincidono con
    quelle del compositore. «≥» indica un minimo confermato, «n.d.» un dato
    non disponibile.
  </p>
  <p>
    Il compositore sotto il grafico mostra la probabilità di maggioranza
    nei singoli rami e contemporaneamente alla Camera e al Senato. Le soglie sono
    197 su 392 seggi simulati e 99 su 196; Estero e senatori a vita sono esclusi.
    La mediana dei seggi descrive solo gli esiti esatti disponibili, con la loro
    copertura. Gli esiti sconosciuti non valgono zero.
  </p>
  <p>
    Nel Rosatellum le liste non coalizzate includono i propri uninominali;
    quelli di coalizione sono selezionabili separatamente nella vista per liste.
    Selezionare una coalizione include anche i suoi uninominali. Nella riforma
    le coalizioni del Parlamento riuniscono le affiliazioni finali delle liste;
    gli eletti senza affiliazione dichiarata restano autonomi. Le medie non
    disponibili sono indicate con «n.d.» e non producono pallini.
    «Mostra combinazioni suggerite» cerca nuclei minimi per probabilità di
    maggioranza: di base 50%, 80% e 95%, modificabili in «Livelli di probabilità».
    Un nucleo raggiunge il livello, ma lo perde togliendo una componente ammessa
    dai vincoli: una coalizione intera negli accordi misti, oppure una singola
    unità nei nuclei interni a una coalizione e nella ricerca libera.
    Per un rinnovo congiunto conta la maggioranza contemporanea nei due rami.
    Le proposte compaiono già verificate durante la ricerca; l’elenco resta
    incompleto fino alla conclusione. «Interrompi ricerca» conserva quelle trovate.
    L’ordine segue la scoperta, non una graduatoria.
  </p>
  <p>
    Le estensioni che rendono possibile un livello superiore sono raccolte nei
    «Rinforzi utili». «Ruolo dei membri» mostra quanto cambia la probabilità
    togliendo ciascuna componente rimovibile. Di base le coalizioni restano intere
    negli accordi con altri soggetti; sono ammessi sottoinsiemi interni a una sola
    coalizione. Disattivando «Mantieni intere le coalizioni negli accordi con altri
    soggetti» puoi esplorare anche ricomposizioni parziali miste, indicate nei risultati.
    Gli uninominali di
    coalizione restano un gruppo separato, senza attribuzioni arbitrarie alle liste.
    I dati incompleti consentono solo le certificazioni dimostrabili.
    Le probabilità riguardano il raggiungimento dei seggi, se i soggetti si
    alleassero, senza stimare la fattibilità politica degli accordi.
  </p>

  <h2>Approfondimenti su GitHub</h2>
  <p>La documentazione tecnica descrive nel dettaglio assunzioni, regole e limiti:</p>
  <ul>
    <li><a href="https://github.com/fornaeffe/elezioni/blob/main/docs/common-politics-scenario/editor.md">Scenario e controlli dell’editor</a>, per capire le impostazioni disponibili.</li>
    <li><a href="https://github.com/fornaeffe/elezioni/blob/main/docs/models/M01.md">Modello M01</a> e <a href="https://github.com/fornaeffe/elezioni/blob/main/docs/models/M02.md">modello M02</a>, per le ipotesi sulla generazione dei voti.</li>
    <li><a href="https://github.com/fornaeffe/elezioni/blob/main/docs/politics-reform-2026.md">Regole della Riforma 2026</a> e <a href="https://github.com/fornaeffe/elezioni/blob/main/docs/politics-reform-2026-legal-gaps.md">casi problematici e soluzioni provvisorie</a>, per approfondire lo scrutinio.</li>
    <li><a href="https://github.com/fornaeffe/elezioni/blob/main/docs/politics-reform-2026-results.md">Lettura dei risultati della Riforma 2026</a>, per il significato di grafici e statistiche.</li>
    <li><a href="https://github.com/fornaeffe/elezioni/blob/main/docs/common-politics-scenario/lifecycle.md">Sessioni, salvataggio e ripresa</a>, per conservare scenari e risultati.</li>
    <li><a href="https://github.com/fornaeffe/elezioni/blob/main/docs/data-preparation.md">Fonti e preparazione dei dati</a>, per provenienza e riproducibilità degli input.</li>
  </ul>

  

  <h2>Disclaimer</h2>
  <p>
    Ho creato questa web app per interesse personale, non c'è alcuna garanzia che
    i risultati siano affidabili o fedeli alla realtà. Usatela a vostro rischio e
    pericolo.
  </p>
  <p>
    Per supporto riguardo all'app, aprite <a href="https://github.com/fornaeffe/elezioni/discussions">una discussione</a>.
  </p>
  <p>
    Per segnalare problemi o proposte di miglioramento, aprite <a href="https://github.com/fornaeffe/elezioni/issues">una issue</a>.
  </p>
</article>

<p><a href={resolve('/politics')}>Apri il simulatore delle elezioni politiche</a></p>

<style>
  article { max-inline-size: 75ch; line-height: 1.65; overflow-wrap: anywhere; }
  h2 { margin-block-start: 1.75em; }
  li + li { margin-block-start: var(--space-2); }
</style>
