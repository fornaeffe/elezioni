# Piano del compositore di maggioranze

Predisposto il [piano di implementazione](../../tasks/politics-majority-composer.md)
per la prima voce di TODO, mantenuta aperta. Nessuna modifica applicativa.

Analizzati i componenti dei risultati politici, le serie per simulazione, la
cache IndexedDB e il servizio worker. Le serie disponibili permettono somme
correlate per simulazione; i riepiloghi medi non bastano. Il piano distingue
affiliazioni finali della riforma e sostegni uninominali del Rosatellum, conteggi
esatti e minimi confermati, probabilità congiunte e mediane su esiti disponibili.

Luca ha scelto la maggioranza dei seggi simulati, con ambito e soglia espliciti:
197 su 392 alla Camera e 99 su 196 al Senato nel perimetro corrente. Il piano
propone due incrementi: compositore manuale e selezione deterministica
dei suggerimenti, senza ipotesi codificate sulla compatibilità politica.

Su successiva indicazione di Luca, sostituita la ricerca per blocchi con una
selezione di venti proposte al massimo: cardinalità crescente delle unità
selezionabili e, dentro ogni cardinalità, media complessiva decrescente. Le
combinazioni possono essere interne a una coalizione oppure includere le
coalizioni interamente; conservata la regola specifica delle coppie (stessa
coalizione oppure due liste non coalizzate). Le unità includono uninominali e
l'eventuale gruppo senza affiliazione. La selezione usa i riepiloghi medi;
probabilità e mediane per simulazione sono calcolate solo sulle finaliste.
Rimossi i limiti precedenti 12/5.000. Esplicitato che venti risultati non
garantiscono una ricerca rapida in ogni caso: previste potature che preservano
il criterio, misure prestazionali e interruzioni dichiarate.

Precisata su indicazione di Luca la proprietà degli uninominali nell'intera
sezione: quelli di una coalizione restano una unità separata interna alla
coalizione; quelli di una lista non coalizzata sono parte dell'unica unità
della lista. Nel Rosatellum, per quest'ultima usare il totale della serie di
sostegno senza aggiungere di nuovo i plurinominali. Allineati selezione manuale,
cardinalità dei suggerimenti, statistiche e verifiche previste.

Verifica: lettura dei contratti e delle integrazioni correnti, consultazione
della documentazione Svelte su richieste asincrone e reset keyed; nessun test
o campagna di simulazione eseguito. Fattibilità e limiti prestazionali della
ricerca automatica restano da verificare nell'implementazione.
