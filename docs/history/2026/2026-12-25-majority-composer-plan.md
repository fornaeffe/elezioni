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
propone due incrementi: compositore manuale e ricerca deterministica limitata
dei suggerimenti, senza ipotesi codificate sulla compatibilità politica.

Verifica: lettura dei contratti e delle integrazioni correnti, consultazione
della documentazione Svelte su richieste asincrone e reset keyed; nessun test
o campagna di simulazione eseguito. Fattibilità e limiti prestazionali della
ricerca automatica restano da verificare nell'implementazione.
