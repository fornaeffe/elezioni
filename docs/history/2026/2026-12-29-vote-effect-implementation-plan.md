# Piano dell'analisi dell'effetto del voto

Scritto il [piano di implementazione](../../tasks/politics-vote-effect.md) e
collegata la voce ancora aperta in [TODO](../../../TODO.md). Il piano recepisce
le decisioni di Luca del 29 dicembre: aggiunta predefinita in entrambe le
Camere, nuovi voti alla lista senza preferenze, politica casuale ordinaria,
sole probabilità di guadagno/perdita e media, formula diretta con K=10,
incremento comune quantizzato e limiti di capacità/percentuale. Quattro o cinque
eventi restano risultati utilizzabili e non sono esclusi da una soglia K.

Distinti il contratto comune di esecuzione e i payload concreti, diversi per ID
di simulazione. La prima versione riusa la provenienza e i checkpoint esistenti,
senza aggiungere impronte degli input per simulazione o cambiare gli archivi
ordinari. Esplicitati selezione geografica per i due rami, ricostruzione su
richiesta, vincoli globali, copertura, aggregati derivati, ripresa e proprietà
dei worker. La formula congiunta e il limite percentuale iniziale sono scelte
progettuali esplicite nel piano, non risultati di calibrazioni già eseguite.

## Aggiornamento della scala dell'incremento

Su successiva indicazione di Luca, sostituito l'insieme dei multipli di 10 con
le potenze intere di 10: 1, 10, 100, 1000 e così via. Il piano aggiorna formula,
esempi, scelta del massimo ammissibile sotto i limiti comuni, controllo manuale
e casi di verifica. L'automatico arrotonda verso l'alto alla potenza successiva;
i limiti possono ridurlo soltanto a un'altra potenza ammessa. Aggiornata anche
la voce TODO. Verificati riferimenti locali e diff; modifica documentale.

## Verifica e limiti

Riletti i confini attuali di preparazione, compute packet, generazione,
persistenza e scrutinio, e la convenzione di reporting. Verifica documentale
di riferimenti locali e `git diff --check`; nessuna modifica al runtime,
rigenerazione dati o campagna di test. Le attività VE-01–VE-05 sono pianificate,
non implementate; durata e memoria dell'analisi richiedono misure successive.

Il file di metadata generato già modificato nel workspace non è parte di questo
lavoro. La voce TODO è stata aggiornata preservando le altre modifiche presenti.
