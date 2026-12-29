# Avvio dell'analisi dell'effetto del voto da scenario

Aggiornato il [piano](../../tasks/politics-vote-effect.md) su indicazione di Luca:
lo scrutinio base e i controfattuali sono calcolati insieme, quindi non occorre
un risultato ordinario preesistente con almeno 1.000 simulazioni. La pagina
parte da uno scenario valido, permette di scegliere il proprio numero $N$ di
simulazioni e propone 1.000 come valore iniziale, senza soglia minima di accesso.
Un risultato salvato resta un'origine facoltativa per scenario e preparazione.

Adeguati formula dell'incremento, denominatori, provenienza, identificativi,
cache, ripresa, export, UI e attività VE-01–VE-05. La nuova sessione conserva
una copia autonoma dello scenario con il proprio $N$ e calcola i propri input
base; non richiede un confronto runtime con risultati storici. Cambiare $N$
richiede nuova pianificazione perché cambia la scala dell'incremento; può
invece riusare il fitting compatibile tramite le chiavi degli stage. Esplicitato
che il binding completo dei checkpoint portabili non deve essere allentato
per consentire questo riuso.

La [voce TODO](../../../TODO.md) riflette il nuovo ingresso. Le restanti scelte
su intervento congiunto, tre misure, K=10, incremento comune, preferenze e
sorteggi restano quelle concordate nel
[piano iniziale](2026-12-29-vote-effect-implementation-plan.md).

## Verifica e limiti

Controllati i contratti esistenti di preparazione, riuso per stage e checkpoint;
verificati riferimenti locali, coerenza dei requisiti modificati e
`git diff --check`. Modifiche solo documentali; nessuna funzionalità implementata,
rigenerazione dati o campagna di test eseguita. Il metadata generato già
modificato nel workspace è esterno a questo aggiornamento.
