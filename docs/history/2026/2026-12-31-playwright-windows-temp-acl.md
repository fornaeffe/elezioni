# Blocco del runner Playwright: DACL nulla nella cartella temporanea Windows

Indagine sul teardown rimasto aperto nella
[verifica VE-03](2026-12-31-politics-vote-effect-runtime.md). Causa confermata
nell'ambiente locale: permessi della cartella temporanea, con una lunga attesa
nella pulizia del profilo Chromium. Nessuna modifica al codice dell'applicazione,
a Playwright o ai criteri dei test.

## Catena causale verificata

Ambiente: Windows, Node v24.24.0, Playwright 1.60.0.

1. `TEMP` e `TMP` indicano `C:\Users\forna\AppData\Local\Temp`.
   Il descrittore di sicurezza contiene proprietario e gruppo ma nessuna sezione
   `D:`. La verifica con `RawSecurityDescriptor.DiscretionaryAcl` conferma una
   **DACL nulla**, distinta da una DACL vuota. La directory madre `AppData\Local`
   possiede invece normali regole ereditabili per l'utente, SYSTEM e Administrators.
2. Sotto Temp, il profilo e `Default` ricevono regole di accesso non ereditabili.
   Chromium aggiunge regole ereditabili per una capability AppContainer su
   `Default\Shared Dictionary`. La sua sottocartella `cache` eredita soltanto
   quella capability, senza una regola che permetta all'utente `forna` di leggerla.
3. La lettura diretta della cache con Node restituisce `EPERM` su `scandir`.
   Chromium segnala anche accesso negato alla cache durante l'avvio.
4. Nel riproduttore minimo il browser termina con codice 0 dopo 616 ms.
   Tutte le pipe chiudono regolarmente; arrivano sia `exit` sia `close` del
   processo figlio. Playwright entra quindi in `starting temporary directories
   cleanup`, senza completare `browser.close()` entro il watchdog diagnostico
   di 42 secondi. Il blocco è successivo all'uscita del browser, non una perdita
   di worker dell'analisi o un processo Chromium ancora vivo.
5. In Playwright 1.60.0 `removeFolders()` usa `fs.promises.rm` con
   `recursive: true`, `force: true`, `maxRetries: 10`. La cancellazione ricorsiva
   ritenta l'errore di accesso; le ripetizioni ai diversi livelli rendono l'attesa
   molto lunga. Il fixture browser del runner attende `browser.close()` senza
   un proprio timeout; infine scatta il limite di uscita del processo worker,
   producendo i due errori di teardown osservati.

Lo stesso meccanismo è documentato nella
[segnalazione Playwright #42109](https://github.com/microsoft/playwright/issues/42109),
ricondotta dall'autore alla DACL nulla di Temp. Microsoft distingue esplicitamente
[DACL nulla e DACL vuota](https://learn.microsoft.com/en-us/windows/win32/SecAuthZ/null-dacls-and-empty-dacls):
la prima permette accesso alla directory ma non fornisce ACE ereditabili per i figli.
L'indagine locale conferma questa catena; non stabilisce chi o quale programma
abbia modificato originariamente i permessi di Temp.

## Prova controllata ed evidenze

Evidenze locali complete e riproduttori in
`data/derived/playwright-runner-inquiry/`, non versionati. Iniziare da
`diagnosis.summary.json`; seguono i report indicati nei suoi campi.

- `acl.summary.json` e `temp-dacl.summary.json`: descrittori e regole lungo la
  catena, con verifica della DACL nulla.
- `close.summary.json`, `close.log`: riproduttore Node senza runner, SvelteKit,
  Vite o worker dell'analisi. Profilo sotto Temp ordinaria; processo browser
  già terminato, attesa nella cancellazione.
- `normal-temp.summary.json`: stesso script, versione e browser, indirizzando
  soltanto `TEMP`/`TMP` del processo a una directory nuova sotto `data/derived`
  con normali ACL ereditabili. `browser.close()` termina a 731 ms e la pulizia
  del profilo riesce. Anche Chrome locale chiude correttamente:
  `normal-temp.chrome.summary.json`, completamento a 1.543 ms, uscita 0.
- `vote-effect.normal-temp.summary.json`: suite browser VE-03 invariata,
  2 test passati, nessun errore del runner, uscita 0, circa 20,9 secondi.
- `vote-effect.normal-temp.base.summary.json`: stessa verifica con base
  `/elezioni`, 2 test passati, nessun errore del runner, uscita 0,
  circa 19,1 secondi.

Le prove positive mantengono i timeout ordinari: nessun
`PWTEST_CHILD_PROCESS_TIMEOUT` abbreviato e nessuna esclusione di test o di errori.
Le impostazioni `TEMP`/`TMP` sono state limitate ai processi di prova; l'ACL
globale non è stata modificata. Sono conservate anche le precedenti evidenze
negative VE-03, senza riscriverne l'esito.

## Soluzione proposta

Ripristinare la DACL ereditata dalla directory madre sulla cartella Temp
dell'utente, dopo averne salvato il descrittore attuale. Il padre verificato in
questa indagine contiene già regole ereditabili appropriate. Il comando
[`icacls /reset`](https://learn.microsoft.com/windows-server/administration/windows-commands/icacls)
ripristina le ACL ereditate predefinite.

Proposta da eseguire con l'utente interessato, dalla radice del repository:

```powershell
$tempPath = (Get-Item -LiteralPath $env:TEMP).FullName
$backupPath = Join-Path (Get-Location) 'data/derived/playwright-runner-inquiry/temp-acl-before.sddl'
(Get-Acl -LiteralPath $tempPath).Sddl | Set-Content -LiteralPath $backupPath -Encoding utf8
icacls.exe $tempPath /reset
```

Non aggiungere `/T`: non occorre richiedere un reset ricorsivo delle ACL di
tutti i file temporanei. Dopo il ripristino verificare il descrittore e ripetere
la suite compatta dal normale ambiente, senza forzare la terminazione del runner.
Al termine dell'indagine iniziale l'intervento globale era proposto e non
eseguito dall'agente. La verifica successiva al reset comunicato dall'utente
è descritta sotto.

In attesa della correzione dell'ambiente si può indirizzare solo il processo
dei test a una cartella dedicata con ACL corrette, come nella prova controllata.
Non serve cambiare fixture o worker, disabilitare funzionalità del browser,
modificare dipendenze o aumentare il timeout: queste operazioni non correggono
la catena dei permessi identificata.

L'esito pulito ha chiuso la verifica tecnica VE-03. Nessuna campagna di
accettazione lunga eseguita.

## Verifica successiva al reset comunicato dall'utente

Il 31 dicembre 2026, dopo la comunicazione del reset, sono stati controllati
nuovamente permessi e teardown nell'ambiente standard:

- `TEMP` e `TMP` indicano entrambi `C:\Users\forna\AppData\Local\Temp`.
  La DACL non è più nulla. L'utente `forna`, SYSTEM e Administrators hanno
  controllo completo ereditato, con ereditarietà per file e sottocartelle.
- Suite VE-03 alla radice: 2 test passati, zero fallimenti, zero errori del
  runner, codice di uscita 0; durata totale circa 44,6 secondi, incluso avvio
  del server di sviluppo.
- Suite VE-03 con base `/elezioni`: 2 test passati, zero fallimenti, zero
  errori del runner, codice di uscita 0; durata totale circa 9,2 secondi.

Nessun override di `TEMP`/`TMP`, nessun `PWTEST_CHILD_PROCESS_TIMEOUT`
abbreviato, nessuna modifica a test, worker o dipendenze. È stato variato
soltanto il percorso del report per conservare le evidenze precedenti.

Evidenze in `data/derived/playwright-runner-inquiry/post-reset/`: iniziare da
`verification.summary.json`, poi consultare `acl.summary.json`,
`browser.summary.json`, `browser.base.summary.json` e i relativi log completi.
La chiusura del runner è verificata come risolta nell'ambiente normale; il
task di ripristino locale è stato rimosso dal TODO.
