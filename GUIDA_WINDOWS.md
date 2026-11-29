# PSYNET 0.21.33 su Windows (jamovi Solid 2.7.41)

## Requisiti per la compilazione dai sorgenti

1. **jamovi Solid 2.7.41** (Windows x64).
2. **R 4.5 o successivo** per Windows.
3. **Node.js 22** con `npm` (dopo l'installazione di Node.js, riavviare R o RStudio).
4. Connessione Internet attiva durante la build (necessaria per scaricare il compilatore pinnato di jamovi Solid e i binari Windows verificati tramite checksum SHA-256).

## Compilare il file `.jmo` dai sorgenti

1. Estrai `PSYNET_0.21.33_Sorgenti_Solid.zip` in una cartella scrivibile (ad esempio `Documenti/PSYNET`).
2. Apri jamovi Solid 2.7.41 e lascialo aperto (consente il rilevamento automatico anche per installazioni Microsoft Store).
3. Apri R o RStudio e imposta la cartella di lavoro selezionando il file `DESCRIPTION` dentro `PSYNET`:

       setwd(dirname(file.choose()))

4. Avvia lo script di compilazione:

       file.exists("tools/build-jamovi.R")
       source("tools/build-jamovi.R")

   Il primo comando deve restituire `[1] TRUE`. Impostare la cartella o
   `jamovi_home` non avvia la compilazione: il comando che la avvia è `source(...)`.

5. Se jamovi è installato in un percorso personalizzato e non viene rilevato automaticamente, indica la cartella contenente `bin` e `Frameworks` prima di avviare lo script:

       options(jamovi_home = "C:/Program Files/jamovi 2.7.41.0")
       source("tools/build-jamovi.R")

   Adatta il percorso alla tua installazione e usa `/` nelle stringhe R.

6. Al termine, accanto a `DESCRIPTION` verrà generato il modulo pronto per l'installazione:

       PSYNET_0.21.33_Windows_x64_Solid_2.7.41.jmo

   La conferma finale è una riga che inizia con `Windows Solid module:` e
   riporta il percorso del file `.jmo`. Il messaggio
   `Generated official Solid header, UI and package references` è una fase
   intermedia: aspetta la conferma finale e il ritorno del prompt `>` di R.

## Installazione in jamovi

1. Apri jamovi Solid 2.7.41 (x64).
2. Clicca sul pulsante **+** (Modules) → **jamovi library** → **Side-load**.
3. Seleziona `PSYNET_0.21.33_Windows_x64_Solid_2.7.41.jmo`.
4. Avvia l'analisi da **Analyses → PSYNET → Psychometric Network Analysis**.

## Collaudo consigliato dopo l'installazione

1. **Dati ordinali.** Apri `validation/datasets/ordinal-200x10.csv`, imposta le dieci colonne come ordinali con categorie ordinate da 1 a 5 e selezionale in **Network Nodes**. Con **Variable Type** su **Ordinal**, il riepilogo deve riportare 200 casi e 45 archi possibili. Controlla il grafico della rete. Per visualizzare la corrispondenza tra categorie e codici, seleziona **Ordinal Category Coding** nella sezione **Tables**.
2. **Dati continui.** Apri `validation/datasets/continuous-200x10.csv`, imposta le dieci colonne come continue, selezionale e scegli **Continuous**. Con **Complete Cases (Listwise Deletion)**, attiva **Variable Distributions** e confronta i grafici prima e dopo aver selezionato **Apply Rank-Based Normal Scores (NPN)**. Per verificare gli anelli abilita sia **Apparent Predictability** sia la relativa opzione del grafico. Per passare a **Two-Stage FIML**, disattiva prima NPN; il breve messaggio accanto ai controlli indica le combinazioni disponibili.
3. **Bootstrap.** Spunta **Run Bootstrap: Accuracy and Stability** lasciando vuoto **Resamples per Procedure**. Inserisci `40` e premi **Invio**. Verifica l’avanzamento delle due procedure, quindi attiva e disattiva le singole tabelle e figure. Deseleziona e riseleziona le metriche già calcolate, anche passando per nessuna metrica selezionata: il bootstrap non deve ripartire. Una metrica mai calcolata richiede invece un calcolo aggiuntivo quando **Run Bootstrap** è attivo. Le 40 repliche servono soltanto a questo collaudo.
4. **Grafici e colori.** I grafici occupano 600 × 450 pixel; quelli di centralità 600 × 400. I profili Raw e Standardized usano il formato dello script standalone: linee grigie, punti neri e pannelli disposti automaticamente in base alle metriche selezionate (quattro metriche in una griglia 2 × 2). La dimensione esterna del grafico resta fissa al variare delle metriche selezionate; cambiano la disposizione e lo spazio dei pannelli interni. Rimane disponibile il ridimensionamento manuale previsto da jamovi. Aggiungere una tabella non deve ridimensionare gli altri output. Le tabelle ampie scorrono all'interno del loro contenitore. Inserisci colori come `#3477AE`; `theme` o un campo vuoto ripristinano il colore predefinito.
5. **Salvataggio.** Salva il file `.omv` con colori personalizzati per alcune variabili. Riaprilo e verifica le associazioni tra nomi, nodi numerati e colori.

## Usare i risultati senza avviare altri bootstrap

Una volta terminato il calcolo, puoi deselezionare **Run Bootstrap**. I risultati
completati restano disponibili e puoi modificare la selezione delle tabelle,
dei grafici e delle metriche da visualizzare. Se aggiungi una metrica che non
era stata calcolata, i suoi risultati bootstrap vengono indicati come non
calcolati. Riattivando **Run Bootstrap**, il modulo calcola ciò che manca.

La tabella facoltativa **Bootstrap Details** descrive i calcoli effettivamente
eseguiti. Cambiare un campo nella schermata non modifica retroattivamente
il numero di repliche, il seed o la configurazione dei processi di un risultato
già prodotto. Se modifichi dati o impostazioni statistiche con **Run Bootstrap**
disattivato, le tabelle inferenziali e i grafici bootstrap incompatibili vengono
nascosti. Ripristinando la configurazione corrispondente ai risultati conservati,
questi tornano disponibili senza nuovi ricampionamenti. Anche una configurazione
temporaneamente incompatibile conserva la cache, mostrando una spiegazione
dell'impostazione da correggere.
