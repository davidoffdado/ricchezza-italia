# Le disuguaglianze economiche in Italia

Sito: https://www.davidruffini.com/disuguaglianze/

L'indirizzo davidoffdado.github.io/ricchezza-italia rimanda lì. Per pubblicare una modifica: push di questa repo, poi `npm run deploy` nella cartella `personal-website`, che copia `docs/`.

Portale su redditi, patrimoni e disuguaglianze in Italia: media, mediana, percentili, Gini e quote per ogni comune, provincia e regione, con calcolatori, serie storiche e una guida agli indici.

Il sito è in `docs/` (HTML, CSS e JavaScript, nessuna libreria; caratteri con licenza OFL in `docs/font/`). Si apre anche con un doppio clic su `docs/index.html`.

Pagine: `index` (home), `esplora` (domande, strumenti, confronto e mappa: porta d'ingresso a `reddito`, `patrimonio`, `poverta`, `territori`, `calcola`), `dati` (file da scaricare), `metodo` e `guida`, `informazioni`, `storie` (con `notte`, `banconota`, `discesa`). `quadro`, `chi` e `tempo` sono vecchi indirizzi che rimandano alle pagine nuove. Il menu è in `js/comune.js`, mappe e testi del metodo in `js/visivo.js`.

## Aggiornare i dati

Dalla cartella del progetto, con R (pacchetti `data.table`, `jsonlite`, `readxl`, `sf`, `rmapshaper`, `wid`):

```
Rscript script/03_scarica_fonti.R aggiorna   # MEF, BCE, Istat, Eurostat, Banca d'Italia
Rscript script/04_redditi_territori.R        # redditi 2000-oggi per territorio
Rscript script/05_patrimonio.R               # patrimonio: BCE e SHIW
Rscript script/06b_gruppi.R                  # genere, età, lavoro; verifica del metodo sulle regioni
Rscript script/06c_poverta.R                 # povertà: Istat ed Eurostat
Rscript script/07_dati_sito.R                # scrive docs/dati
node script/08_controllo.js                  # il sito calcola come R?
python script/09_dati_scaricabili.py          # CSV, zip e pagina docs/dati.html
```

`01` e `02` scaricano e puliscono le serie del World Inequality Database (una volta l'anno). `06_mappa.R` serve solo se cambiano i confini: legge gli shapefile Istat 2025, da scaricare a parte. Se il MEF pubblica un nuovo anno con comuni nuovi va aggiornato `dati/raccordo_comuni_2026.csv`.

Quando escono: BCE ogni trimestre, MEF in primavera, Istat e WID una volta l'anno, Banca d'Italia (SHIW) ogni due anni circa.

## Metodo e limiti

Spiegati nella pagina `docs/guida.html`. In breve: il MEF pubblica i comuni in 8 fasce di reddito, quindi tutto tranne la media è una stima (`script/distribuzione.R`). Per il patrimonio non ci sono dati ufficiali sotto il livello regionale.

I microdati della Banca d'Italia non sono nella repo: `03_scarica_fonti.R` li scarica dalla fonte. Qui ci sono solo dati aggregati.
