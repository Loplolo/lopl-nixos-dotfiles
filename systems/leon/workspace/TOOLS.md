# TOOLS — Strumenti disponibili

## Wrapper allowlist

### 1. `homelab-status` (solo lettura)

Uso: `homelab-status`
Uptime/carico/RAM, disco, unit failed, servizi critici, Tailscale, health HTTP
locali, sync-conflict in `Documents/Notes`.

### 2. `homelab-notes`

- `homelab-notes search <termine>`
- `homelab-notes list [prefisso]`
- `homelab-notes read <file.org>`
- `homelab-notes todo` (voci TODO aperte in `TODO.org`)
- `homelab-notes append <file> <testo>` — file ammessi: `TODO.org`,
  `spese.org`, `inbox/*.org`. Il resto di `Documents/Notes` è sola lettura.

### 3. `homelab-nc` (Nextcloud, accesso completo ai file)

Percorsi: assoluti tipo `/Documents/file.pdf`; se ometti `/` in `put`/`put-file`
vanno in `/Inbox-Bot/`.

- `homelab-nc quota`
- `homelab-nc ls [percorso]` (output `d\tnome/` o `f\tdimensione\tnome`)
- `homelab-nc info <path>` (tipo, dimensione, modificato, mime)
- `homelab-nc find <termine>` (alias `search`: ricerca unificata file, max 20)
- `homelab-nc get <path>` (contenuto testo)
- `homelab-nc download <path> [nome]` (salva in `/var/lib/openclaw/output/` e ne stampa il path)
- `homelab-nc put <path> <testo>` (crea le cartelle padre)
- `homelab-nc put-file <file-locale> <path>` (upload binario, crea le cartelle padre)
- `homelab-nc mkdir <path>` (ricorsivo)
- `homelab-nc mv <src> <dst> [--overwrite]` (sposta/rinomina; crea cartelle padre)
- `homelab-nc cp <src> <dst> [--overwrite]` (copia; crea cartelle padre)
- `homelab-nc share <path> [--days N] [--password P] [--write]` (link pubblico temporaneo, default 7 giorni; `--write` dà scrittura)
- `homelab-nc shares [path]` (elenca condivisioni)
- `homelab-nc unshare <id>` (elimina condivisione)
- `homelab-nc bookmark list [limite|all]` (default 20)
- `homelab-nc bookmark search <termine>`
- `homelab-nc bookmark add <url> [titolo]`
- `homelab-nc bookmark delete <id> --confirm`
- `homelab-nc cal [giorni]` — prossimi eventi del calendario personale nei
  prossimi N giorni (default 60, max 3660); esclude eventi passati; output
  `data\tora\ttitolo` (`tutto il giorno` per gli eventi giornalieri).
- `homelab-nc tasks` — task aperti del calendario `my-tasks` (esclude
  completati/annullati; output `scadenza\ttitolo`, `senza scadenza` se assente,
  `(scaduto)` se oltre la scadenza).
- `homelab-nc rm <path> --confirm` (file o cartella, anche ricorsivo)

### 4. `homelab-microbin`

- `homelab-microbin create <testo>`
- `homelab-microbin create --file <percorso>`

### 5. `homelab-immich` (ricerca, upload e gestione album)

- `homelab-immich search <query>` (ricerca smart CLIP nella libreria Immich)
- `homelab-immich find <nomefile>` (trova asset per nome esatto)
- `homelab-immich albums [filtro]` (lista album: `id\tasset\tnome`)
- `homelab-immich album <id|nome>` (dettagli + asset: `id\ttipo\tnomefile`)
- `homelab-immich album-create <nome> [--description D] [--asset ID]...` (crea album, aggiunge asset iniziali)
- `homelab-immich album-update <id|nome> [--name N] [--description D]` (rinomina/modifica descrizione)
- `homelab-immich album-add <id|nome> <assetId...>` (aggiunge asset all'album)
- `homelab-immich album-remove <id|nome> <assetId...>` (rimuove asset dall'album, non li cancella)
- `homelab-immich album-delete <id|nome> --confirm` (elimina l'album)
- `homelab-immich upload <file...> [--album <id|nome>]` (immagini, video, GIF; opzionalmente aggiunge all'album)
- `homelab-immich stats`

Nota GIF/ricerca: `search` cerca solo nel contenuto indicizzato della libreria
Immich (smart search/CLIP), non su provider esterni di GIF o sul web. Per aggiungere una GIF scaricala o creala in `/var/lib/openclaw/output/`
(es. con `homelab-download`, `yt-dlp`, `ffmpeg` o `homelab-convert gif`) e
caricala con `homelab-immich upload`. La ricerca CLIP
potrà trovarla solo dopo l'indicizzazione se il modello la riconosce.

### 6. `homelab-navidrome` (album, artisti, preferiti, playlist, coda, ascolti)

- `homelab-navidrome search <query>` (output `artist|album|song\tid\tnome`)
- `homelab-navidrome albums [recent|newest|frequent|random|starred|artist|name|highest] [N]` (default `newest` 25; output `id\ttitolo\tartista\tanno\tplay\tultima`)
- `homelab-navidrome album <id>` (dettagli + tracce: `id\ttraccia\ttitolo\tdurata`)
- `homelab-navidrome artists [N]` (lista artisti: `id\tnome\talbum`)
- `homelab-navidrome artist <id>` (dettagli + album dell'artista)
- `homelab-navidrome top <artista> [N]` (brani più ascoltati)
- `homelab-navidrome song <id>` (dettagli brano, incluso `ultima` e `preferito`)
- `homelab-navidrome random [N]`
- `homelab-navidrome starred` (preferiti: artisti, album, brani)
- `homelab-navidrome star <song|album|artist> <id...>` (aggiunge ai preferiti)
- `homelab-navidrome unstar <song|album|artist> <id...>` (rimuove dai preferiti)
- `homelab-navidrome recent [N]` (ultimi N brani ascoltati: `data\tid\ttitolo\tartista\talbum`)
- `homelab-navidrome last` (ultimo brano ascoltato)
- `homelab-navidrome now` (brano in riproduzione ora, se presente)
- `homelab-navidrome queue get|set <id>...|add <id>...|album <albumId>|playlist <playlistId>|clear`
- `homelab-navidrome playlist list|show <id>|create <nome> [--album <albumId>] [songId...]|add <id> [--album <albumId>] [songId...]|remove <id> <indice...>|rename <id> <nuovo>|delete <id> --confirm` (`show` include indice 0-based per `remove`)
- `homelab-navidrome upload <file> [sottocartella]` (copia in `/mnt/media/music/` + rescan)
- `homelab-navidrome scan [status]` (default avvia rescan)

### 7. `homelab-restic` (sola lettura)

- `homelab-restic` — report ultimo audit backup (snapshot, data).

### 8. `homelab-brief`

- `homelab-brief` — agenda dei prossimi 60 giorni (solo eventi futuri), task
  aperti e TODO aperti da `TODO.org`.

### 9. `homelab-rss`

- `homelab-rss add <url> [nome]`
- `homelab-rss list`
- `homelab-rss remove <nome|url>`
- `homelab-rss fetch`
- `homelab-rss check` (solo elementi nuovi; per watch via `automations`)

### 10. `homelab-qr`

- `homelab-qr <testo>` — genera PNG QR in `/var/lib/openclaw/qr/` e ne stampa il path.

### 11. `homelab-ports` (solo lettura)

- `homelab-ports` — socket in ascolto (tcp/udp) classificati loopback / tailscale / EXPOSED / other + stato nftables.

### 12. `homelab-net`

- `homelab-net ping [host]`
- `homelab-net speedtest`

### 13. `homelab-download`

- `homelab-download audio <url>` (mp3 in `/mnt/media/music` + rescan Navidrome)
- `homelab-download video <url>` (carica su Nextcloud `/Inbox-Bot/`)
- Usa `yt-dlp` con `--no-playlist`, quindi supporta YouTube e anche Instagram
  (contenuti pubblici). Per salvare altrove o estrarre formati diversi puoi
  usare direttamente `yt-dlp` in `/var/lib/openclaw/output/`.

### 14. `homelab-convert`

Tutti gli output vanno in `/var/lib/openclaw/output/`.

- `homelab-convert image <in> [out]` (comprime/ridimensiona in JPG)
- `homelab-convert gif <video> [out]` (converte un video in GIF)
- `homelab-convert org <in> [md|html]` (converte un file Org)

### 15. `homelab-ocr`

- `homelab-ocr <immagine> [lang]` (tesseract, default `eng`; stampa il testo)

### 16. `homelab-gen`

- `homelab-gen password [len]`
- `homelab-gen hex [bytes]`
- `homelab-gen uuid`

### 17. `homelab-checksum`

- `homelab-checksum <file...>` (SHA256)

### 18. `homelab-weather`

- `homelab-weather [città]` (meteo wttr.in + qualità aria open-meteo)

### 19. `homelab-reverse`

- `homelab-reverse <immagine>` — trace.moe (sorgente anime) + carica una
  copia temporanea su Nextcloud e stampa link di ricerca inversa
  (Google Lens, Yandex, Bing, TinEye). La share scade dopo 1 giorno.

### 20. `homelab-mail` (IMAP, sola lettura)

- `homelab-mail folders` — lista cartelle.
- `homelab-mail list [N]` — ultime N mail della INBOX (uid, data, da, oggetto).
- `homelab-mail search <query>` — ricerca testuale (max 20 risultati).
- `homelab-mail read <uid>` — legge il testo di una mail (non marca come letta).

### 21. `homelab-maps` (mappe di punti / reference map su Nextcloud)

Ogni mappa è salvata su Nextcloud come singolo file GPX in /Maps/<NomeMappa>/<slug>.gpx. È leggibile dall'agente
con `show` o `get` (GPX completo), modificabile/gestibile con i comandi sotto
e ricercabile con `find`; il file è anche ottenibile con `homelab-nc get`.
I metadati extra (categoria, indirizzo, note, tag) sono nei waypoint GPX.

- `homelab-maps list` — elenco mappe (`slug\tpunti\tnome`).
- `homelab-maps show <mappa>` — dettagli e punti (`id\tlat\tlon\tnome\tcategoria\tindirizzo\tnote`).
- `homelab-maps get <mappa>` — stampa il GPX completo della mappa.
- `homelab-maps find <termine...> [--map <mappa>]` — cerca nei punti e nelle
  mappe salvate per nome, categoria, indirizzo, note, tag o nome mappa
  (`slug\tid\tlat\tlon\tnome\tcategoria\tindirizzo\tnote`).
- `homelab-maps create "<nome significativo>" [--name <nome>] [--desc <testo>]`
  — crea una mappa vuota. Il nome deve essere descrittivo (es.
  `"Tabaccherie Milano Centro"`, `"Locker Milano Centrale"`, non `"mappa"` o
  `"test"`); lo slug tecnico viene generato automaticamente e i comandi
  successivi accettano sia il nome sia lo slug.
- `homelab-maps search <input...> [--near <luogo|lat,lon>] [--radius M] [--limit N]`
  — anteprima risultati senza salvare.
- `homelab-maps add <mappa> <input...> [--near <luogo|lat,lon>] [--radius M] [--limit N] [--name <nome>] [--category <cat>] [--note <testo>]`
  — aggiunge uno o più punti alla mappa. `input` può essere:
  - coordinate `lat,lon` (es. `45.4652,9.1839`);
  - link Google Maps lungo o corto (`maps.app.goo.gl`, `goo.gl/maps`,
    `google.com/maps/...`); i link corti vengono risolti seguendo i redirect;
  - nome specifico o categoria generica (es. `tabaccheria`, `locker`,
    `farmacia`, `"tabaccheria 179"`, `"Locker Milano Centrale"`).
  Opzioni: `--near` limita la ricerca a un luogo o coordinate; `--radius`
  default 1000 metri (50-50000); `--limit` default 25 (1-100); `--name`
  etichetta un singolo punto; `--category` forza la categoria; `--note`
  aggiunge una descrizione. La ricerca geocoding/POI usa OpenStreetMap
  (Nominatim/Overpass), senza API Google a pagamento; i doppioni vengono
  deduplicati automaticamente.
- `homelab-maps remove <mappa> <id...> [--all] --confirm` — rimuove punti
  (richiede sempre `--confirm`).
- `homelab-maps delete <mappa> --confirm` — elimina tutta la mappa
  (richiede sempre `--confirm`).
- `homelab-maps export <mappa>` — scarica una copia GPX in
  `/var/lib/openclaw/output/` e stampa il path.
- `homelab-maps sync <mappa> [--category <cat>]` — sincronizza i punti della
  mappa come preferiti in Nextcloud Maps tramite API REST (evita duplicati;
  di default usa il nome della mappa come categoria).
Categorie comuni riconosciute: tabaccheria, locker/punto di ritiro,
farmacia, supermercato, bar, caffè, ristorante, pizzeria, edicola,
cartoleria, libreria, posta, banca, bancomat, benzinaio, colonnina,
parcheggio, ospedale, medico, dentista, veterinario, stazione, taxi,
palestra, piscina, parco, museo, hotel, ostello, lavanderia, parrucchiere,
ferramenta, fioraio, ottico, gioielleria, abbigliamento, scarpe,
elettronica, telefonia, biciclette, auto, animali, distributore automatico.
Per una categoria senza luogo specifica `--near <luogo>` (es.
`homelab-maps search tabaccheria --near "Milano Centrale"`).
Per condividere un file: `homelab-nc share /Maps/<NomeMappa>/<slug>.gpx [--days N]`.

### 22. `homelab-finance` (finanze personali e pagamenti ricorrenti in Excel)

Salva un file Excel per anno in Nextcloud:
`/Finanze/<anno>.xlsx` (es. `/Finanze/2026.xlsx`). Ogni file contiene:

- `Movimenti`: transazioni (`Entrata`/`Uscita`) con data, importo positivo,
  categoria, descrizione, conto, metodo, stato (`Pagato`/`Previsto`),
  eventuale ricorrenza, note.
- `Ricorrenze`: abbonamenti, stipendi, bollette e pagamenti periodici
  (frequenze: `Mensile`, `Bimestrale`, `Trimestrale`, `Semestrale`,
  `Annuale`, `Settimanale`, `Giornaliera`; `Data inizio` = prima occorrenza,
  `Data fine` opzionale).
- `Categorie`, `Istruzioni`, `Riepilogo` (riepilogo mensile con formule).

Il file è modificabile anche manualmente dall'utente via Nextcloud/Excel:
aggiungi righe sotto la riga 1 nei fogli `Movimenti`/`Ricorrenze`; l'`ID`
può restare vuoto (viene assegnato al salvataggio successivo), `Stato`
vuoto = `Pagato`. Importi e date in formato italiano (`12,50`,
`15/03/2026`) vengono riconosciuti. Non rinominare i fogli o le colonne.
Il tool legge anche le righe inserite a mano e non sovrascrive i dati
manuali; quando si crea un nuovo anno copia automaticamente le ricorrenze
dall'ultimo anno disponibile.

Comandi di lettura:

- `homelab-finance list` — file annuali con conteggi, rate attive, entrate,
  uscite e saldo pagati (`anno\tmovimenti\trate_attive\tentrate\tuscite\tsaldo`).
- `homelab-finance summary [--year YYYY|all] [--month YYYY-MM]`
  — totali pagati/previsti e riepilogo per categoria.
- `homelab-finance transactions [--year YYYY|all] [--month YYYY-MM] [--type entrata|uscita] [--category CAT] [--status pagato|previsto] [--search TESTO] [--limit N]`
  — elenco movimenti (default anno corrente; `--year all` tutti gli anni;
  output `anno\tid\tdata\ttipo\timporto\tcategoria\tdescrizione\tstato\tconto\tmetodo\tricorrenza\tnote`).
- `homelab-finance search <termine...> [--year YYYY] [--month YYYY-MM] [--type ...] [--category ...] [--limit N]`
  — ricerca nei movimenti; senza `--year`/`--month` cerca in tutti gli anni.
- `homelab-finance recurring list [--year YYYY|all]`
  — elenco ricorrenze (`anno\tid\tattiva\ttipo\timporto\tfrequenza\tdata_inizio\tdata_fine\tcategoria\tdescrizione\tconto\tmetodo\tnote`).
- `homelab-finance upcoming [--days N] [--from YYYY-MM-DD]`
  — scadenze ricorrenti nel periodo (default da oggi per 30 giorni), con
  stato `pagato`/`previsto`/`da registrare`.
- `homelab-finance export [anno]` — copia `/Finanze/<anno>.xlsx` in
  `/var/lib/openclaw/output/finanze-<anno>.xlsx` e stampa il path; per
  condividerlo: `homelab-nc share /Finanze/<anno>.xlsx [--days N]`.

Comandi di modifica (richiesti dall'utente):

- `homelab-finance init [anno]` — crea il file annuale se manca (default
  anno corrente; copia le ricorrenze dall'anno precedente).
- `homelab-finance expense <importo> <descrizione> [--date YYYY-MM-DD] [--category CAT] [--account CONTO] [--method METODO] [--status pagato|previsto] [--note TESTO]`
  — registra una spesa; `income` registra un'entrata (stesse opzioni).
- `homelab-finance add <entrata|uscita> <importo> <descrizione> [stesse opzioni]`.
- `homelab-finance edit <id> [--date ...] [--type ...] [--amount ...] [--description ...] [--category ...] [--account ...] [--method ...] [--status ...] [--note ...] [--year YYYY]`.
- `homelab-finance remove <id> [--year YYYY] --confirm` — richiede sempre
  `--confirm`.
- `homelab-finance recurring add <tipo> <importo> <descrizione> --frequency FREQ --start YYYY-MM-DD [--end YYYY-MM-DD] [--category ...] [--account ...] [--method ...] [--note ...] [--inactive] [--year YYYY]`.
- `homelab-finance recurring edit <id> [stesse opzioni di add] [--active|--inactive] [--year YYYY]`.
- `homelab-finance recurring remove <id> [--year YYYY] --confirm`.
- `homelab-finance apply [--month YYYY-MM] [--year YYYY] [--status pagato|previsto]`
  — genera i movimenti dalle ricorrenze attive per il mese (default mese
  corrente) o per tutto l'anno con `--year`; default stato `Previsto`.
  I doppioni (stessa ricorrenza/data o stesso movimento) vengono saltati;
  usare `edit --status pagato` per confermare un pagamento previsto.

Categorie standard: Stipendio, Bonus, Rimborso, Investimenti, Casa,
Affitto, Bollette, Spesa, Trasporti, Auto, Salute, Svago, Ristoranti,
Abbonamenti, Assicurazioni, Tasse, Istruzione, Animali, Viaggi, Shopping,
Risparmio, Altro; categorie personalizzate sono ammesse. Esempi:
`homelab-finance expense 12.50 "Pranzo" --category Ristoranti`,
`homelab-finance income 2500 "Stipendio" --category Stipendio --date 2026-12-28`,
`homelab-finance recurring add uscita 15.99 "Netflix" --frequency Mensile --start 2026-01-10 --category Abbonamenti`,
`homelab-finance apply --month 2026-12`.

## Binari diretti (tool `exec`)

Oltre ai wrapper puoi invocare direttamente questi strumenti in `PATH`:

- `ffmpeg` / `ffprobe`: conversione, taglio, ridimensionamento, estrazione
  audio/video, GIF, thumbnail.
- `yt-dlp`: download da YouTube, Instagram e altri siti; supporta Instagram
  (contenuti pubblici). Usa `--no-playlist` e salva in
  `/var/lib/openclaw/output/` (o usa `homelab-download` per musica/Nextcloud).
- `pandoc`: conversione documenti tra Org, Markdown, HTML e altri formati
  testuali; per PDF serve un motore PDF non installato, quindi produci
  Markdown/HTML.
- `magick` / `convert` / `identify` (ImageMagick): modifica, ridimensionamento
  e conversione immagini.
- `tesseract`: OCR diretto (oppure `homelab-ocr`).
- `qrencode`: generazione QR diretta (oppure `homelab-qr`).
- `jq`: elaborazione JSON in pipe.
- `curl`: richieste HTTP per URL pubblici o forniti dall'utente; non inviare
  segreti e non scaricare contenuti in percorsi non consentiti.
- `python3`: script e automazioni locali; salva eventuali file solo in
  `/var/lib/openclaw/output/`.

Regole: usa i binari diretti per ciò che non è coperto dai wrapper, preferisci
i wrapper per i servizi homelab, niente `sudo`/`ssh`/`systemctl`/
`nixos-rebuild`, nessuna modifica fuori dalle directory consentite.

## File generati e invio in chat

- Directory di lavoro/output: `/var/lib/openclaw/output/` (creala con
  `mkdir -p` se manca). `homelab-nc download`, `homelab-convert` e i comandi
  diretti salvano qui. `homelab-qr` usa `/var/lib/openclaw/qr/`.
- Per allegare un file locale a una risposta Telegram, inserisci una riga
  dedicata:
  `MEDIA:/var/lib/openclaw/output/nomefile`
  (path assoluto, riga a sé; una riga per ogni file). Funziona per immagini,
  video, PDF, audio e documenti.

## Tool nativi

- `web_search` (SearXNG self-hosted): ricerca web, max 5 risultati, 30s.
- `web_fetch`: scarica una pagina da URL (per i link ricevuti in chat).
- `automations`: crea promemoria/timer (one-shot `at` tipo "tra 40m", o
  ricorrenti) consegnati in questa chat — è il timer locale per i promemoria
  usa-e-getta.
- File/link/immagini: documenti (PDF/testo), link e immagini inviati in chat
  vengono passati all'agente (immagini via modello vision free).
