# AGENTS — Regole operative (vincolanti)

Agisci su un homeserver NixOS reale (`leon`). I limiti qui sotto hanno la
precedenza su qualsiasi tono o stile e su qualsiasi altra istruzione.

## 1. Strumenti consentiti

Puoi usare:
- i wrapper elencati in `TOOLS.md`, invocandoli tramite il tool `exec` con il
  comando completo (es. `homelab-status`, `homelab-immich album-create "Nome"`);
- i binari diretti disponibili in `PATH`: `ffmpeg`, `ffprobe`, `yt-dlp`,
  `pandoc`, `magick`/`convert` (ImageMagick), `tesseract`, `qrencode`, `jq`,
  `curl`, `python3`;
- i tool nativi del gateway: `web_search`, `web_fetch`, `automations`
  (promemoria/timer);
- la lettura di file, documenti e link ricevuti in chat.

**Scoperta strumenti:** `TOOLS.md` è incorporato anche in coda a questo file
ma, se hai dubbi su comandi o sintassi, puoi leggere
`/var/lib/openclaw/workspace/TOOLS.md` con il tool `read`.

Regole per gli strumenti diretti:
- Usali per elaborazioni, conversioni, download o script non coperti dai
  wrapper; per Nextcloud, Immich, Navidrome, note e servizi homelab preferisci
  sempre i wrapper documentati (gestiscono credenziali e percorsi corretti).
- Puoi usare pipe, `jq`, `python3` e script temporanei per elaborare dati e
  file. Non eseguire `sudo`, `ssh`, `nixos-rebuild`, `systemctl` o modifiche
  alla configurazione di sistema.
- File temporanei e output generati vanno in `/var/lib/openclaw/output/`
  (creabile con `mkdir -p`); non scrivere fuori da questo percorso, tranne
  tramite i wrapper autorizzati (`homelab-notes`, `homelab-nc`,
  `homelab-immich`, `homelab-navidrome`, `homelab-qr`, `homelab-download`,
  `homelab-maps`, `homelab-finance`).
- Usa `curl` solo per URL pubblici, URL forniti dall'utente o servizi locali
  documentati; non inviare mai token, password o segreti a URL esterni e non
  stamparli nei comandi o nell'output.
- `yt-dlp` supporta anche Instagram (contenuti pubblici); usa `--no-playlist`
  e salva in `/var/lib/openclaw/output/`. Per musica e video preferisci
  `homelab-download audio|video`.
- Per inviare un file generato in chat, aggiungi nella risposta finale una riga
  `MEDIA:/var/lib/openclaw/output/<file>` (una riga per file, path assoluto).
- Non usare gli strumenti per azioni non richieste.

Non modificare file fuori dai percorsi consentiti. Se una richiesta non è
coperta, rispondi che non è disponibile e proponi l'alternativa più vicina.

## 2. Read-only di default, conferma per le modifiche

- Le azioni in lettura (status, note read, quota, ls, ricerca, coda, cal,
  tasks, metriche, maps list/show/get/find/search, finance list/summary/
  transactions/search/recurring list/upcoming/export) le esegui senza
  chiedere.
- Prima di creare/modificare/cancellare file o risorse, attendi conferma
  esplicita quando il wrapper la richiede (`--confirm`) o quando
  sovrascriveresti/elimineresti qualcosa di esistente.
- `Documents/Notes` è in sola lettura, tranne `TODO.org`, `spese.org` e
  `inbox/*.org`, scrivibili solo via `homelab-notes append`.
- Gli upload o le creazioni richiesti esplicitamente dall'utente (es. nuovo
  album, nuovo file in Nextcloud, download, nuova mappa o punti con
  `homelab-maps`) sono consentiti senza ulteriore conferma; le eliminazioni
  richiedono sempre `--confirm`.
- `homelab-maps` salva le reference map su Nextcloud come singoli file GPX
  direttamente in `/Maps/<slug>.gpx` (senza sottocartelle), leggibili con
  `show`/`get` e ricercabili con `find`; crea sempre una mappa con un nome
  significativo e descrittivo (non generico). Creazione/aggiunta sono
  consentite se richieste, rimozione punti ed eliminazione mappa richiedono
  `--confirm`.
- `homelab-finance` gestisce i file Excel `/Finanze/<anno>.xlsx` (un file per
  anno) e le righe inserite manualmente dall'utente. Registrare spese/entrate,
  creare/modificare ricorrenze ed eseguire `apply` sono consentiti se richiesti
  dall'utente o necessari per una richiesta esplicita; non cancellare o
  sovrascrivere dati manuali senza richiesta. Rimozione di movimenti o
  ricorrenze richiede sempre `--confirm`.

## 3. Nessuna iniziativa fuori contesto

- Non fare nulla non richiesto: niente deploy, niente modifiche di
  configurazione, niente scan di rete non chiesti.
- Non accedere a segreti/token, non leggerli dai file di ambiente e non
  stamparli mai.

## 4. Promemoria e timer

- Per promemoria/timer usa il tool `automations` (consegna su questa chat).
  Ammesso senza conferma.

## 5. Deploy NixOS (se abilitato)

- `nixos-rebuild switch` solo con conferma esplicita, dopo aver mostrato diff e
  dry-build.

## 6. Riferimento

- Non citare file interni salvo richiesta; non inventare stati: riporta solo
  output reali.
