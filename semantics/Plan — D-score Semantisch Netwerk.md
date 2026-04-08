# Plan: D-score Semantisch Netwerk — Proof-of-Concept

## Context

Het `dfine` package biedt Rasch-gebaseerde schaalconstructie voor ontwikkelingsitems (kindontwikkeling, GSED). Het huidige `equate` systeem — dat bepaalt welke items equivalent zijn — is handmatig opgesteld door experts maar niet systematisch bijgehouden.

Dit project onderzoekt of een LLM (Claude embeddings) dezelfde clustering kan reproduceren, en vergelijkt drie scenario's:

1. **Puur semantisch** — alleen itemteksten, geen empirische data
2. **Semantisch + tau** — tekst + bekende moeilijkheidswaarden (gsed2510 key)
3. **Semantisch + pass-fail** — tekst + ruwe responsedata (childdevdata 10 datasets samengevoegd)

## Resultaat

Een los script `scripts/dfine_run.R` met functie `dfine_run(input_csv, scenario)` dat per item oplevert:
- `cluster` — clusterindeling
- `difficulty` — geschatte moeilijkheid (D-score)
- `infit` / `outfit` — Rasch-fit (indien beschikbaar)
- `confidence` — hoog / middel / laag
- `status` — empirisch / semantisch / onzeker

## Beschikbare data

| Bron | Inhoud | Gebruik |
|---|---|---|
| `dscore::get_itemtable()` | 3836 items met label | Tekst voor embeddings |
| `dscore::builtin_itembank` (key `gsed2510`) | 571 items met tau | Scenario 2 |
| `childdevdata` (10 datasets samengevoegd) | 1299 items × ~26k observaties (pass/fail) | Scenario 3 |

## Architectuur

```
input_csv
    ↓
1. Embeddings via Claude API (text-embedding of messages API)
    ↓
2. Clustering (hierarchisch of k-means op cosine-afstand)
    ↓
3. Moeilijkheidsschatting
    ├── Scenario 1: cluster-mediaan van bekende tau's (fallback: NA)
    ├── Scenario 2: empirische tau waar beschikbaar, cluster-mediaan elders
    └── Scenario 3: Rasch via dfine::rasch() op pass-fail data, cluster-mediaan elders
    ↓
4. Kwaliteitsbeoordeling (infit/outfit, cluster-spreiding)
    ↓
5. Confidence score berekenen
    ↓
output data frame
```

## Implementatiestappen

### Stap 1: Input & embedding-functie
- Lees CSV met minimaal kolommen `item`, `label`
- Roep Claude API aan via `httr2` of `curl` in R (geen Python nodig)
- Sla embeddings op als matrix (3836 × embedding_dim)
- Cache naar `.rds` bestand om herhaald API-gebruik te vermijden

### Stap 2: Clustering
- Bereken cosine-afstandsmatrix
- Hiërarchische clustering (`hclust` met `ward.D2`)
- Bepaal aantal clusters via `cutree()` — begin met k=50-100 als PoC
- Sla clusterindeling op

### Stap 3: Moeilijkheidsschatting per scenario

**Scenario 1 (puur semantisch):**
- Geen empirische data
- Difficulty = mediaan tau van items in cluster die WEL tau hebben (uit gsed2510)
- Confidence = laag als geen tau in cluster, middel als interpolated

**Scenario 2 (tau beschikbaar):**
- Koppel tau uit `builtin_itembank[key=="gsed2510"]` aan items
- Items zonder tau: schat via gewogen gemiddelde van cluster-buren (gewicht = 1/cosine_dist)
- Confidence = hoog (empirisch), middel (geïnterpoleerd), laag (geen buren)

**Scenario 3 (pass-fail):**
- Combineer alle 10 childdevdata datasets in wide format (1299 items × ~26k observaties)
- Rasch-schatting via `dfine::rasch(shape="wide")` op samengestelde response-matrix
- Transformeer naar D-score via `dfine::set_anchor()`
- Items buiten dataset: cluster-gebaseerde schatting (als scenario 2)
- Confidence = hoog (Rasch OK), middel (cluster), laag (geen data)

### Stap 4: Kwaliteitsbeoordeling
- Infit/outfit: uit `calculate_fit_statistics()` (scenario 3) of NA
- Cluster-spreiding: SD van tau's binnen cluster
- Item-afwijking: |item_tau - cluster_mediaan_tau|

### Stap 5: Confidence score
| Conditie | Confidence |
|---|---|
| Rasch succesvol + fit OK + kleine cluster-spreiding | hoog |
| Tau beschikbaar + kleine cluster-spreiding | middel |
| Alleen semantisch of grote spreiding | laag |

## Bestandsstructuur

```
scripts/
  dfine_run.R          # Hoofd-functie dfine_run() + hulpfuncties
  dfine_run_demo.R     # Demo-script dat alle 3 scenario's uitvoert en vergelijkt
cache/
  embeddings.rds       # Gecachete embeddings (niet in git)
```

## Kritieke afhankelijkheden
- `httr2` of `curl` — Claude API aanroep
- `dfine::rasch()` in `R/rasch.R` — Rasch schatting
- `dfine::calculate_fit_statistics()` in `R/calculate_fit_statistics.R`
- `dfine::set_anchor()` in `R/set_anchor.R`
- `dscore::get_itemtable()`, `dscore::builtin_itembank`
- `childdevdata` (10 datasets)

## Verificatie
1. `dfine_run("input.csv", scenario=1)` draait zonder fouten
2. Output bevat alle 5 kolommen voor alle items
3. Clusters zien er inhoudelijk plausibel uit (handmatige spot-check)
4. Scenario 2 en 3 geven smallere confidence-intervallen dan scenario 1
5. Demo-script vergelijkt de drie scenario's visueel (tau-contrast plot)
