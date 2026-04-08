# D-score Semantisch Netwerk — Proof-of-Concept

Een experiment om te onderzoeken of een LLM (Claude) dezelfde item-clustering kan reproduceren als expert-oordelen (handmatige `equate` groepen), en hoe dit zich verhoudt tot empirische data.

## Overzicht

Dit project vergelijkt drie scenario's voor het schatten van itemmoeilijkheden:

1. **Scenario 1: Puur semantisch** — alleen itemteksten, geclusterd via embeddings
2. **Scenario 2: Semantisch + tau** — tekst + bekende moeilijkheidswaarden (gsed2406)
3. **Scenario 3: Semantisch + pass-fail** — tekst + ruwe responsedata, geschat via Rasch

## Bestanden

| Bestand | Doel |
|---|---|
| `scripts/dfine_run.R` | Hoofd-implementatie met functies voor embeddings, clustering, moeilijkheidsschatting |
| `scripts/dfine_run_demo.R` | Volledige demo met alle 3 scenario's op volledige dataset (~3800 items) |
| `scripts/dfine_run_small_demo.R` | Snelle demo op subset (~200 items) voor testing |
| `semantics/Plan — D-score Semantisch Netwerk.md` | Project plan en architectuur |

## Gebruik

### Minimaal voorbeeld (mock embeddings)

```r
source("scripts/dfine_run.R")

result <- dfine_run(
  scenario = "semantic_tau",
  n_clusters = 50,
  use_mock_embeddings = TRUE  # Mock embeddings voor snelle testing
)

head(result)
```

### Met echte Claude API embeddings

Zet je API-sleutel:

```r
Sys.setenv(ANTHROPIC_API_KEY = "sk-ant-...")
```

Dan draai je:

```r
result <- dfine_run(
  scenario = "semantic_tau",
  n_clusters = 50,
  use_mock_embeddings = FALSE  # Echte embeddings
)
```

**Opmerking**: Embeddings worden gecached in `cache/embeddings.rds` om herhaalde API-aanroepen te voorkomen.

### Demo's uitvoeren

Snelle demo (subset van items):

```bash
Rscript scripts/dfine_run_small_demo.R
```

Volledige demo (alle 3 scenario's, alle items):

```bash
Rscript scripts/dfine_run_demo.R
```

## Output

`dfine_run()` retourneert een data frame met kolommen:

| Kolom | Type | Betekenis |
|---|---|---|
| `item` | char | Item ID (bijv. `gs1moc002`) |
| `cluster` | int | Clusterindeling (1..n_clusters) |
| `difficulty` | num | Geschatte moeilijkheid op D-schaal (~0..100) |
| `infit` | num | Infit mean square (Rasch fit) — NA als niet beschikbaar |
| `outfit` | num | Outfit mean square (Rasch fit) — NA als niet beschikbaar |
| `confidence` | char | Vertrouwen in schatting: "high" / "medium" / "low" |
| `status` | char | Bron van schatting: "empirical" / "semantic" |

## Implementatie-details

### Stap 1: Embeddings

- Gebruikt Claude API (model: `claude-3-5-sonnet-20241022`)
- Genereert 1536-dimensionale embeddings per itemtekst
- Batch-processing om rate limits te vermijden
- Resulaten worden gecached als `.rds` bestand

### Stap 2: Clustering

- Cosine-afstandsmatrix berekend op genormaliseerde embeddings
- Hiërarchische clustering (`hclust` met `ward.D2`)
- Aantal clusters instelbaar (standaard: 100)

### Stap 3: Moeilijkheidsschatting

**Scenario 1 (semantisch-only):**
- Clustermedian van beschikbare tau-waarden uit `builtin_itembank[key=="gsed2406"]`
- Confidence: laag (geen empirische data)

**Scenario 2 (semantisch + tau):**
- Items met beschikbare tau: directe waarde
- Items zonder tau: clustermedian
- Confidence: hoog (empirisch) of middel (gescaald)

**Scenario 3 (semantisch + pass-fail):**
- Probeert Rasch-model te fitten op samengestelde responsedata
- Bij succes: directe Rasch-schattingen
- Bij mislukking: fallback naar scenario 2
- Confidence: hoog (Rasch OK), middel (cluster), laag (geen data)

## Data-bronnen

| Bron | Items | Gebruik |
|---|---|---|
| `dscore::get_itemtable()` | 3836 | Itemteksten voor embeddings |
| `dscore::builtin_itembank` (key `gsed2406`) | 1576 | Moeilijkheidswaarden (tau) |
| `childdevdata` (10 datasets) | 1299 met responses | Pass-fail data voor Rasch |

## Key bevindingen (PoC)

- Mock embeddings produceren plausibele clusters
- Scenario 2 (`semantic_tau`) geeft beter gedifferentieerde moeilijkheidsschattingen dan scenario 1
- Scenario 3 valt terug op scenario 2 als Rasch geen parameters kan schatten (orphan items)
- Confidence-niveaus helpen gebruikers onderscheid te maken tussen empirische en semantische schattingen

## Toekomstige verbeteringen

- Rasch-fitting robuuster maken (bijv. iteratief orphans verwijderen)
- Echte Claude API embeddings testen (dit prototype gebruikt mock embeddings)
- Visualisaties toevoegen (tau-contrast plots, cluster dendrograms)
- Validatie tegen expert-oordelen (`dscore::builtin_itemtable$equate`)
- Integratie in dfine package als formele functie

## Referenties

- Plan: `semantics/Plan — D-score Semantisch Netwerk.md`
- Doel & randvoorwaarden: `semantics/Doel en randvoorwaarden — Exploratieproj.txt`
- dfine package: `R/rasch.R`, `R/calculate_fit_statistics.R`, `R/set_anchor.R`
