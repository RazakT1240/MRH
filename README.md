# Tarification MRH Occupant

Projet de tarification actuarielle non-vie (Multirisque Habitation, Occupant) : simulation d'un
portefeuille multi-peril, modelisation GLM par garantie, challengers Machine Learning (Random
Forest, GBM), prime pure, impact tarifaire ancien vs nouveau tarif, et controle de non-regression
recette / production. Le tout est expose dans un dashboard Shiny.

## Structure du projet

```
MRH/
  R/                    Modules de calcul (source unique de verite)
    00_config.R           constantes metier (frequences, severites, palette)
    01_simulation.R        generateur de portefeuille MRH simule
    02_glm.R                GLM frequence (Poisson / Binomiale Negative) et severite (Gamma)
    03_ml_challengers.R      challengers GLM / Random Forest / GBM
    04_metrics.R              RMSE, MAE, Gini, Lorenz, calibration
    05_prime.R                 prime pure multi-peril + prime commerciale
    06_impact_tarifaire.R       impact ancien -> nouveau tarif (gagnants/perdants, S/P, CA)
    07_controle_recette.R        controle de non-regression recette vs production
    08_selection_modele.R         selection de variables, choix de loi, Tweedie, tuning RF/GBM
    utils.R                       helpers transverses (formatage, coalescing)

  scripts/               Points d'entree
    install_packages.R      installe les dependances (a lancer une fois)
    run_controls.R            simule + ajuste + imprime tous les controles (Phase 1)
    run_selection.R            selection & optimisation de modeles (Phase 1b)
    generate_data.R             pre-calcule les .rds pour l'app (data/processed/)
    generate_models.R            modeles additionnels pour SHAP / PDP (iml)
    prepare_deploy.R              copie R/ et data/processed/ dans app/ pour shinyapps.io

  data/processed/        Sorties .rds pre-calculees (chargees par l'app au demarrage)

  app/                   Dashboard Shiny (bs4Dash, theme "Habitat")
    global.R, ui.R, server.R   ossature de l'app
    tabs/                        UI de chaque paquet d'onglets (ui_<nom>())
    logic/                        logique serveur de chaque paquet (server_<nom>())
    R/, data/                     copies generees par prepare_deploy.R (non versionnees,
                                   necessaires uniquement pour un deploiement shinyapps.io
                                   autonome ; en local l'app lit directement R/ et data/processed/)
```

## Mise en route

```powershell
& "$env:USERPROFILE\anaconda3\Scripts\activate.bat"   # si Anaconda gere l'environnement R
Rscript scripts/install_packages.R
```

### 1. Controles et exploration (console)

```r
source("scripts/run_controls.R")
res <- run_controls_mrh(n = 200000)

source("scripts/run_selection.R")
sel <- run_selection_mrh(n = 150000, rapide = TRUE, peril_test = "vol")
```

### 2. Dashboard Shiny

```r
source("scripts/generate_data.R")     # pre-calcule data/processed/*.rds (necessaire)
source("scripts/generate_models.R")   # modeles additionnels pour SHAP / PDP / Tweedie
shiny::runApp("app")
```

### 3. Deploiement (shinyapps.io)

```r
source("scripts/prepare_deploy.R")    # copie R/ et data/processed/ dans app/
rsconnect::deployApp("app")
```

## Points cles de conception

- **Structure de risque simulee et connue** : les coefficients log-lineaires de
  `01_simulation.R` sont explicites (avec non-linearites et interactions volontaires), ce qui
  permet de verifier que les modeles la retrouvent bien.
- **Ecart recette/production injecte** : une surprime zonier de +12% (zones 7-8) est presente en
  recette mais absente en production, a des fins de demonstration du module de controle
  (`07_controle_recette.R`).
- **Champion operationnel vs benchmark** : le GLM reste le modele de production
  (interpretabilite, conformite regulateur) ; Random Forest et GBM servent de challengers pour
  detecter des interactions/non-linearites a reinjecter dans le GLM.
