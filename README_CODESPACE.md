# Whoop Metrics Dashboard – GitHub Codespace Ready

## 🔒 Keep This Repository Private
Sensitive data (Whoop tokens, personal metrics, OAuth secrets) may live in your working tree. Before pushing to GitHub:
- Create a **private** repository.
- Double-check `.gitignore` exclusions for data and credentials.

## 🚀 Launching a Codespace
This repo now includes a `.devcontainer` definition tailored for R + Shiny:
- ✅ Latest stable R from the Dev Container `r` feature
- ✅ `renv` bootstrap automatically via `postCreateCommand`
- ✅ VS Code extensions for R, Quarto, CSV/YAML editing
- ✅ Port 3838 pre-forwarded for Shiny apps

**Start it up**
1. Push the repo to GitHub (see “Push to GitHub”).
2. Click **Code → Codespaces → Create codespace on main**.
3. Wait for the container build (~5 minutes first run). The bootstrap script installs `renv` and all required packages.
4. When the prompt appears, you can run the Shiny app:
   ```r
   shiny::runApp(port = 3838, host = "0.0.0.0")
   ```

## 📦 Package Management with renv
The entry point `renv-setup.R` (also re-exported via `renv_init.R`) handles both fresh setups and restores:
```r
# Restore/update the project library
source("renv-setup.R")

# or, equivalently
source("renv_init.R")
```

What it does:
- Initializes `renv` if no lockfile exists.
- Restores the lockfile when present.
- Ensures core Shiny dependencies (`shiny`, `tidyverse`, `plotly`, etc.) are installed.
- Updates `renv.lock` when packages change.

## 📁 Repository Layout
```
whoopmetrics-codespace/
├── .devcontainer/
│   └── devcontainer.json   # Codespace config (R, extensions, postCreate hook)
├── app.R                   # Main Shiny application
├── modules.R               # Shiny modules
├── config_loader.R         # Helper for YAML config (config.yaml stays local)
├── data/                   # Local data only (ignored by git)
├── renv-setup.R            # Bootstrap script (run on Codespace start)
├── renv_init.R             # Thin wrapper for IDE convenience
├── renv.lock               # Package lockfile
└── .Rprofile               # R session defaults (Posit PPM, renv activation)
```

## ✨ VS Code Experience
Codespaces pre-installs:
- R Language & Debugger
- Quarto
- Jupyter tooling for quick notebooks
- Rainbow CSV, Excel Viewer, YAML language support

Session settings enable bracketed paste, session watcher, and format-on-save by default.

## 🔁 Push to GitHub
1. `git init` (if not already a repo).
2. `git remote add origin git@github.com:<you>/<private-repo>.git`.
3. Commit your work: `git add .` then `git commit -m "Initial import"`.
4. Push: `git push -u origin main` (create the branch first if needed).
5. Open the repository in GitHub and launch a Codespace.

> ⚠️ Before committing, remove or keep untracked any files in `data/` or other sensitive credentials.

## 🛠️ Troubleshooting
- **Package build failures**: rerun `source("renv-setup.R")`; it will reinstall missing packages.
- **Port conflicts**: `shiny::runApp(port = 3839, host = "0.0.0.0")` and expose the new port.
- **Reset renv state**:
  ```r
  renv::deactivate()
  unlink("renv/library", recursive = TRUE)
  source("renv-setup.R")
  ```

## 🔐 Security Checklist
- Do not commit tokens, API keys, or personal exports.
- Use `Sys.setenv()` or GitHub Secrets for runtime credentials.
- Review `.gitignore` before each push.

Once bootstrapped, the Codespace is ready for daily development—open the project, run `shiny::runApp()`, and iterate safely in the cloud.
