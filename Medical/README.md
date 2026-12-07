# Demographic Bias Audit of Glaucoma Detection AI

A reproducible Python toolkit for auditing **demographic disparities in ophthalmic AI**. It evaluates a glaucoma-detection model built from scanning laser ophthalmoscopy (SLO) fundus images across **race, gender, ethnicity, and language**, and goes beyond measuring gaps to ask **why they exist, whether they are real, and whether proposed fixes help**.

![Python](https://img.shields.io/badge/python-3.10%2B-blue)
![Jupyter](https://img.shields.io/badge/notebooks-Jupyter-orange)
![License](https://img.shields.io/badge/license-MIT-green)

---

## Table of Contents
- [Motivation](#motivation)
- [Key Questions Answered](#key-questions-answered)
- [Repository Contents](#repository-contents)
- [Data](#data)
- [Installation](#installation)
- [Usage](#usage)
- [What the Analysis Covers](#what-the-analysis-covers)
- [Outputs](#outputs)
- [Results](#results)
- [Limitations](#limitations)
- [Responsible Use](#responsible-use)
- [Testing and Validation Status](#testing-and-validation-status)
- [License](#license)
- [Contact](#contact)

---

## Motivation

AI screening tools can perform unevenly across patient groups, and a single overall accuracy number can hide that. A gap between two groups may reflect real model bias, but it may also reflect differences in disease severity, age, or image quality, and a mitigation that narrows a gap may do so by making the best-served group *worse*. This project builds the statistical machinery to tell these cases apart, with confidence intervals, multiple-testing correction, and seed-to-seed variance throughout.

## Key Questions Answered

| # | Question | Method |
|---|----------|--------|
| 1 | Do groups differ in disease severity (or, without MD, in age / image-quality profile)? | Severity-mix and profile tests |
| 2 | Is a performance gap really a case-mix gap? | Stratified performance, adjusted logistic models, direct standardisation |
| 3 | Does the gap survive when comparing like with like? | Matched cohorts, covariate balance diagnostics, E-values |
| 4 | Are differences between models/mitigations larger than random-seed noise? | Multi-seed variance, paired tests, levelling-down check |
| 5 | Is the model's uncertainty equally trustworthy for every group? | Conformal prediction coverage (standard vs. group-conditional) |
| 6 | Does the problem persist for a continuous target? | MD regression (or age regression when MD is unavailable) with conformal intervals |
| 7 | What drives errors and how much is explained by confounders? | Adjusted error models, G-computation, Oaxaca-Blinder decomposition, empirical-Bayes shrinkage, fairness-impossibility analysis, global multiple-testing ledger |
| 8 | Can demographics be read from the image, and does giving the model demographics help or hurt? | Cross-validated probes, "fairness through awareness" ablation |

## Repository Contents

```
.
├── ophthal_bias_analysis.ipynb        # Notebook 1: full pipeline (EDA -> models -> fairness audit -> mitigation -> deep learning)
├── ophthal_bias_analysis.py           # The same pipeline as a command-line script
├── ophthal_bias_key_questions.ipynb   # Notebook 2: the eight key questions above, self-contained
├── requirements.txt
├── .gitignore                         # keeps patient data and generated results out of version control
└── README.md
```

**Notebook 1 / script** covers exploratory statistics, five model families, a per-group fairness audit, a demographic-leakage audit, mitigation experiments, extended statistical tests, and (optionally) pretrained CNNs with fairness-aware training.

**Notebook 2** is a companion that focuses on *causes and robustness*. It is fully self-contained: it loads the data itself and does not depend on Notebook 1.

## Data

The data are **not included** in this repository. The code expects one `.npz` file per subject, organised into three folders:

```
<ROOT>/
├── Training/     (e.g. 7,000 subjects)
├── Validation/   (e.g. 1,000 subjects)
└── Testing/      (e.g. 2,000 subjects)
```

Folder names are matched flexibly (`train`/`Training`, `val`/`Validation`, `test`/`Testing`, any capitalisation). Each file may contain:

| Field | Description |
|-------|-------------|
| `slo_fundus` | SLO fundus image |
| `glaucoma` | 0 = non-glaucoma, 1 = glaucoma (required) |
| `age`, `gender`, `race`, `ethnicity`, `language`, `maritalstatus` | Demographics (coded integers; `-1` = unknown) |
| `md`, `tds` | Visual-field mean deviation and 52 total-deviation values (**optional**) |
| `note`, `note_extra` | De-identified clinical note, optionally with demographics prepended (**optional**) |

**Optional fields are handled automatically.** If a file contains neither `md` nor `tds`, the severity-based analyses are replaced by age and image-quality versions, and MD regression is replaced by age regression. Every substitution is labelled in the output. MD can also be supplied from a separate CSV (see `MD_CSV` in Notebook 2).

> **Privacy:** Never commit patient data. The included `.gitignore` excludes `*.npz`, caches, and results folders. Confirm that your data use agreement permits the analyses you run.

## Installation

```bash
git clone https://github.com/<your-username>/<your-repo>.git
cd <your-repo>
python -m venv .venv && source .venv/bin/activate      # Windows: .venv\Scripts\activate
pip install -r requirements.txt
```

PyTorch is only needed for the deep-learning components. A CUDA-capable GPU is strongly recommended for them:

```bash
pip install torch torchvision
```

## Usage

### Notebooks

1. Open the notebook in Jupyter.
2. Edit the **configuration cell** and set `ROOT` to the folder that contains `Training/`, `Validation/`, and `Testing/`. On Windows use a raw string, e.g. `ROOT = r"C:\path\to\data"`.
3. Run all cells.

For a quick first pass, use smaller settings in Notebook 2:

```python
N_SEEDS = 3
N_BOOT = 200
N_CONF_REPEATS = 20
```

Full settings (`N_SEEDS = 10`, `N_BOOT = 1000`, `N_CONF_REPEATS = 100`) take considerably longer, on the order of tens of minutes on CPU.

### Command line (Notebook 1 pipeline)

```bash
# Core pipeline: EDA, models, fairness audit, mitigation, extended analysis
python ophthal_bias_analysis.py --root /path/to/data --out results

# Quick run
python ophthal_bias_analysis.py --root /path/to/data --out results --boot 200 --no_extended

# Add pretrained CNNs and fairness-aware training (requires torch; GPU recommended)
python ophthal_bias_analysis.py --root /path/to/data --out results \
    --pretrained --backbones resnet18,efficientnet_b0 \
    --deep_methods reweight,groupdro,adv_dp,adv_eo --epochs 12
```

| Flag | Purpose |
|------|---------|
| `--boot N` | Bootstrap replicates |
| `--cv_folds K` | Folds for the cross-validated audit |
| `--no_eda`, `--no_extended` | Skip the exploratory or extended sections |
| `--pretrained` | Fine-tune pretrained CNNs with fairness-aware training |
| `--backbones` | Any of `resnet18, resnet50, densenet121, efficientnet_b0, convnext_tiny` |
| `--deep_methods` | `reweight`, `groupdro`, `adv_dp`, `adv_eo` |
| `--adv_lambdas` | Adversary strengths to sweep, e.g. `0.3,1,3` |
| `--no_reuse` | Retrain even if saved deep models exist |

## What the Analysis Covers

**Statistical analysis**
- Per-group AUC, sensitivity, specificity, PPV, and calibration with bootstrap and DeLong confidence intervals
- Omnibus permutation tests, equivalence (TOST-style) tests, and power analysis for the smallest detectable gap
- Holm and Benjamini-Hochberg correction across *every* test in the project (a global p-value ledger)
- Mantel-Haenszel stratified odds ratios, age-standardised prevalence, effect sizes, and Bayesian beta-binomial rates
- Empirical-Bayes shrinkage for small intersectional groups

**Causal and confounding analysis**
- Severity-stratified (or age/quality-stratified) performance with direct standardisation
- Matched-cohort analysis with covariate balance diagnostics and E-values for unmeasured confounding
- Oaxaca-Blinder decomposition into explained and unexplained components
- G-computation of covariate-adjusted error rates

**Robustness and uncertainty**
- Multi-seed variance with paired tests, signal-to-noise ratios, and a levelling-down check
- Conformal prediction by group, class, and severity, with abstention analysis

**Models**
- Classical: demographics-only, visual-field, fundus features, clinical-text TF-IDF, and a learner comparison (logistic regression, gradient boosting, random forest, MLP, SVM)
- Deep (optional): pretrained ResNet / EfficientNet / DenseNet / ConvNeXt with Grad-CAM, plus **adversarial debiasing** (gradient reversal), **Group-DRO**, and loss re-weighting
- Bias diagnostics for deep models: embedding probes for demographic leakage, accuracy-fairness trade-off plots

## Outputs

Each run writes tables (`.csv`), figures (`.png`), and a summary to the output folder you choose. Notebook 2 also generates an auto-written **key findings** table that phrases each result in plain language and distinguishes cases where a gap *persists*, is *explained*, or is *masked* by a confounder.

## Results

> **TODO:** Fill in this section from your own runs. Suggested format:

| Analysis | Finding |
|----------|---------|
| Overall performance | AUC = [..] (95% CI [..]) |
| Largest group gap | [group A vs. B]: sensitivity [..] vs. [..] |
| After matching / standardisation | Gap [persists / is explained / emerges] ([..]) |
| Seed variance | Race equalized-odds gap = [..] ± [..] across [N] seeds |
| Best mitigation | [method]: gap [..] → [..], overall AUC change [..] |
| Conformal coverage | Worst-group coverage among cases = [..] (target [..]) |

Include 2–3 representative figures here, for example `![Matched gaps](docs/q3_matched_gaps.png)`.

## Limitations

- Results come from a single dataset with no external validation site, so findings may not transfer to other populations or devices.
- Small groups (for example Asian, Spanish-speaking, "Other" language) yield wide uncertainty. Read the intervals, not just the point estimates.
- Matching and decomposition adjust only for **measured** confounders. E-values quantify sensitivity to unmeasured ones, but cannot rule them out.
- Without visual-field data, **disease severity cannot be controlled**, and severity is often the strongest confounder. Gaps that look absent after age and image-quality adjustment may still reflect severity.
- Image-quality statistics are computed from downsized (64×64) thumbnails.
- Race, ethnicity, and language are used as recorded in the source data; these categories are coarse and may not capture individual identity.

## Responsible Use

This is a research and educational toolkit for **auditing** models. It is **not** a clinical decision tool and has not been validated for patient care. Findings about group differences should be interpreted with clinical and ethical input. Group-specific decision thresholds, which some mitigations use, raise legal and ethical questions about using protected attributes at decision time.

## Testing and Validation Status

The pipelines were developed and smoke-tested end to end on **synthetic data** with planted effects (for example, a group with attenuated image signal and a group with more severe disease), and the analyses recovered those effects. The pretrained-CNN path was tested on CPU with randomly initialised weights; running it with real ImageNet weights requires an internet connection for `torchvision` to download them, and has not been benchmarked on a GPU here. Treat all reported numbers as specific to your data and re-run the notebooks on it.

## License

Released under the MIT License. See `LICENSE` for details. *(Add a `LICENSE` file, and confirm that your dataset's terms permit the use you describe.)*

## Contact

**[Your Name]** · [your.email@example.com] · [LinkedIn / portfolio link]

*If you use this work, please cite the repository and the original dataset.*
