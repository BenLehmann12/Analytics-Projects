"""EDA, genre classification, clustering and similar-film search.
Usage: python films_analysis.py films.csv
Needs: pandas numpy scikit-learn matplotlib joblib
"""
import re, sys
from pathlib import Path
import joblib, matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np, pandas as pd
from sklearn.cluster import KMeans
from sklearn.decomposition import TruncatedSVD
from sklearn.feature_extraction.text import TfidfVectorizer
from sklearn.linear_model import LogisticRegression
from sklearn.metrics import classification_report, f1_score, silhouette_score
from sklearn.metrics.pairwise import linear_kernel
from sklearn.model_selection import train_test_split
from sklearn.multiclass import OneVsRestClassifier
from sklearn.pipeline import make_pipeline
from sklearn.preprocessing import MultiLabelBinarizer, Normalizer

OUT = Path("results")

def load(path):
    df = pd.read_csv(path).dropna(subset=["title", "overview"])
    # Regex rather than literal_eval: a few rows contain [nan]
    df["genres"] = df["genre"].str.findall(r"'([^']+)'")
    # Same title with a different overview is usually a remake, so keep it
    return df.drop_duplicates(subset=["title", "overview"]).reset_index(drop=True)

def eda(df):
    counts = df.genres.explode().value_counts()
    words = df.overview.str.split().str.len()
    print(f"Films: {len(df)} | no genre: {(df.genres.str.len() == 0).sum()}")
    print(f"Median overview words: {words.median():.0f}")
    print(counts.to_string())
    fig, ax = plt.subplots(1, 3, figsize=(18, 5))
    counts[::-1].plot.barh(ax=ax[0], title="Films per genre")
    words.plot.hist(bins=40, ax=ax[1], title="Overview length (words)")
    df.genres.str.len().value_counts().sort_index().plot.bar(ax=ax[2], title="Genres per film")
    fig.tight_layout(); fig.savefig(OUT / "eda.png", dpi=120); plt.close(fig)

def classify(df):
    data = df[df.genres.str.len() > 0]
    mlb = MultiLabelBinarizer()
    Y = mlb.fit_transform(data.genres)
    X = (data.title + ". " + data.overview).to_numpy()
    X_tr, X_te, Y_tr, Y_te = train_test_split(X, Y, test_size=0.15, random_state=42)
    X_tr, X_val, Y_tr, Y_val = train_test_split(X_tr, Y_tr, test_size=0.18, random_state=42)
    model = make_pipeline(
        TfidfVectorizer(stop_words="english", ngram_range=(1, 2), min_df=2, sublinear_tf=True),
        OneVsRestClassifier(LogisticRegression(C=5, class_weight="balanced", max_iter=2000)))
    model.fit(X_tr, Y_tr)
    # Choose the decision threshold on validation data, never on the test set
    P_val = model.predict_proba(X_val)
    t = max(np.arange(0.2, 0.81, 0.05),
            key=lambda t: f1_score(Y_val, P_val >= t, average="micro"))
    pred = model.predict_proba(X_te) >= t
    base = np.zeros_like(Y_te); base[:, np.argsort(Y_tr.sum(0))[-2:]] = 1
    print(f"\nThreshold: {t:.2f}")
    for name, p in [("Baseline (2 commonest genres)", base), ("TF-IDF + logistic regression", pred)]:
        print(f"{name}: micro-F1 {f1_score(Y_te, p, average='micro'):.3f}, "
              f"macro-F1 {f1_score(Y_te, p, average='macro', zero_division=0):.3f}")
    print(classification_report(Y_te, pred, target_names=mlb.classes_, zero_division=0))
    joblib.dump({"model": model, "labels": mlb.classes_, "threshold": t}, OUT / "genre_model.joblib")

def cluster(df):
    vec = TfidfVectorizer(stop_words="english", min_df=3, max_df=0.5, sublinear_tf=True)
    X = vec.fit_transform(df.overview)
    svd = TruncatedSVD(n_components=100, random_state=42)
    Z = Normalizer().fit_transform(svd.fit_transform(X))
    scores = {}
    for k in (8, 12, 16, 20):
        labels = KMeans(k, n_init=5, random_state=42).fit_predict(Z)
        scores[k] = silhouette_score(Z, labels, sample_size=3000, random_state=42)
    k = max(scores, key=scores.get)
    print("\nSilhouette by k:", {a: round(float(b), 3) for a, b in scores.items()}, "-> using", k)
    km = KMeans(k, n_init=10, random_state=42).fit(Z)
    terms = vec.get_feature_names_out()
    centers = svd.inverse_transform(km.cluster_centers_)
    for i, c in enumerate(centers):
        members = df[km.labels_ == i]
        top = ", ".join(terms[c.argsort()[::-1][:8]])
        common = ", ".join(members.genres.explode().value_counts().index[:3])
        print(f"Cluster {i} ({len(members)}): {top} | genres: {common}")
    df.assign(cluster=km.labels_)[["title", "genre", "cluster"]].to_csv(OUT / "clusters.csv", index=False)
    xy = TruncatedSVD(2, random_state=1).fit_transform(Z)
    plt.figure(figsize=(9, 7))
    plt.scatter(*xy.T, c=km.labels_, s=3, cmap="tab20")
    plt.title("Film overviews coloured by cluster"); plt.savefig(OUT / "clusters.png", dpi=120); plt.close()

def similar(df, title, n=5):
    X = TfidfVectorizer(stop_words="english", sublinear_tf=True).fit_transform(
        df.overview + " " + df.genres.str.join(" "))
    hits = df.index[df.title.str.lower() == title.lower()]
    if hits.empty:
        return []
    sims = linear_kernel(X[hits[0]], X).ravel()
    return [df.title[i] for i in sims.argsort()[::-1] if i != hits[0]][:n]

if __name__ == "__main__":
    OUT.mkdir(exist_ok=True)
    films = load(sys.argv[1] if len(sys.argv) > 1 else "films.csv")
    eda(films); classify(films); cluster(films)
    print("\nSimilar to Star Wars:", similar(films, "Star Wars"))
