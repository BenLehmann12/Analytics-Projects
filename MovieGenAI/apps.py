"""Streamlit front end. Keep next to films_analysis.py, film_generator.py and films.csv.
Run: streamlit run app.py
"""
import io
import json
from argparse import Namespace
from contextlib import redirect_stdout
from pathlib import Path

import joblib
import pandas as pd
import streamlit as st

import film_generator as fg
from films_analysis import load, similar

st.set_page_config(page_title="Film lab", page_icon="🎬", layout="wide")

@st.cache_data
def get_films():
    return load("films.csv")

@st.cache_resource
def get_genre_model(path):
    return joblib.load(path)

if not Path("films.csv").exists():
    st.error("films.csv was not found. Put it in the same folder as app.py.")
    st.stop()

films = get_films()
genres = sorted(films.genres.explode().dropna().unique())
titles = sorted(films.title.unique())

st.title("Film lab")
@st.cache_resource
def get_bert(folder):
    from transformers import AutoModelForSequenceClassification, AutoTokenizer
    tok = AutoTokenizer.from_pretrained(folder)
    model = AutoModelForSequenceClassification.from_pretrained(folder).eval()
    meta = json.loads((Path(folder) / "genres.json").read_text())
    return tok, model, meta

def predict_genres(text):
    """Return (labels, scores, threshold, model name)."""
    if Path("film_bert/genres.json").exists():
        import torch
        tok, model, meta = get_bert("film_bert")
        enc = tok(text, truncation=True, max_length=128, return_tensors="pt")
        with torch.no_grad():
            probs = torch.sigmoid(model(**enc).logits)[0].numpy()
        return meta["labels"], probs, meta["threshold"], "DistilBERT"
    bundle = get_genre_model("results/genre_model.joblib")
    probs = bundle["model"].predict_proba([text])[0]
    return bundle["labels"], probs, bundle["threshold"], "logistic regression"

tab_gen, tab_genre, tab_sim, tab_data = st.tabs(
    ["Generate a film", "Predict genres", "Find similar films", "Explore the data"])

with tab_gen:
    movie = st.text_input("Movie to take inspiration from", "Star Wars")
    genre = st.selectbox("Genre of the new film", genres,
                         index=genres.index("Horror") if "Horror" in genres else 0)
    seed = st.text_area("Plot of that movie (only needed if it isn't in the dataset)")
    engines = ["Simple (Markov)"]
    if Path("film_gpt2/config.json").exists():
        engines.insert(0, "Fine-tuned GPT-2")
    else:
        st.caption("Train GPT-2 to add it as an option. No trained model was found in film_gpt2.")
    engine = st.radio("Model", engines, horizontal=True)
    n = st.slider("Number of films", 1, 5, 3)
    if st.button("Generate films", type="primary"):
        if not movie.strip():
            st.warning("Enter a movie title.")
        else:
            args = Namespace(movie=movie.strip(), genre=genre, n=n,
                             seed_overview=seed.strip() or None, model_dir="film_gpt2")
            run = fg.generate if engine == "Fine-tuned GPT-2" else fg.markov
            out = io.StringIO()
            with st.spinner("Writing..."), redirect_stdout(out):
                run(films, args)
            st.text_area("Results", out.getvalue().strip(), height=350)

with tab_genre:
    if not (Path("film_bert/genres.json").exists()
            or Path("results/genre_model.joblib").exists()):
        st.info("Add the film_bert folder, or run `python films_analysis.py films.csv`.")
    else:
        title = st.text_input("Title")
        overview = st.text_area("Overview", placeholder="Describe the plot in a few sentences")
        if st.button("Predict genres"):
            if not overview.strip():
                st.warning("Enter an overview.")
            else:
                labels, probs, threshold, used = predict_genres(f"{title}. {overview}")
                table = pd.DataFrame({"genre": labels, "score": probs})
                table = table.sort_values("score", ascending=False).head(6)
                chosen = table[table.score >= threshold].genre
                st.subheader(", ".join(chosen) or "No genre passed the threshold")
                st.caption(f"Model: {used}")
                st.bar_chart(table, x="genre", y="score", horizontal=True)

with tab_sim:
    pick = st.selectbox("Film", titles,
                        index=titles.index("Star Wars") if "Star Wars" in titles else 0)
    for name in similar(films, pick, 8):
        row = films[films.title == name].iloc[0]
        with st.expander(name):
            st.write(row.overview)
            st.caption(", ".join(row.genres))

with tab_data:
    st.metric("Films", f"{len(films):,}")
    st.bar_chart(films.genres.explode().value_counts(), horizontal=True)
    query = st.text_input("Search titles and overviews")
    shown = films
    if query:
        text = films.title + " " + films.overview
        shown = films[text.str.contains(query, case=False, regex=False)]
    st.dataframe(shown[["title", "genre", "overview"]], hide_index=True)
    if Path("results/clusters.csv").exists():
        clusters = pd.read_csv("results/clusters.csv")
        k = st.selectbox("Cluster", sorted(clusters.cluster.unique()))
        st.dataframe(clusters[clusters.cluster == k][["title", "genre"]], hide_index=True)
