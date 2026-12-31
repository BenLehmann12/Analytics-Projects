

https://github.com/user-attachments/assets/d0cbfdee-564e-42d7-b704-459dbb0377e7

https://github.com/user-attachments/assets/f2afc617-dcce-479e-8996-f4c26b6bd9f3

# Film Project: NLP on film overviews

Explore a film dataset, predict genres from plot overviews, cluster films, find similar titles and generate new film ideas, with a Streamlit app on top.



## Features

- **Exploratory analysis** of genres and overview lengths
- **Multi-label genre classification** with TF-IDF and logistic regression
- **Model comparison** of machine learning models, neural networks and DistilBERT
- **Clustering** with TF-IDF, truncated SVD and k-means
- **Similar-film search** using cosine similarity
- **Title and overview generation** from a seed film and genre, using a Markov baseline or a fine-tuned DistilGPT-2
- **Streamlit app** for trying it all in the browser

## Dataset

`films.csv` has three columns:

| Column | Description |
|---|---|
| `title` | Film title |
| `overview` | Short plot summary |
| `genre` | List of genres stored as text, e.g. `['Drama', 'Comedy']` |

After removing missing and duplicate rows, 9,459 films remain. Place `films.csv` in the project root.

## Getting started

```bash
git clone https://github.com/<your-username>/<your-repo>.git
cd <your-repo>
pip install -r requirements.txt
python films_analysis.py films.csv   # trains the classifier and writes results/
streamlit run app.py
```

## Film generation

Markov baseline (CPU):

```bash
python film_generator.py markov --movie "Star Wars" --genre Horror
```

DistilGPT-2 (GPU recommended, such as a Colab T4):

```bash
pip install -r requirements-gpt2.txt
python film_generator.py train
python film_generator.py generate --movie "Star Wars" --genre Horror
```

The model is saved to `film_gpt2/`, and the app then offers it as an option.

## Results

Genre classification on a held-out 15% test set (from `film_models.ipynb`):

| Model | Micro-F1 | Macro-F1 |
|---|---|---|
| **DistilBERT** | **0.667** | **0.595** |
| Feed-forward network | 0.616 | 0.475 |
| Logistic regression | 0.615 | 0.544 |
| Linear SVM | 0.614 | 0.548 |
| Naive Bayes | 0.575 | 0.399 |
| Bidirectional LSTM | 0.568 | 0.370 |
| Convolutional network | 0.555 | 0.398 |

DistilBERT performs best on both measures. The next three are effectively tied on micro-F1, with logistic regression and the linear SVM ahead of the feed-forward network on macro-F1. The app uses logistic regression. Always predicting the two commonest genres scores 0.36 micro-F1.

### Run the notebook

Open `film_models.ipynb` in Google Colab, select a T4 GPU, upload `films.csv` and choose **Runtime > Run all**.

## Project structure

```
├── app.py               # Streamlit app
├── films_analysis.py    # Analysis, classification, clustering, similarity
├── film_generator.py    # Markov and GPT-2 generation
├── film_models.ipynb    # ML, neural network and DistilBERT comparison
├── requirements.txt
└── requirements-gpt2.txt
```

## Limitations

- Genres are imbalanced, so rare genres are less reliable.
- Clusters overlap heavily (silhouette about 0.05) and are exploratory.
- Markov output is often incoherent and can copy existing overviews.
- Generated text should be checked for copying from the training data.
- The GPT-2 model has not yet been evaluated.

## Roadmap

- Evaluate GPT-2 output for quality and originality
- Use the DistilBERT classifier in the Streamlit app
- Try sentence embeddings for clustering and similarity
