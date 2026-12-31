"""Generate a new film title and overview from a seed film and a genre.

Quick baseline (CPU, seconds):
  python film_generator.py markov --movie "Star Wars" --genre Horror
Fine-tune GPT-2 (use a GPU, e.g. Google Colab; needs torch transformers):
  python film_generator.py train
  python film_generator.py generate --movie "Star Wars" --genre Horror
"""
import argparse, random
from collections import defaultdict
import numpy as np
from sklearn.feature_extraction.text import TfidfVectorizer
from sklearn.metrics.pairwise import linear_kernel
from films_analysis import load

def index(df):
    vec = TfidfVectorizer(stop_words="english", sublinear_tf=True)
    return vec, vec.fit_transform(df.title + " " + df.overview)

def find_seed(df, movie, overview=None):
    if overview:
        return overview
    hit = df[df.title.str.lower() == movie.lower()]
    if hit.empty:
        print(f"'{movie}' is not in the dataset; using the title only. "
              "Add --seed-overview for better results.")
        return ""
    return hit.overview.iloc[0]

def prompt(genres, seed_title, seed_overview):
    return (f"Genres: {', '.join(genres)}\nInspired by: {seed_title} - "
            f"{seed_overview[:300]}\nTitle:")

# ---------- Markov baseline ----------
def chain(texts, order):
    table, starts = defaultdict(list), []
    for text in texts:
        w = text.split()
        if len(w) < order:
            continue
        starts.append(tuple(w[:order]))
        for i in range(len(w) - order + 1):
            nxt = w[i + order] if i + order < len(w) else None
            table[tuple(w[i:i + order])].append(nxt)
    return table, starts

def walk(table, starts, limit):
    out = list(random.choice(starts))
    order = len(out)
    while len(out) < limit:
        nxt = random.choice(table[tuple(out[-order:])])
        if nxt is None:
            break
        out.append(nxt)
    return " ".join(out)

def markov(df, args):
    pool = df[df.genres.apply(lambda g: args.genre in g)].reset_index(drop=True)
    vec, X = index(pool)
    q = vec.transform([args.movie + " " + find_seed(df, args.movie, args.seed_overview)])
    near = linear_kernel(q, X).ravel().argsort()[::-1][:60]
    # Repeat the films closest to the seed so their vocabulary dominates more
    corpus = list(pool.overview) + list(pool.overview.iloc[near]) * 10
    overviews = chain(corpus, 2)
    titles = chain(list(pool.title) + list(pool.title.iloc[near]) * 10, 1)
    known = set(df.title.str.lower())
    for _ in range(args.n):
        for _ in range(200):
            title = walk(*titles, 8)
            if title.lower() not in known:
                break
        for _ in range(200):
            text = walk(*overviews, 80)
            if 25 <= len(text.split()) < 80 and text.endswith((".", "!", "?")):
                break
        print(f"\nTitle: {title}\nOverview: {text}")

# ---------- GPT-2 ----------
def examples(df):
    """Pair each film with its most similar same-genre film, used as the 'inspiration'."""
    _, X = index(df)
    out = []
    for i, row in df.iterrows():
        if not row.genres:
            continue
        sims = linear_kernel(X[i], X).ravel()
        for j in sims.argsort()[::-1][:100]:
            if df.title[j] != row.title and set(df.genres[j]) & set(row.genres):
                out.append(prompt(row.genres, df.title[j], df.overview[j])
                           + f" {row.title}\nOverview: {row.overview}")
                break
    return out

def train(df, args):
    import torch
    from torch.utils.data import DataLoader
    from transformers import AutoModelForCausalLM, AutoTokenizer
    torch.manual_seed(42)
    device = "cuda" if torch.cuda.is_available() else "cpu"
    tok = AutoTokenizer.from_pretrained(args.base)
    tok.pad_token = tok.eos_token
    model = AutoModelForCausalLM.from_pretrained(args.base).to(device)
    data = examples(df)
    random.Random(42).shuffle(data)
    if args.limit:
        data = data[:args.limit]
    cut = max(1, len(data) // 20)

    def collate(texts):
        enc = tok([t + tok.eos_token for t in texts], padding=True,
                  truncation=True, max_length=384, return_tensors="pt")
        labels = enc.input_ids.masked_fill(enc.attention_mask == 0, -100)
        return {**enc, "labels": labels}

    tr = DataLoader(data[cut:], batch_size=args.batch, shuffle=True, collate_fn=collate)
    va = DataLoader(data[:cut], batch_size=args.batch, collate_fn=collate)
    opt = torch.optim.AdamW(model.parameters(), lr=5e-5)
    best = float("inf")
    for epoch in range(args.epochs):
        model.train()
        for step, batch in enumerate(tr):
            loss = model(**{k: v.to(device) for k, v in batch.items()}).loss
            loss.backward()
            torch.nn.utils.clip_grad_norm_(model.parameters(), 1.0)
            opt.step(); opt.zero_grad()
            if step % 100 == 0:
                print(f"epoch {epoch + 1} step {step}/{len(tr)} loss {loss.item():.3f}")
        model.eval()
        with torch.no_grad():
            val = np.mean([model(**{k: v.to(device) for k, v in b.items()}).loss.item()
                           for b in va])
        print(f"epoch {epoch + 1} validation loss {val:.3f}")
        if val < best:
            best = val
            model.save_pretrained(args.model_dir); tok.save_pretrained(args.model_dir)

def generate(df, args):
    import torch
    from transformers import AutoModelForCausalLM, AutoTokenizer
    device = "cuda" if torch.cuda.is_available() else "cpu"
    tok = AutoTokenizer.from_pretrained(args.model_dir)
    model = AutoModelForCausalLM.from_pretrained(args.model_dir).to(device).eval()
    seed = find_seed(df, args.movie, args.seed_overview)
    enc = tok(prompt([args.genre], args.movie, seed), return_tensors="pt").to(device)
    out = model.generate(**enc, do_sample=True, top_p=0.92, temperature=0.9,
                         max_new_tokens=150, num_return_sequences=args.n,
                         no_repeat_ngram_size=3, pad_token_id=tok.eos_token_id)
    for seq in out:
        text = tok.decode(seq[enc.input_ids.shape[1]:], skip_special_tokens=True)
        title, _, overview = text.partition("\nOverview:")
        print(f"\nTitle: {title.strip()}\nOverview: {overview.strip()}")

if __name__ == "__main__":
    p = argparse.ArgumentParser()
    p.add_argument("command", choices=["markov", "train", "generate"])
    p.add_argument("--data", default="films.csv")
    p.add_argument("--movie"); p.add_argument("--genre"); p.add_argument("--seed-overview")
    p.add_argument("--n", type=int, default=3)
    p.add_argument("--base", default="distilgpt2")
    p.add_argument("--model-dir", default="film_gpt2")
    p.add_argument("--epochs", type=int, default=3)
    p.add_argument("--batch", type=int, default=16)
    p.add_argument("--limit", type=int, help="train on a subset, for a quick test")
    args = p.parse_args()
    films = load(args.data)
    if args.command != "train":
        genres = sorted(set(films.genres.explode().dropna()))
        match = [g for g in genres if g.lower() == (args.genre or "").lower()]
        if not args.movie or not match:
            p.error(f"--movie and --genre are required. Genres: {', '.join(genres)}")
        args.genre = match[0]
    {"markov": markov, "train": train, "generate": generate}[args.command](films, args)
