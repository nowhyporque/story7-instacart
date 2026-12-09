"""
Build the compact dataset that the Story 7 Shiny app loads.

Reads the raw Instacart exports and writes a handful of small CSVs that the app
can load in under a second. Everything expensive (PCA, k-means, Ward linkage) is
computed once here so the app only composes views.

Outputs land in /home/claude/story7_app/data/
"""
import json
import os

import numpy as np
import pandas as pd
from scipy.cluster.hierarchy import fcluster, linkage
from sklearn.cluster import KMeans
from sklearn.decomposition import PCA
from sklearn.metrics import silhouette_score

UP = "/mnt/user-data/uploads"
OUT = "/home/claude/story7_app/data"
os.makedirs(OUT, exist_ok=True)

SEED = 608
N_APP = 8000          # customers shown in the app
N_PCS = 10            # components fed to the clustering
KS = list(range(2, 9))  # cluster counts the app offers

rng = np.random.default_rng(SEED)

# ----------------------------------------------------------------- load
print("loading user_features ...", flush=True)
uf = pd.read_csv(f"{UP}/user_features.csv")
aisle_cols = list(uf.columns[1:135])          # 134 aisles; day-of-week cols dropped
assert len(aisle_cols) == 134, len(aisle_cols)

user_id = uf["user_id"].to_numpy()
counts = uf[aisle_cols].to_numpy(dtype=np.float64)
basket = counts.sum(axis=1)
print(f"  {len(user_id):,} customers, basket mean {basket.mean():.1f}", flush=True)

print("loading orders ...", flush=True)
orders = pd.read_csv(f"{UP}/orders.csv", usecols=["user_id", "order_id"])
n_orders = orders.groupby("user_id").size().reindex(user_id).to_numpy()

# aisle -> department, via the product table
prod = pd.read_csv(f"{UP}/386f68c5-products.csv")
ais = pd.read_csv(f"{UP}/c2ef416e-aisles.csv")
dep = pd.read_csv(f"{UP}/ebf70121-departments.csv")
a2d = (prod.groupby("aisle_id")["department_id"].agg(lambda s: s.mode().iloc[0])
       .reset_index().merge(ais, on="aisle_id").merge(dep, on="department_id"))
aisle_to_dep = dict(zip(a2d["aisle"], a2d["department"]))
missing = [a for a in aisle_cols if a not in aisle_to_dep]
print(f"  aisles without a department: {missing}", flush=True)

# ------------------------------------------------- two ways to measure a basket
def zscore(m):
    mu = m.mean(axis=0)
    sd = m.std(axis=0, ddof=1)
    sd[sd == 0] = 1.0
    return (m - mu) / sd

shares = counts / basket[:, None]
Z = {"share": zscore(shares), "count": zscore(counts)}

scores, pcs_var = {}, {}
for key, mat in Z.items():
    p = PCA(n_components=N_PCS, random_state=SEED)
    s = p.fit_transform(mat)
    # orient PC1 so that it points the same way every run
    flip = np.sign(np.corrcoef(s[:, 0], basket)[0, 1]) or 1.0
    s[:, 0] *= flip
    scores[key] = s
    pcs_var[key] = p.explained_variance_ratio_
    r = np.corrcoef(s[:, 0], basket)[0, 1]
    print(f"  [{key}] PC1 vs basket size r = {r:+.3f}; "
          f"PC1-2 explain {p.explained_variance_ratio_[:2].sum()*100:.1f}%", flush=True)

# ------------------------------------------------------------ k-means, full data
kmeans_full = {}
for key in Z:
    for k in KS:
        km = KMeans(n_clusters=k, n_init=25, random_state=SEED, max_iter=300)
        kmeans_full[(key, k)] = km.fit_predict(scores[key])
        print(f"  kmeans {key} k={k} done", flush=True)

# --------------------------------------------------------------- the app sample
samp = np.sort(rng.choice(len(user_id), size=N_APP, replace=False))
print(f"sample of {len(samp):,} customers", flush=True)

# -------------------------------------------------- hierarchical, on the sample
ward = {}
for key in Z:
    print(f"  ward linkage [{key}] ...", flush=True)
    link = linkage(scores[key][samp], method="ward")
    for k in KS:
        ward[(key, k)] = fcluster(link, t=k, criterion="maxclust") - 1

# ------------------------------------------------------------------ cluster names
SHORT = {
    "fresh vegetables": "Fresh vegetables", "fresh fruits": "Fresh fruit",
    "packaged vegetables fruits": "Packaged produce", "yogurt": "Yogurt",
    "packaged cheese": "Cheese", "milk": "Milk", "water seltzer sparkling water": "Water & seltzer",
    "chips pretzels": "Chips & pretzels", "soft drinks": "Soda", "ice cream ice": "Ice cream",
    "frozen meals": "Frozen meals", "candy chocolate": "Candy", "cookies cakes": "Cookies & cakes",
    "bread": "Bread", "refrigerated": "Refrigerated drinks", "energy granola bars": "Granola bars",
    "cleaning products": "Cleaning supplies", "paper goods": "Paper goods",
    "vitamins supplements": "Vitamins", "baby food formula": "Baby food",
    "red wines": "Red wine", "white wines": "White wine", "beers coolers": "Beer",
    "specialty wines champagnes": "Champagne", "spirits": "Spirits",
    "eggs": "Eggs", "soy lactosefree": "Soy & lactose free", "crackers": "Crackers",
    "juice nectars": "Juice", "tea": "Tea", "coffee": "Coffee", "baking ingredients": "Baking",
    "spices seasonings": "Spices", "canned meals beans": "Canned beans",
    "soup broth bouillon": "Soup", "pasta sauce": "Pasta sauce", "dry pasta": "Dry pasta",
    "fresh herbs": "Fresh herbs", "lunch meat": "Lunch meat", "hot dogs bacon sausage": "Bacon & sausage",
    "frozen produce": "Frozen produce", "fresh dips tapenades": "Dips",
    "oral hygiene": "Oral care", "hair care": "Hair care", "soap": "Soap",
    "food storage": "Food storage", "trash bags liners": "Trash bags",
    "diapers wipes": "Diapers & wipes", "air fresheners candles": "Candles",
    "body lotions soap": "Personal care", "instant foods": "Instant meals",
    "frozen breakfast": "Frozen breakfast", "trail mix snack mix": "Trail mix",
    "frozen pizza": "Frozen pizza", "cereal": "Cereal", "granola": "Granola",
    "salad dressing toppings": "Salad dressing", "condiments": "Condiments",
    "fresh pasta": "Fresh pasta", "prepared soups salads": "Prepared salads",
    "prepared meals": "Prepared meals", "packaged poultry": "Poultry",
    "packaged meat": "Packaged meat", "seafood counter": "Seafood",
    "frozen vegan vegetarian": "Frozen vegetarian", "tofu meat alternatives": "Tofu",
    "nuts seeds dried fruit": "Nuts & dried fruit", "honeys syrups nectars": "Syrups",
    "doughs gelatins bake mixes": "Baking mixes", "buns rolls": "Buns & rolls",
    "breakfast bakery": "Breakfast bakery", "cream": "Cream",
    "butter": "Butter", "frozen dessert": "Frozen dessert",
    "digestion": "Digestion aids", "first aid": "First aid",
    "feminine care": "Feminine care", "deodorants": "Deodorant",
    "dish detergents": "Dish soap", "laundry": "Laundry",
    "kitchen supplies": "Kitchen supplies", "cat food care": "Cat supplies",
    "dog food care": "Dog supplies", "baby bath body care": "Baby care",
    "more household": "Household goods", "missing": "Unclassified",
}
def pretty(a):
    return SHORT.get(a, a[:1].upper() + a[1:])

SIZE_TIERS = {
    2: ["Lighter half", "Heavier half"],
    3: ["Light", "Middling", "Heavy"],
    4: ["Very light", "Light", "Heavy", "Very heavy"],
    5: ["Very light", "Light", "Middling", "Heavy", "Very heavy"],
    6: ["Very light", "Light", "Middling", "Busy", "Heavy", "Very heavy"],
    7: ["Very light", "Light", "Lighter mid", "Middling", "Busy", "Heavy", "Very heavy"],
    8: ["Very light", "Light", "Lighter mid", "Middling", "Busy", "Heavy",
        "Very heavy", "Heaviest"],
}

def label_clusters(labels, zmat, measure, sizes):
    """Name each cluster.

    On basket shares the clusters are about taste, so each is named after the
    aisle it over-indexes on most. On raw counts the clusters are almost purely
    basket-size tiers, and an aisle name there would imply a pattern that is not
    present, so they are named by size order instead.
    """
    uniq = sorted(int(c) for c in np.unique(labels))
    if measure == "count":
        order = sorted(uniq, key=lambda c: sizes[labels == c].mean())
        tiers = SIZE_TIERS[len(uniq)]
        return {c: tiers[i] for i, c in enumerate(order)}

    out, used, rank, peak = {}, set(), {}, {}
    for c in uniq:
        m = zmat[labels == c].mean(axis=0)
        rank[c], peak[c] = np.argsort(-m), m.max()
    for c in sorted(uniq, key=lambda c: -peak[c]):
        for idx in rank[c]:
            nm = pretty(aisle_cols[idx])
            if nm not in used:
                out[c], _ = nm, used.add(nm)
                break
        else:
            out[c] = f"Group {c + 1}"
    return out

# ------------------------------------------------------- assemble per-customer rows
rows = pd.DataFrame({
    "user_id": user_id[samp],
    "n_orders": n_orders[samp],
    "items": basket[samp].astype(int),
})
rows["items_per_order"] = (rows["items"] / rows["n_orders"]).round(2)

for key in Z:
    for j in range(4):
        rows[f"{key}_pc{j+1}"] = scores[key][samp, j].round(3)

names_out = []
for key in Z:
    for k in KS:
        kf = kmeans_full[(key, k)][samp]
        wd = ward[(key, k)]
        rows[f"km_{key}_{k}"] = kf
        rows[f"hc_{key}_{k}"] = wd
        for meth, lab in (("km", kf), ("hc", wd)):
            nm = label_clusters(lab, Z[key][samp], key, basket[samp])
            share_src = kmeans_full[(key, k)] if meth == "km" else wd
            for c, name in nm.items():
                names_out.append({
                    "method": meth, "measure": key, "k": k, "cluster": c, "label": name,
                    "pct": round(100 * np.mean(share_src == c), 2),
                })

# top aisle / department for the drill-down table
top_idx = counts[samp].argmax(axis=1)
rows["top_aisle"] = [pretty(aisle_cols[i]) for i in top_idx]
rows["top_dept"] = [aisle_to_dep.get(aisle_cols[i], "other") for i in top_idx]

rows.to_csv(f"{OUT}/customers.csv", index=False)
pd.DataFrame(names_out).to_csv(f"{OUT}/cluster_labels.csv", index=False)
print(f"wrote customers.csv  {len(rows):,} rows x {rows.shape[1]} cols", flush=True)

# ------------------------------------------- aisle shares for the profile chart
# keep aisles that either carry real volume or separate a cluster strongly
vol_rank = np.argsort(-counts.sum(axis=0))[:25]
sep = np.zeros(len(aisle_cols))
for key in Z:
    for k in (4, 6, 8):
        lab = kmeans_full[(key, k)]
        for c in np.unique(lab):
            sep = np.maximum(sep, np.abs(Z[key][lab == c].mean(axis=0)))
sep_rank = np.argsort(-sep)[:30]
keep = sorted(set(vol_rank.tolist()) | set(sep_rank.tolist()))
print(f"keeping {len(keep)} aisles for the profile chart", flush=True)

prof = pd.DataFrame(np.round(shares[samp][:, keep] * 100, 4),
                    columns=[pretty(aisle_cols[i]) for i in keep])
prof.insert(0, "user_id", user_id[samp])
prof.to_csv(f"{OUT}/aisle_shares.csv", index=False)

pd.DataFrame({
    "aisle": [pretty(aisle_cols[i]) for i in keep],
    "department": [aisle_to_dep.get(aisle_cols[i], "other") for i in keep],
    "overall_pct": np.round(100 * shares[:, keep].mean(axis=0), 4),
}).to_csv(f"{OUT}/aisle_meta.csv", index=False)

# ---------------------------------------------------------------- diagnostics
diag = []
sub = rng.choice(len(user_id), size=5000, replace=False)
for key in Z:
    for k in KS:
        km = KMeans(n_clusters=k, n_init=25, random_state=SEED).fit(scores[key])
        sil = silhouette_score(scores[key][sub], km.predict(scores[key][sub]))
        diag.append({"measure": key, "k": k,
                     "within_ss": round(km.inertia_ / 1e6, 2),
                     "silhouette": round(float(sil), 4)})
        print(f"  diag {key} k={k} sil={sil:.3f}", flush=True)

# a reference: five genuinely separate blobs, scored the same way
ref_c = rng.normal(0, 6, size=(5, N_PCS))
ref = np.repeat(ref_c, 1000, axis=0) + rng.normal(0, 1, size=(5000, N_PCS))
ref_lab = KMeans(n_clusters=5, n_init=25, random_state=SEED).fit_predict(ref)
ref_sil = float(silhouette_score(ref, ref_lab))
pd.DataFrame(diag).to_csv(f"{OUT}/diagnostics.csv", index=False)

# ------------------------------------------------------- full-data headline facts
full = pd.DataFrame({"n_orders": n_orders, "items": basket})
full["ipo"] = full["items"] / full["n_orders"]
full["decile"] = pd.qcut(full["n_orders"].rank(method="first"), 10, labels=False) + 1
dec = full.groupby("decile").agg(depth=("ipo", "mean"), total=("items", "mean"),
                                 orders=("n_orders", "mean")).round(3).reset_index()
dec.to_csv(f"{OUT}/frequency_deciles.csv", index=False)

srt = np.sort(basket)[::-1]
top_fifth = 100 * srt[:len(srt) // 5].sum() / srt.sum()
facts = {
    "n_customers": int(len(user_id)),
    "n_orders_total": int(orders.shape[0]),
    "n_sample": int(N_APP),
    "n_aisles": len(aisle_cols),
    "top_fifth_share": round(float(top_fifth), 1),
    "corr_orders_ipo": round(float(np.corrcoef(n_orders, full["ipo"])[0, 1]), 3),
    "corr_pc1_basket_share": round(float(np.corrcoef(scores["share"][:, 0], basket)[0, 1]), 3),
    "corr_pc1_basket_count": round(float(np.corrcoef(scores["count"][:, 0], basket)[0, 1]), 3),
    "ref_silhouette": round(ref_sil, 3),
    "depth_light": round(float(dec["depth"].iloc[0]), 2),
    "depth_heavy": round(float(dec["depth"].iloc[-1]), 2),
    "total_ratio": round(float(dec["total"].iloc[-1] / dec["total"].iloc[0]), 1),
    "var_share_pc12": round(float(pcs_var["share"][:2].sum() * 100), 1),
    "var_count_pc12": round(float(pcs_var["count"][:2].sum() * 100), 1),
}
with open(f"{OUT}/facts.json", "w") as f:
    json.dump(facts, f, indent=2)
# also as a flat csv so the app needs no json parser
pd.DataFrame({"key": list(facts), "value": list(facts.values())}).to_csv(
    f"{OUT}/facts.csv", index=False)
print(json.dumps(facts, indent=2), flush=True)
print("DONE", flush=True)
