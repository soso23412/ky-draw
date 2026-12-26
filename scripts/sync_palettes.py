"""检查配色、图型目录和来源编号，将 palettes.json 的有序色值同步给基础 R。"""
from pathlib import Path
import csv, json, re, io

root = Path(__file__).resolve().parent.parent / "references"
data = json.loads((root / "palettes.json").read_text(encoding="utf-8-sig"))
refs = set(re.findall(r"^\| (\d{2}) \|", (root / "reference-index.md").read_text(encoding="utf-8"), re.M))
assert len(refs) == 52
ids = set()
buffer = io.StringIO(newline="")
writer = csv.writer(buffer, delimiter="\t")
writer.writerow("id name type source colors charts".split())
for row in data:
    key = row["id"]
    assert key not in ids and re.fullmatch(r"\d{2}[a-z]+", key), key
    assert int(key[:2]) == row["ref"], key
    ids.add(key)
    assert row["type"] in ("categorical", "continuous", "diverging", "accent")
    assert row["source"] in ("code", "pixel")
    assert row["colors"] and all(re.fullmatch(r"#[0-9A-Fa-f]{6}(?:[0-9A-Fa-f]{2})?", h) for h in row["colors"]), key
    assert set(row["roles"]) == set("point line fill background border highlight".split())
    assert key[:2] in refs, key
    if isinstance(row["alpha"], list):
        assert len(row["alpha"]) == len(row["colors"])
        for col, alpha in zip(row["colors"], row["alpha"]):
            if len(col) == 9:
                assert abs(int(col[-2:], 16) / 255 - alpha) < 1e-5
    fields = [key, row["name"], row["type"], row["source"], " ".join(row["colors"]), " ".join(row["charts"])]
    assert all(not any(c in h for c in '\t\r\n"') for h in fields)
    writer.writerow(fields)
assert set(range(1,53)).issubset({item["ref"] for item in data})
with (root/"chart-catalog.csv").open(encoding="utf-8-sig", newline="") as f:
    for row in csv.DictReader(f):
        for key in re.findall(r"\d{2}[a-z]+", row["palette_ids"]):
            assert key in ids, key
(root / "palette-index.tsv").write_bytes(buffer.getvalue().encode("utf-8"))
print(f"OK: {len(ids)} records, {sum(len(row['colors']) for row in data)} swatches")
