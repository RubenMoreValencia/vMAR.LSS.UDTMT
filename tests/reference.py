import csv, io, subprocess, sys
cli, es = sys.argv[1:]
for text in ["La evidencia confirma la mejora del proceso.", "La calma llega despues de la lluvia",
             "La memoria conserva el estado.", "zxqabc", "", "Niño ve sol. La lluvia provoca cambios."]:
    out = subprocess.check_output([cli, es, text, "Que cambia en el texto?"], text=True, encoding="utf-8")
    row = next(csv.DictReader(io.StringIO(out)))
    n = int(row["tokens"])
    for key in ("stocks", "flows", "evidence"):
        assert 0 <= int(row[key]) <= n, (text, row)
    assert len(row["stock_tokens"].split("|") if row["stock_tokens"] else []) == int(row["stocks"])
    assert len(row["flow_tokens"].split("|") if row["flow_tokens"] else []) == int(row["flows"])
    assert row["reading"] and row["response"]
print("LSS-H06 deterministic cases PASS: 6")
