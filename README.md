# UCLA Class Investigation

This project now does two things:

1. Normalizes all provided grade-export CSV files to one shared schema.
2. Builds a `bonsai_web` frontend that surfaces:
   - Classes with the highest fail rate.
   - Classes with the strongest left-skew.
   - Classes with the lowest average GPA.
   - Lookup flow for class -> professor -> term.

## 1) Normalize + prepare data

Run:

```bash
python3 scripts/normalize_and_prepare_data.py
```

Or with Make:

```bash
make data
```

Outputs:

- `data/normalized/Responsive Documents (... )_normalized.csv`
- `data/normalized/all_classes_normalized.csv`
- `frontend/app_data.json`

Normalized CSV schema:

`term_code,term_label,subject_code,subject_name,catalog_number,section_number,grade_code,grade_count,enrollment_total,instructor_name,instructor_role,course_title,internal_catalog_number,internal_section_number,source_file`

## 2) Build frontend (Bonsai)

Install OCaml dependencies (once):

```bash
opam install -y bonsai yojson ppx_blob
```

Compile frontend JS:

```bash
dune build frontend/main.bc.js
```

Or with Make (also refreshes normalized data first):

```bash
make build
```

Serve locally:

```bash
python3 -m http.server 8080
```

Or with Make:

```bash
make serve
```

Custom port:

```bash
make serve PORT=9000
```

Open:

- `http://localhost:8080/frontend/index.html`

`index.html` loads the compiled bundle directly from
`_build/default/frontend/main.bc.js`.

## Notes on metrics

- Fail rate bucket: `F`
- Left-skew score: `(low bucket - high bucket) / total_count`
  - Low bucket: `C+, C, C-, D+, D, D-, F, NP, N, NC, U`
  - High bucket: `A+, A, A-, B+, B, B-`
- Rankings currently require at least 25 counted grades per offering.
