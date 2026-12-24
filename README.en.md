# vMAR.LSS.Expansion

[Español](README.md) · [English](README.en.md)

## Purpose

Evaluates candidates for semantic review.

## Flow

```mermaid
flowchart TD
  n0["Text"]
  n1["candidates"]
  n2["selection"]
  n0 --> n1 --> n2
```

## Dependencies

- [vMAR.LSS.ADTR.Textual](https://github.com/RubenMoreValencia/vMAR.LSS.ADTR.Textual)

Place LSS repositories in sibling directories with the names shown. Transitive dependencies are required. External revisions are pinned in the existing contracts and lock files. Record LSS commits after publication.

## Python

Requires Python 3.10+, CMake 3.21+ and a C23 compiler. The interface runs the C engine without additional Python packages. Run from the project root.

```bash
python3 python/vmar_lss_expansion.py build --adtr /absolute/path/to/vMAR.ADTR
python3 python/vmar_lss_expansion.py run -- "../vMAR.LSS.ES/resources/es" 'La evidencia confirma la mejora.' '¿Qué evidencia hay?'
```

```python
from vmar_lss_expansion import analyze
result = analyze('../vMAR.LSS.ES/resources/es', 'La evidencia confirma la mejora.', '¿Qué evidencia hay?')
```

From the project root, run examples with PYTHONPATH=python to enable imports.

## Validation and publication

See RELEASE_ID.json for historical status and docs/VALIDACION_PUBLICACION.md for current checks. Preserve contracts and R references. Publish this directory as the repository root. The owner manages commits and publication.


## H17 relational relevance candidate

Enable `LSS_H17_MODELS` and set `VMAR_PREFIX` to the installation prefix of the pinned vMAR, vMAR.Prototypes and vMAR.MLP providers. The new API compares a weighted rule, class prototypes and an MLP. Evidence, scope and conflict checks can force abstention. The included dataset is synthetic and serves as a functional test. See `docs/ALCANCE_H17.md` for the contract and limitations.


## H18 active learning and curation

The `curacion.h` API selects acquisition candidates under an estimated budget. Human reviews, actual costs and revisions are recorded in memory. Only accepted labels are exported for subsequent H17 training. See `docs/ALCANCE_H18.md`.
