# Checking the Python tools

Run these commands from the repository root. Use the same Ruff release for
both checks so changes in formatting rules do not obscure changes to a
reference calculation.

```sh
uvx ruff@0.17.8 check tools python
uvx ruff@0.17.8 format --check tools python
```

The tools target Python 3.10 syntax. Some scripts need a newer interpreter
or extra libraries. Run the three [NMR reference calculations](nmr/README.md)
with one environment and compare their output before and after edits.

```sh
for script in tools/nmr/reference-{1d,fid,2d}.py; do
  uv run --no-project --python 3.13 --with nmrglue,numpy,scipy "$script" || exit 1
done
```

For changes to the interchange scripts, install the R package from the
checkout. Follow the [scalar](record-interchange/README.md),
[nD](nd-interchange/README.md) and [acquisition](acquisition-interchange/README.md)
instructions to check the exports, reverse controls and corrupt bundles.
Keep the frozen inputs and expected values unchanged when formatting code.
