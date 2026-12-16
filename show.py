#!/usr/bin/env python3
import sys
import csv
import os
import math
import time
import subprocess
import platform

import numpy as np
import matplotlib.pyplot as plt

MAX_FILES = 5

# One (linestyle, marker) pair per file; all lines are black.
STYLES = [
    ("-",                 "."),
    ("--",                "s"),
    ("-.",                "^"),
    (":",                 "o"),
    ((0, (5, 1, 1, 1)),   "x"),
]

def read_first_column(path):
    """Return the sorted numeric values from the first column of a CSV file."""
    values = []
    with open(path, newline="") as f:
        for row in csv.reader(f):
            if not row:
                continue
            try:
                values.append(float(row[0]))
            except ValueError:
                pass  # skip header or non-numeric rows
    values.sort(reverse=True)
    return np.array(values)

def normal_cdf(x, mu, sigma):
    """CDF of N(mu, sigma^2), evaluated elementwise."""
    erf = np.vectorize(math.erf)
    return 0.5 * (1.0 + erf((x - mu) / (sigma * math.sqrt(2.0))))

def main():
    paths = sys.argv[1:]
    if not 1 <= len(paths) <= MAX_FILES:
        print(f"Usage: python plot_csv.py <file1.csv> [file2.csv ... up to {MAX_FILES}]")
        sys.exit(1)

    fig, ax = plt.subplots(figsize=(9, 5))

    for path, (linestyle, marker) in zip(paths, STYLES):
        try:
            values = read_first_column(path)
        except OSError as e:
            print(f"Cannot read {path}: {e}")
            sys.exit(1)

        if values.size == 0:
            print(f"No numeric values found in the first column of {path}.")
            sys.exit(1)

        n = values.size
        # Ranks as probabilities in (0, 1], then reversed so that:
        #   smallest value → prob 1.0, largest value → prob ~0
        probs_forward = np.arange(1, n + 1) / n
        probs = probs_forward

        # Empirical reverse-CDF: X = probability (1→0), Y = value
        ax.plot(
            probs, values,
            color="black", linestyle=linestyle, linewidth=1.8,
            marker=marker, markersize=4,
            label=os.path.basename(path),
        )

        # Gaussian-fit CDF (same style, 50% gray, no legend entry)
        mu = float(np.mean(values))
        sigma = float(np.std(values))
        if sigma > 0:
            # Build a smooth probability axis from ~1 down to ~0,
            # then invert the normal CDF (percent-point function) to get values.
            p_smooth = np.linspace(1e-3, 1.0 - 1e-3, n)
            # Invert normal CDF: value = mu + sigma * sqrt(2) * erfinv(2p - 1)
            erfinv = np.vectorize(lambda z: math.erf(z))  # placeholder below
            from scipy.special import erfinv as sp_erfinv  # noqa: PLC0415
            xs_fit = mu + sigma * math.sqrt(2.0) * sp_erfinv(2.0 * (1 - p_smooth) - 1.0)
            ax.plot(
                p_smooth, xs_fit,
                color="black", alpha=0.5, linestyle=linestyle, linewidth=1.8,
                label="_nolegend_",
            )
        else:
            print(f"Skipping Gaussian fit for {path}: zero variance.")

    ax.set_xlabel(r'$P(Y\geq y)$', fontsize=16)
    ax.set_ylabel("Delta Information\n(lower is better)", fontsize=16)
    ax.set_xlim(0.0, 1.0)
    ax.grid(True, linestyle="--", alpha=0.5)
    ax.legend()
    fig.tight_layout()

    # --- Save as SVG in current directory, named by UNIX timestamp ---
    svg_path = os.path.join(os.getcwd(), f"{int(time.time())}.svg")
    fig.savefig(svg_path, format="svg")
    print(f"Saved: {svg_path}")
    plt.show()

if __name__ == "__main__":
    main()
