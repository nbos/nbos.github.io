import matplotlib.pyplot as plt
import numpy as np
from scipy.special import gammaln

# Parameters
n_values = [10, 25, 50, 100]
n_samples = 1000  # same number of samples for all n values

# Create plot
plt.figure(figsize=(8, 5))

# Grayscale: higher n = darker, lower n = lighter
grays = np.linspace(0.72, 0.2, len(n_values))

for i, n in enumerate(n_values):
    # Sample x/n uniformly in (0,1), same count regardless of n
    x_ratio = np.linspace(0, 1, n_samples)
    x = x_ratio * n  # continuous x values

    # log base 2 via gammaln (handles non-integer x via gamma function)
    log2_n      = np.log2(n)
    log2_nfact  = gammaln(n + 1)     / np.log(2)
    log2_xfact  = gammaln(x + 1)     / np.log(2)
    log2_nxfact = gammaln(n - x + 1) / np.log(2)

    y = (log2_n + log2_nfact - log2_xfact - log2_nxfact) / n

    color = str(grays[i])
    plt.plot(x_ratio, y, '-', color=color, linewidth=1.5, label=f'$n = {n}$')

# --- Theoretical n -> infinity line ---
p = np.linspace(0, 1, n_samples)
with np.errstate(divide='ignore', invalid='ignore'):
    H = -(np.where(p > 0, p * np.log2(p), 0) +
          np.where(p < 1, (1 - p) * np.log2(1 - p), 0))

plt.plot(p, H, '-', color='black', linewidth=1.8, label=r'$n \to \infty$')

# y = 1 reference line, no legend entry
plt.axhline(y=1, color='black', linewidth=0.8, linestyle='--')

# Y-axis: only tick at 1.0, labelled as 'n'
plt.gca().set_yticks([1.0])
plt.gca().set_yticklabels(['$n$'], fontsize=13)

# plt.gca().set_xticks(np.linspace(0, 1, 11))
tick_positions = np.linspace(0, 2, 11)
tick_labels = [f'${round(t, 1)}n$' for t in tick_positions]
tick_labels[0] = '$0$'
tick_labels[-6] = '$n$'

plt.gca().set_xticks(tick_positions)
plt.gca().set_xticklabels(tick_labels, fontsize=13)

plt.xlabel('Size of chosen subset', fontsize=20)
plt.ylabel('Length (bits)', fontsize=20)
plt.xlim(0, 1)
plt.ylim(0, None)
plt.tick_params(axis='x', labelsize=16)
plt.tick_params(axis='y', labelsize=20)

plt.legend(
    loc='lower center',
    ncol=1,
    fontsize=16,
    title='Permutation\ncode length for',
    title_fontsize=16,
    frameon=True
)
plt.tight_layout()
plt.savefig('size-factored.svg', bbox_inches='tight')
plt.show()
