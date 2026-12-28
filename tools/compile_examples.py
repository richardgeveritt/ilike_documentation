"""Writes the ilike code of the book to files, for compile_examples.R: python3 tools/compile_examples.py <folder>
A block with a model is a file. A block with an algorithm but no model is added to the chapter's last model."""
import re, os, sys, glob, shutil
here = os.path.dirname(os.path.dirname(os.path.abspath(__file__))); out = sys.argv[1]
shutil.rmtree(out, ignore_errors=True); rows = []
# What a snippet leaves to the text: (chapter, words that find it, lines to add). Imported files are copied to every folder.
Y5 = "data { y = [1.3, 0.2, 0.9, 1.7, 0.4] }"
GRID = "nn = [2, 3, 2, 3, 4, 3, 2, 3, 2]; nb = [[2, 4, 0, 0], [1, 3, 5, 0], [2, 6, 0, 0], [1, 5, 7, 0], [2, 4, 6, 8], [3, 5, 9, 0], [4, 8, 0, 0], [5, 7, 9, 0], [6, 8, 0, 0]]"
INNER = """data { y = [0.5, 1.0, 0.2, -0.3, 0.8] }
model {
  x ~ norm(0, 1)
  transition x = linear_gaussian(a, 0.5)
  factor obs = linear_gaussian(y, x, 1, 1)
  time = ssm(index = i, first_index = 0, last_index = 4, time = t, initial_time = 0, time_difference = dt, time_step = 1, predictions_per_update = 1)
}
"""
IMPORT = 'import "inner.ilike" as inner'
SERIES = "data { y = r::series() }\nr {\nseries = function() { set.seed(1); rnorm(800) }\n}"
SIM = "cpp {\nData simulate_y(RandomNumberGenerator &rng, const Parameters &parameters) { arma::colvec y(5); for (int i = 0; i < 5; ++i) y[i] = rnorm(rng, parameters[\"theta\"][0], 1.0); return Data(\"y\", y); }\nData summaries(const Data &data) { return Data(\"y\", arma::colvec(1, arma::fill::value(arma::mean(arma::vectorise(data[\"y\"]))))); }\n}"
with_text = [
    ("algorithms", "0.1 * theta[k]^3", "data { y = [1.3, 0.2, 0.9, 1.7, 0.4, 0.3, -0.5, 1.1] }"),
    ("algorithms", "norm(mu, s)", Y5), ("algorithms", "sequence = annealing(power, [0, 1], factors = [y])\n  estimator", None),
    ("distributions", "x ~ rw1(s, n)", "constants { int n = 5 }\n" + Y5), ("distributions", "y ~ whittle(ar_spectrum", SERIES),
    ("distributions", "cpp::ar1_spectrum(phi, s2, w)", "data { w = [0.5, 1.0, 1.5, 2.0]; S = [0.2, 0.1, 0.05, 0.03] }"),
    ("distributions", "cpp::summary_of(u, theta)", "cpp {\narma::mat summary_of(const arma::mat &u, const arma::mat &theta) { return arma::mat(1, 1, arma::fill::value(theta(0) + arma::accu(u)/5.0)); }\n}"),
    ("distributions", "norm(2 * x[i] - 1, 1)", "data { " + GRID + "; y = [1, 1, -1, 1, 1, 0.5, -0.5, 1, 1] }"),
    ("distributions", "ising(beta, nb, nn, gradient", "data { x = [1, 1, 0, 1, 1, 1, 0, 1, 1]; " + GRID + " }"),
    ("moves", "x ~ ising(beta, nb, nn)", "data { x = [1, 1, 0, 1, 1, 1, 0, 1, 1]; " + GRID + " }"),
    ("factors", "sbi(wasserstein_abc", "data { x = [0.1, 0.4, -0.2, 0.3, 0.5] }\ncpp {\nData simulate_x(RandomNumberGenerator &rng, const Parameters &parameters) { arma::colvec x(5); double last = 0.0; for (int i = 0; i < 5; ++i) { last = parameters[\"phi\"][0]*last + rnorm(rng, 0.0, 1.0); x[i] = last; } return Data(\"x\", x); }\n}"),
    ("factors", "cpp::inside", "data { x = [0.2, 0.5, 0.7] }\ncpp {\nbool inside(RandomNumberGenerator &rng, const Parameters &parameters, const Data &data) { for (int i = 0; i < 3; ++i) { double x = rnorm(rng, parameters[\"eta\"][0], 1.0); if ((x < 0.0) || (x > 1.0)) return false; } return true; }\ndouble zero(const Parameters &parameters, const Data &data) { return 0.0; }\n}"),
    ("factors", "bernoulli_factory(sbi(", Y5 + "\n" + SIM),
    ("integrated", "ybar ~ abc_uniform(u, epsilon)", "data { ybar = [0.9] }"), ("integrated", "factor latent = ssm(inner", IMPORT),
    ("moves", "factor f = pf(inner, particles = 100, path = x)", IMPORT), ("moves", "p ~ unif(0, 1)\n  factor latent", 'import "finite_state_inner.ilike" as inner'),
    ("smc-settings", "y[i] ~ norm(mu[group[i]], 1)", "data { y = [1,2,3,4,1,2,3,4,1,2,3,4,1,2,3,4,1,2,3,4]; group = [1,2,3,4,1,2,3,4,1,2,3,4,1,2,3,4,1,2,3,4] }"),
    ("tutorials", "theta[j] ~ norm(mu, tau)\n    y[j]", "constants { int J = 8 }\ndata { y = [28, 8, -3, 7, -1, 1, 18, 12]; s = [15, 10, 16, 11, 9, 11, 10, 18] }"),
    ("statements", "alpha[g[i]] + b * x[i]", "data { y = [1.2, 0.4, 2.2, 1.9, 3.1, 0.2]; x = [0.1, -0.5, 1.0, 0.7, 1.5, -1.0]; g = [1, 1, 2, 2, 3, 3] }"),
    ("statements", "times = ts[j, ]", "data { ts = [[1, 2, 3], [1, 2, 3], [1, 2, 3]]; y = [[1, 0.5, 0.2], [1, 0.5, 0.2], [1, 0.5, 0.2]]; dose = [4, 4, 4]; number = [3, 3, 3] }"),
    ("statements", "factor lik = cpp::log_likelihood", "cpp {\ndouble log_likelihood(const Parameters &parameters, const Data &data) { return dnorm(1.0, parameters[\"theta\"][0], 1.0); }\n}"),
    ("state-space", "local_whittle(data = y", SERIES),
]
def sections(b):
    parts, cur, depth = [], [], 0
    for l in b.split("\n"):
        cur.append(l); code = re.sub(r"//.*", "", l)
        depth += code.count("{") - code.count("}")
        if depth == 0 and code.strip(): parts.append("\n".join(cur)); cur = []
    return parts + ["\n".join(cur)]
for f in sorted(glob.glob(f"{here}/*.Rmd")):
    n = os.path.basename(f)[:-4]; os.makedirs(f"{out}/{n}"); inside = None; last = None; start = 0
    book = f"{here}/examples/language"
    shutil.copy(f"{book}/finite_state_inner.ilike", f"{out}/{n}"); open(f"{out}/{n}/inner.ilike", "w").write(INNER)
    for i, l in enumerate(open(f).read().split("\n"), 1):
        if l.startswith("```"):
            if inside is None: inside, head, start = [], l[3:].strip(), i; continue
            b = "\n".join(inside); inside = None
            if head: continue
            name = None; kind = None
            m = re.match(r"\s*// *([\w-]+\.ilike)", b)
            if re.search(r"^model \{", b, re.M): kind = "file"; text = b; last = b
            elif re.search(r"^algorithm \w+ \{", b, re.M) and last:
                kind = "added"; text = "\n".join(s for s in sections(last) if not re.match(r"\s*(//.*\n)*algorithm ", s)) + "\n" + b
            else: continue
            for chapter, words, more in with_text:
                if chapter == n and words in text and more and not (more.startswith(("data", "constants")) and re.search(r"^data \{", text, re.M)): text = more + "\n" + text; break
            name = f"{n}_{start}.ilike"; open(f"{out}/{n}/{name}", "w").write(text)
            if m: open(f"{out}/{n}/{m.group(1)}", "w").write(text)
            rows.append(f"{n}\t{start}\t{kind}\t{n}/{name}")
        elif inside is not None: inside.append(l)
open(f"{out}/index.tsv", "w").write("\n".join(rows) + "\n"); print(len(rows), "examples")
