from math import isqrt

import networkx as nx
import numpy as np
from numpy.typing import NDArray


def parse(path: str) -> nx.Graph:
    g = nx.Graph()
    with open(path) as p:
        for line in p:
            if line:
                u, vs = line.split("-")
                u = int(u)
                for v in vs.split(","):
                    g.add_edge(u, int(v))
    return g


def part1_via_closeness(g: nx.Graph) -> int:
    return max(nx.closeness_centrality(g).items(), key=lambda kv: kv[1])[0]


def part_1_and_2(g: nx.Graph) -> tuple[int, NDArray[np.int64]]:
    cs = {1: np.array([47, 30]), 2: np.array([29, 59]), 3: np.array([56, 35])}
    n = isqrt(len(g))
    assert n * n == len(g), "Not a square graph"
    grid = nx.grid_2d_graph(n, n)
    for f in nx.vf2pp_all_isomorphisms(g, grid):
        ds = {i: cs[i] - np.array(f[i]) for i in cs}
        if np.all(ds[1] == ds[2]) and np.all(ds[2] == ds[3]):
            f_inv = {v: k for k, v in f.items()}
            return f_inv[n // 2, n // 2], np.array(f[2026]) + ds[1]
    raise RuntimeError("Unable to find an isomorphism")


if __name__ == "__main__":
    g = parse("input.txt")
    print(part1_via_closeness(g))
    u, coords = part_1_and_2(g)
    print(u)
    print(",".join(str(c) for c in coords))
