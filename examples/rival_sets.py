"""Illustrate cumulative counts and disjoint bands on a fictional network."""
from heapq import heappop, heappush
from math import hypot, inf

POSITIONS = {
    'focal': (0.0, 0.0), 'across_river': (0.7, 0.0),
    'same_bank': (0.0, 0.8), 'one_way_access': (0.3, 2.3),
    'farther': (0.0, 3.2),
}
# Distances in km. The only edge from one_way_access points back to the focal site.
NETWORK = {
    'focal': [('same_bank', 0.8), ('bridge', 1.2)],
    'bridge': [('across_river', 1.2)],
    'same_bank': [('farther', 2.5)],
    'one_way_access': [('focal', 2.4)],
}
THRESHOLDS = (1.0, 2.5, 5.0, 10.0)


def shortest_distances(start, graph):
    """Shortest outbound road distances along the directed edges."""
    distance = {start: 0.0}
    frontier = [(0.0, start)]
    while frontier:
        length, node = heappop(frontier)
        if length > distance[node]:
            continue
        for neighbour, edge_km in graph.get(node, ()):
            candidate = length + edge_km
            if candidate < distance.get(neighbour, inf):
                distance[neighbour] = candidate
                heappush(frontier, (candidate, neighbour))
    return distance


def count_by_threshold(distances):
    """An observation on the upper edge belongs to the interval ending there."""
    cumulative = [sum(d <= cutoff for d in distances) for cutoff in THRESHOLDS]
    return [(cum, cum - previous) for cum, previous in zip(cumulative, [0] + cumulative)]


def main():
    rivals = [site for site in POSITIONS if site != 'focal']
    straight = [hypot(*POSITIONS[site]) for site in rivals]
    road_map = shortest_distances('focal', NETWORK)
    road = [road_map.get(site, inf) for site in rivals]
    straight_counts = count_by_threshold(straight)
    road_counts = count_by_threshold(road)
    assert straight_counts == [(2, 2), (3, 1), (4, 1), (4, 0)]
    assert road_counts == [(1, 1), (2, 1), (3, 1), (3, 0)]
    print('upper_km,straight_cumulative,straight_band,road_cumulative,road_band')
    for km, (sc, sb), (rc, rb) in zip(THRESHOLDS, straight_counts, road_counts):
        print(f'{km:g},{sc},{sb},{rc},{rb}')


if __name__ == '__main__':
    main()
