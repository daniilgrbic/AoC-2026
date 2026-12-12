from typing import *

import collections
import heapq
import itertools
import re

Coordinate = Tuple[int, int]
Grid = List[List[str]]

def neighbours(cell: Coordinate) -> Generator[Coordinate]:
    r, c = cell
    for dr, dc in (-1, 0), (1, 0), (0, 1), (0, -1):
        nr, nc = r + dr, c + dc
        if 0 <= nr < n and 0 <= nc < n:
            yield (nr, nc)

def distance_between_points(
        grid: Grid,
        start: Coordinate,
        end: Coordinate) -> Optional[int]:
    visited = {start}
    distance = 1
    queue: List[Coordinate] = [start]
    while queue:
        front: List[Coordinate] = []
        distance += 1
        for point in queue:
            for neighbour in neighbours(point):
                if grid[neighbour[0]][neighbour[1]] == '#':
                    continue
                if neighbour == end:
                    return distance
                if neighbour not in visited:
                    visited.add(neighbour)
                    front.append(neighbour)
        queue = front
    return None

def precompute_distances(grid: Grid) -> Dict[str, Optional[int]]:
    north, west, east, south = (0, n//2), (n//2, 0), (n//2, n-1), (n-1, n//2)
    distances: Dict[str, Optional[int]] = {}
    distances['-'] = distance_between_points(grid, west, east)
    distances['|'] = distance_between_points(grid, north, south)
    distances['F'] = distance_between_points(grid, south, east)
    distances['J'] = distance_between_points(grid, north, west)
    distances['L'] = distance_between_points(grid, north, east)
    distances['7'] = distance_between_points(grid, west, south)
    return distances

def dijkstra(
        edges: DefaultDict[Dict[Coordinate, int]],
        start: Coordinate) -> DefaultDict[Coordinate, int]:
    distances = collections.defaultdict(lambda: float("inf"))
    distances[start] = 0
    pq = [(0, start)]
    while pq:
        current_dist, node = heapq.heappop(pq)
        if current_dist > distances[node]:
            continue
        for neighbor, weight in edges[node].items():
            distance = current_dist + weight
            if distance < distances[neighbor]:
                distances[neighbor] = distance
                heapq.heappush(pq, (distance, neighbor))
    return distances

def recursive_distances(
        grid: Grid,
        key_distances: Dict[str, Optional[int]]) -> Dict[str, Optional[int]]:
    edges = collections.defaultdict(lambda: dict())
    for i, j in itertools.product(range(n), range(n)):
        curr = grid[i][j]
        north, west, east, south = (i - 0.5, j), (i, j - 0.5), (i, j + 0.5), (i + 0.5, j)
        distances = key_distances[curr]
        if distances['-'] is not None:
            edges[west][east] = distances['-']
            edges[east][west] = distances['-']
        if distances['|'] is not None:
            edges[north][south] = distances['|']
            edges[south][north] = distances['|']
        if distances['F'] is not None:
            edges[south][east] = distances['F']
            edges[east][south] = distances['F']
        if distances['J'] is not None:
            edges[west][north] = distances['J']
            edges[north][west] = distances['J']
        if distances['7'] is not None:
            edges[west][south] = distances['7']
            edges[south][west] = distances['7']
        if distances['L'] is not None:
            edges[north][east] = distances['L']
            edges[east][north] = distances['L']

    north, west, east, south = (-0.5, n//2), (n//2, -0.5), (n//2, n - 0.5), (n - 0.5, n//2)

    north_to = dijkstra(edges, north)
    west_to = dijkstra(edges, west)
    south_to = dijkstra(edges, south)

    new_distances = {}
    new_distances['L'] = north_to[east]
    new_distances['J'] = north_to[west]
    new_distances['|'] = north_to[south]
    new_distances['-'] = west_to[east]
    new_distances['7'] = west_to[south]
    new_distances['F'] = south_to[east]

    return new_distances

def expand_recursive_distances(dists) -> Dict[str, Optional[int]]:
    new_dists: Dict[str, Optional[int]] = {}
    for key in recursive:
        new_dists[key] = recursive_distances(recursive[key], dists)
    return new_dists

def read_grid() -> Grid:
    grid: Grid = []
    for _ in range(n):
        grid.append(list(file.readline().strip()))
    return grid

if __name__ == "__main__":
    # path, n = "example.txt", 5
    path, n = "input.txt", 19

    mundane = {}
    recursive = {}

    with open(path) as file:
        while (line := file.readline()):
            key = re.search(r"Room \"(.*)\"", line).group(1)
            file.readline()
            recursive[key] = read_grid()
            file.readline()
            mundane[key] = read_grid()
            file.readline()
            file.readline()

    distances: Dict[str, Dict[str, Optional[int]]] = {}
    for key in mundane:
        distances[key] = precompute_distances(mundane[key])

    for i in range(9):
        distances = expand_recursive_distances(distances)
    print(distances['T']['-'] - 1)
