from typing import List, Tuple, Set, Optional
import heapq
import sys

Region = List[List[str]]
Coord = Tuple[int, int]

def size(region: Region) -> Tuple[int, int]:
    return len(region), len(region[0])

def display(region: Region) -> None:
    for row in region:
        print(''.join(row))

def findPOIs(region: Region) -> Tuple[Tuple[Coord], Tuple[Coord]]:
    rows, cols = size(region)
    robots, shelters = [], []
    for row in range(rows):
        for col in range(cols):
            if region[row][col] == '@':
                robots.append((row, col))
            if region[row][col] == 'S':
                shelters.append((row, col))
    return tuple(robots), tuple(shelters)

def saveRobot(region: Region, robot: Coord, shelters: Tuple[Coord], seen: Optional[Set[Coord]] = None) -> int:
    if seen is None:
        seen = {robot}
    if robot in shelters:
        return 0
    rows, cols = size(region)
    row, col = robot
    best = rows * cols
    for dr, dc in (1,0), (0, 1), (-1,0), (0,-1):
        nr, nc = row + dr, col + dc
        if region[nr][nc] in "@.S" and (nr, nc) not in seen:
            seen.add((nr, nc))
            best = min(best, saveRobot(region, (nr, nc), shelters, seen))
    return best + 1

def solveRegion(region: Region) -> int:
    robots, shelters = findPOIs(region)
    total = 0
    for robot in robots:
        instr = saveRobot(region, robot, shelters)
        total += instr
    return total

def heuristic(region: Region, robots: Tuple[Coord], shelters: Tuple[Coord]) -> int:
    largest = 0
    for robot in robots:
        largest = max(largest, saveRobot(region, robot, shelters))
    return largest

def moveRobots(region: Region, robots: Tuple[Coord], direction: Tuple[int, int]) -> Tuple[Coord]:
    dr, dc = direction
    final = []
    for row, col in robots:
        nr, nc = row + dr, col + dc
        if region[nr][nc] in "@.S":
            final.append((nr, nc))
        else:
            final.append((row, col))
    return tuple(final)

PQItem = Tuple[int, int, Tuple[Coord]]

def solveRegionBroadcast(region: Region) -> int:
    robots, shelters = findPOIs(region)
    init: PQItem = (heuristic(region, robots, shelters), 0, robots)
    seen: Set[Tuple[Coord]] = {robots}
    pq: List[PQItem] = [init]
    while pq:
        _, gn, robots = heapq.heappop(pq)
        # print(f"{hn=} {gn=} {robots=}")
        if heuristic(region, robots, shelters) == 0:
            return gn
        for direction in (1,0), (0, 1), (-1,0), (0,-1):
            new_robots = moveRobots(region, robots, direction)
            new_item: PQItem = (heuristic(region, new_robots, shelters) + gn + 1, gn + 1, new_robots)
            if new_robots in seen:
                continue
            # print(f"    {direction=} {new_item=}")
            seen.add(new_robots)
            heapq.heappush(pq, new_item)
    return -1

def main():
    regions = []
    region = []
    for line in sys.stdin:
        line = line.rstrip("\r\n")
        if line:
            region.append(list(line))
        else:
            regions.append(region)
            region = []
    if region:
        regions.append(region)

    # Part 1
    total = 1
    for i, region in enumerate(regions):
        instr = solveRegion(region)
        print(f"Region {i}: {instr}")
        total *= instr
    print(f"Part 1: {total}")

    # Part 2
    total = 1
    for i, region in enumerate(regions):
        instr = solveRegionBroadcast(region)
        print(f"Region {i+1}: {instr}")
        total *= instr
    print(f"Part 2: {total}")

main()
