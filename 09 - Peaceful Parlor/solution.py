from collections import deque
from typing import List, Dict, Tuple, Set, Optional
import sys

Matrix = List[List[str]]
Cell = Tuple[int, int]

DIRECTIONS: Dict[str, Tuple[int, int]] = {
    "up": (-1, 0),
    "down": (1, 0),
    "left": (0, -1),
    "right": (0, 1),
}

OPPOSITE: Dict[str, str] = {
    "up": "down",
    "down": "up",
    "left": "right",
    "right": "left"
}

TRACE_CONNECTIONS: Dict[str, set[str]] = {
    "|": {"up", "down"},
    "-": {"left", "right"},
    "F": {"down", "right"},
    "7": {"down", "left"},
    "L": {"up", "right"},
    "J": {"up", "left"},
}

BASE_PRINT_COST: dict[str, int] = {
    "|": 2,
    "-": 3,
    "F": 5,
    "7": 7,
    "L": 11,
    "J": 13,
}

REPLACEMENTS: Dict[str, str] = {
    "|": "│",
    "-": "─",
    "F": "┌",
    "7": "┐",
    "L": "└",
    "J": "┘",
}

SORT_FREQ = 10
PRINT_FREQ = 1000

class DSU:
    def __init__(self) -> None:
        self.parent: Dict[Cell, Cell] = dict()
        self.history: List[Tuple[Cell, Cell, Cell]] = []
    
    def find(self, item: Cell) -> Cell:
        if item not in self.parent:
            self.parent[item] = item
            return item
        while self.parent[item] != item:
            item = self.parent[item]
        return item
    
    def union(self, a: Cell, b: Cell, strict=True) -> None:
        root_a = self.find(a)
        root_b = self.find(b)
        if root_a == root_b:
            if strict:
                assert False, f"Invalid union of ({a}, {b}), shared root is {root_a}"
            return
        self.parent[root_a] = root_b
        self.history.append((a, b, root_a))
    
    def ununion(self, a: Cell, b: Cell):
        last_a, last_b, root = self.history.pop()
        assert last_a == a and last_b == b,\
            f"Invalid ununion of ({a}, {b}), expected ({last_a}, {last_b})"
        self.parent[root] = root

class Board:
    def __init__(self, matrix: Matrix) -> None:
        self.matrix = matrix
        self.rows, self.cols = len(matrix), len(matrix[0])
        self.empty = sum(row.count('.') for row in matrix)
        self.empty_cells = [(r, c) for r in range(self.rows) for c in range(self.cols) if matrix[r][c] == '.']
        self.dsu = DSU()
        self.iterations = 0

    def print(self) -> None:
        matrix = '\n'.join(''.join(row) for row in self.matrix)
        for ch, rep in REPLACEMENTS.items():
            matrix = matrix.replace(ch, rep)
        print(f"{matrix}")
        print(f"Cost: {self.getPrintCost()}")

    def getPrintCost(self) -> int:
        total = 0
        for row, cells in enumerate(self.matrix):
            for col, ch in enumerate(cells):
                if ch in BASE_PRINT_COST:
                    total += BASE_PRINT_COST[ch] * (1 + row + 1000 * col)
        return total

    def inBounds(self, row: int, col: int) -> bool:
        return 0 <= row < self.rows and 0 <= col < self.cols
    
    def connectsTo(self, cell: Cell, direction: str) -> bool:
        r, c = cell
        trace = self.matrix[r][c]
        return trace in TRACE_CONNECTIONS and direction in TRACE_CONNECTIONS[trace]

    def cellCandidates(self, cell: Cell) -> List[str]:
        row, col = cell
        connections: Set[str] = set()
        blocked: Set[str] = set()
        for direction, (dr, dc) in DIRECTIONS.items():
            nr, nc = row + dr, col + dc
            if not self.inBounds(nr, nc) or self.matrix[nr][nc] == '#':
                blocked.add(direction)
            elif self.matrix[nr][nc] == '.':
                continue
            elif self.connectsTo((nr, nc), OPPOSITE[direction]):
                connections.add(direction)
            else:
                blocked.add(direction)
        candidates: List[str] = []
        for trace in TRACE_CONNECTIONS.keys():
            dirs = TRACE_CONNECTIONS[trace]
            if connections <= dirs and not dirs.intersection(blocked):
                candidates.append(trace)
        return candidates
    
    def fillDeterministic(self) -> None:
        queue: deque[Cell] =\
            deque((r, c) for r in range(self.rows) for c in range(self.cols))
        while queue:
            row, col = cell = queue.popleft()
            if self.matrix[row][col] != '.':
                continue
            candidates = self.cellCandidates(cell)
            if len(candidates) != 1:
                continue
            self.matrix[row][col] = candidates[0]
            self.empty -= 1
            self.empty_cells.remove(cell)
            for dr, dc in DIRECTIONS.values():
                nr, nc = row + dr, col + dc
                if self.inBounds(nr, nc) and self.matrix[nr][nc] == ".":
                    queue.append((nr, nc))
    
    def initializeDSU(self) -> None:
        for row in range(self.rows):
            for col in range(self.cols):
                self.dsu.find((row, col))
        for row in range(self.rows):
            for col in range(self.cols):
                trace = self.matrix[row][col]
                if trace == '.' or trace == '#':
                    continue
                for direction in TRACE_CONNECTIONS[trace]:
                    dr, dc = DIRECTIONS[direction]
                    nr, nc = row + dr, col + dc
                    if self.inBounds(nr, nc) and self.connectsTo((nr, nc), OPPOSITE[direction]):
                        self.dsu.union((row, col), (nr, nc), strict=False)

    def findEmptyCell(self) -> Optional[Cell]:
        if self.iterations % SORT_FREQ == 0:
            self.empty_cells.sort(key=lambda cell: len(self.cellCandidates(cell)))
        if not self.empty_cells:
            return None
        return self.empty_cells[0]
    
    def neighbours(self, cell: Cell, trace: str) -> List[Cell]:
        row, col = cell
        dir1, dir2 = TRACE_CONNECTIONS[trace]
        neighbours = [
            (row + DIRECTIONS[dir1][0], col + DIRECTIONS[dir1][1]),
            (row + DIRECTIONS[dir2][0], col + DIRECTIONS[dir2][1])
        ]
        return list((r, c) for r, c in neighbours if self.inBounds(r, c))

    def fillWithDSU(self) -> bool:
        self.iterations += 1
        if self.iterations % PRINT_FREQ == 0:
            print(f"Iteration:{self.iterations} Empty:{self.empty}")
        if not (cell := self.findEmptyCell()):
            return True  # nothing left to fill
        if not (candidates := self.cellCandidates(cell)):
            return False  # invalid state
        row, col = cell
        for trace in candidates:
            nei1, nei2 = self.neighbours(cell, trace)
            if self.dsu.find(nei1) == self.dsu.find(nei2) and self.empty > 1:
                continue
            if self.empty == 1:
                self.matrix[row][col] = trace
                return True
            if self.matrix[nei1[0]][nei1[1]] != '.': self.dsu.union(cell, nei1)
            if self.matrix[nei2[0]][nei2[1]] != '.': self.dsu.union(cell, nei2)
            self.matrix[row][col] = trace
            self.empty -= 1
            self.empty_cells.remove(cell)
            if self.fillWithDSU():
                return True
            if self.matrix[nei2[0]][nei2[1]] != '.': self.dsu.ununion(cell, nei2)
            if self.matrix[nei1[0]][nei1[1]] != '.': self.dsu.ununion(cell, nei1)
            self.matrix[row][col] = '.'
            self.empty += 1
            self.empty_cells.insert(0, cell)
        return False

def read_matrix():
    matrix: Matrix = []
    for line in sys.stdin:
        line = line.rstrip("\r\n")
        if line:
            matrix.append(list(line))
    return matrix

def main():
    matrix = read_matrix()
    board = Board(matrix)
    board.print()

    board.fillDeterministic()
    board.print()

    sys.setrecursionlimit(max(sys.getrecursionlimit(), board.empty + 1000))
    board.initializeDSU()
    board.fillWithDSU()
    board.print()

if __name__ == "__main__":
    main()
