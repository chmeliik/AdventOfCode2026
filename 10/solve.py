#!/usr/bin/env python
import functools
import heapq
import itertools
import operator
from collections import deque
from collections.abc import Callable, Iterable, Sequence
from typing import IO, Literal, NamedTuple, Self

type Ground = Literal["#", ".", "S"]
type Terrain = Sequence[Sequence[Ground]]
type Vec2 = tuple[int, int]


def maybe_move(terrain: Terrain, pos: Vec2, vec: Vec2) -> Vec2:
    x, y = pos
    dx, dy = vec
    if terrain[x + dx][y + dy] == "#":
        return x, y
    return (x + dx, y + dy)


class Region(NamedTuple):
    terrain: Terrain
    robots: list[Vec2]


def parse_input(f: IO[str]) -> list[Region]:
    def parse_region(lines: Iterable[str]) -> Region:
        terrain = []
        robots = []
        for x, line in enumerate(lines):
            row: list[Ground] = []
            for y, c in enumerate(line.rstrip()):
                if c == "@":
                    robots.append((x, y))
                    row.append(".")
                elif c in ("#", ".", "S"):
                    row.append(c)
                else:
                    raise ValueError(c)
            terrain.append(row)
        return Region(terrain, robots)

    regions = []
    for is_empty, group in itertools.groupby(f, lambda line: not line.strip()):
        if not is_empty:
            regions.append(parse_region(group))
    return regions


def bfs[T](
    get_neighbors: Callable[[T], Iterable[T]],
    is_done: Callable[[T], bool],
    start: T,
) -> list[T]:
    queue = deque([start])
    parents: dict[T, T | None] = {start: None}

    def follow_parents(parents: dict[T, T | None], pos: T) -> list[T]:
        path = []
        while (parent := parents[pos]) is not None:
            path.append(pos)
            pos = parent
        return path

    while queue:
        pos = queue.popleft()

        if is_done(pos):
            path = follow_parents(parents, pos)
            path.reverse()
            return path

        for neighbor in get_neighbors(pos):
            if neighbor not in parents:
                parents[neighbor] = pos
                queue.append(neighbor)

    raise RuntimeError("no path to target")


def a_star[T](
    get_neighbors: Callable[[T], Iterable[T]],
    is_done: Callable[[T], bool],
    heuristic: Callable[[T], int],
    start: T,
) -> int:
    distance = {start: 0}
    heap = [(heuristic(start), start)]

    while heap:
        _, pos = heapq.heappop(heap)
        if is_done(pos):
            return distance[pos]

        for neighbor in get_neighbors(pos):
            # Normally the 1 would be the distance from 'pos' to 'neighbor',
            # but for our use case that's always 1
            d = distance[pos] + 1
            if neighbor not in distance or d < distance[neighbor]:
                distance[neighbor] = d
                heapq.heappush(heap, (d + heuristic(neighbor), neighbor))

    raise RuntimeError("no path to target")


ALL_DIRECTIONS = [(1, 0), (-1, 0), (0, 1), (0, -1)]


def paths_to_shelter(region: Region) -> list[list[Vec2]]:
    def neighbors(robot_pos: Vec2) -> list[Vec2]:
        return [maybe_move(region.terrain, robot_pos, vec) for vec in ALL_DIRECTIONS]

    def is_done(robot_pos: Vec2) -> bool:
        x, y = robot_pos
        return region.terrain[x][y] == "S"

    return [bfs(neighbors, is_done, robot_pos) for robot_pos in region.robots]


def distance_in_broadcast_mode(region: Region) -> int:
    shortest_paths = {pos: path for pos, path in zip(region.robots, paths_to_shelter(region))}

    def move_and_record_shortest_path(pos: Vec2, vec: Vec2) -> Vec2:
        new_pos = maybe_move(region.terrain, pos, vec)
        if new_pos == pos:
            # Robot doesn't move
            return pos

        path = shortest_paths[pos]
        if path and new_pos == path[0]:
            # Robot moves along its intended path
            shortest_paths[new_pos] = path[1:]
        else:
            # Robot moves off its intended path and will have to move back first
            shortest_paths[new_pos] = [pos] + path

        return new_pos

    def neighbors(all_robots: tuple[Vec2, ...]) -> list[tuple[Vec2, ...]]:
        return [
            tuple(move_and_record_shortest_path(pos, vec) for pos in all_robots)
            for vec in ALL_DIRECTIONS
        ]

    def all_done(all_robots: tuple[Vec2, ...]) -> bool:
        return all(region.terrain[x][y] == "S" for (x, y) in all_robots)

    def heuristic(all_robots: tuple[Vec2, ...]) -> int:
        # The shortest combined path is at least as long as the longest individual path
        return max(len(shortest_paths[pos]) for pos in all_robots)

    dist = a_star(neighbors, all_done, heuristic, tuple(region.robots))
    return dist


def main() -> None:
    with open("input.txt") as f:
        regions = parse_input(f)

    product = functools.partial(functools.reduce, operator.mul)

    # part 1
    print(product(sum(len(path) for path in paths_to_shelter(region)) for region in regions))
    # part 2
    print(product(distance_in_broadcast_mode(region) for region in regions))


if __name__ == "__main__":
    main()
