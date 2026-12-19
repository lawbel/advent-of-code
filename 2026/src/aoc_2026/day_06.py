"""Day 6: Obscured Airfield"""

from __future__ import annotations

import pathlib
import rustworkx as rx
from dataclasses import dataclass
from typing import Self


def main() -> None:
    inputs = pathlib.Path("inputs/day_06.txt")
    text = inputs.read_text()
    print(part_1(text))


def part_1(text: str) -> int:
    trimmed = text.strip()
    graph, index = build_graph(trimmed)
    center = consume_yielding_center(graph, index)
    return center.value


def part_2(text: str) -> int:
    raise NotImplementedError


def consume_yielding_center(
    graph: Graph[Label],
    index: dict[Label, int],
) -> Label:
    while graph.num_nodes() > 1:
        outer_edge = graph.filter_nodes(lambda n: graph.degree(index[n]) <= 3)
        graph.remove_nodes_from(outer_edge)

    [middle] = graph.nodes()
    return middle


def build_graph(text: str) -> tuple[Graph[Label], dict[Label, int]]:
    connections = [Connections.parse(line) for line in text.splitlines()]
    return Connections.assemble(connections)


type Graph[T] = rx.PyGraph[T, None]


@dataclass
class Connections:
    from_: Label
    to: list[Label]

    @classmethod
    def parse(cls, text: str) -> Self:
        from_, tos = text.split("-")
        return cls(
            from_=Label(int(from_)),
            to=[Label(int(n)) for n in tos.split(",")],
        )

    @classmethod
    def assemble(
        cls,
        connections: list[Self],
    ) -> tuple[
        Graph[Label],
        dict[Label, int],
    ]:
        graph: Graph[Label] = rx.PyGraph(multigraph=False)
        index: dict[Label, int] = {}

        nodes: set[Label] = set()
        for conn in connections:
            nodes.add(conn.from_)
            for to in conn.to:
                nodes.add(to)

        for node in nodes:
            index[node] = graph.add_node(node)

        for conn in connections:
            for to in conn.to:
                graph.add_edge(index[conn.from_], index[to], None)

        return (graph, index)


@dataclass(frozen=True, slots=True)
class Label:
    value: int
