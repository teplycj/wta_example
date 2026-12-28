"""Cut an OpenStreetMap extract to the WTA service area.

The result is in the repository, so you need this script only to update it:

    pip install osmium
    python data_prep/clip_streets.py washington.osm.pbf output.osm.pbf

The Washington file is from https://download.geofabrik.de/north-america/us/.
"""

import collections
import sys

import osmium

# Whatcom County, and south to Mount Vernon for route 80X.
WEST, SOUTH, EAST, NORTH = -123.15, 48.35, -121.50, 49.01
CLOSED = {"no", "private"}


def is_walkable(tags):
    if tags["highway"] in {"motorway", "motorway_link"}:
        return tags.get("foot") in {"yes", "designated"}
    if tags.get("foot"):
        return tags["foot"] not in CLOSED
    return tags.get("access") not in CLOSED


def read_streets(source):
    """Find the nodes of each street in the area, and if people can walk it."""
    streets = {}
    ways = (
        osmium.FileProcessor(source, osmium.osm.NODE | osmium.osm.WAY)
        .with_locations()
        .with_filter(osmium.filter.EntityFilter(osmium.osm.WAY))
        .with_filter(osmium.filter.KeyFilter("highway"))
    )
    for way in ways:
        inside = any(
            node.location.valid()
            and WEST <= node.lon <= EAST
            and SOUTH <= node.lat <= NORTH
            for node in way.nodes
        )
        if inside:
            nodes = [node.ref for node in way.nodes]
            streets[way.id] = (nodes, is_walkable(way.tags))
    return streets


def find_separate_paths(streets):
    """Find walkable streets that do not connect to the main network."""
    parent = {}

    def find_root(node):
        parent.setdefault(node, node)
        while parent[node] != node:
            parent[node] = parent[parent[node]]
            node = parent[node]
        return node

    walkable = {key: nodes for key, (nodes, walk) in streets.items() if walk}
    for nodes in walkable.values():
        for node in nodes[1:]:
            parent[find_root(node)] = find_root(nodes[0])
    root = {key: find_root(nodes[0]) for key, nodes in walkable.items()}
    main = collections.Counter(root.values()).most_common(1)[0][0]
    return {key for key, value in root.items() if value != main}


def main(source, output):
    streets = read_streets(source)
    # Without this, a home can join a path that leads nowhere.
    separate = find_separate_paths(streets)
    keep = streets.keys() - separate
    with osmium.BackReferenceWriter(output, source, overwrite=True) as writer:
        ways = osmium.FileProcessor(source, osmium.osm.WAY).with_filter(
            osmium.filter.IdFilter(keep)
        )
        for way in ways:
            writer.add_way(way)
    print(f"Kept {len(keep)} streets and paths; dropped {len(separate)}.")


if __name__ == "__main__":
    main(*sys.argv[1:3])
