"""Audit proof-layer dependencies from Rocq's compiled .glob references.

This is an architectural build check, not a substitute for kernel checking.
It follows transitive dependencies, including otherwise-unused imports.
"""
from collections import deque


def module_dependencies(glob_text, own_module):
    dependencies = set()
    for line in glob_text.splitlines():
        fields = line.split()
        if len(fields) != 5 or not fields[0].startswith("R"):
            continue
        dependency = fields[1]
        if dependency != own_module and dependency.startswith(("WcetProof.", "WcetPolyhedra.", "MenhirLib.")):
            dependencies.add(dependency)
    return dependencies


def check_boundaries(graph, policy):
    if policy.get("version") != 1:
        raise ValueError("unsupported proof-layer policy")
    missing = {dependency for dependencies in graph.values() for dependency in dependencies} - set(graph)
    if missing:
        raise ValueError("unaudited proof dependency: " + ", ".join(sorted(missing)))
    results = []
    for boundary in policy["boundaries"]:
        roots = ["WcetProof." + name for name in boundary["roots"]]
        forbidden = tuple(name if name.startswith(("WcetPolyhedra.", "MenhirLib.")) else "WcetProof." + name
                          for name in boundary["forbidden_prefixes"])
        visited = set()
        queue = deque((root, [root]) for root in roots)
        while queue:
            node, path = queue.popleft()
            if node not in graph:
                raise ValueError("missing proof-layer root: " + node)
            if node.startswith(forbidden):
                raise ValueError(boundary["name"] + ": prohibited dependency " + " -> ".join(path))
            if node in visited:
                continue
            visited.add(node)
            queue.extend((dependency, path + [dependency]) for dependency in sorted(graph[node]))
        results.append({"boundary": boundary["name"], "roots": roots,
                        "transitive_modules": sorted(visited), "passed": True})
    return {"version": 1, "boundaries": results,
            "direct_dependencies": {name: sorted(dependencies) for name, dependencies in sorted(graph.items())}}
