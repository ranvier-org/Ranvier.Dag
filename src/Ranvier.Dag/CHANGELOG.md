---
last_commit_released: eb7944b446533825ad8f9357814be15a5956e1b9
include:
  - ../../Directory.Build.props
updaters:
  - xml:
      file: Ranvier.Dag.fsproj
      selector: /Project/PropertyGroup/Version
---

# Changelog

This changelog is generated from conventional commits by [EasyBuild.ShipIt](https://github.com/easybuild-org/EasyBuild.ShipIt).

## 0.2.0 - 2026-11-30

### ⚡ Performance Improvements

* *(dag)* Isolate throwing finalizers, optimize traverse and WaitNone cycle check, and bump Ranvier to 0.2.7 (#3) ([eb7944b](https://github.com/ranvier-org/Ranvier.Dag/commit/eb7944b446533825ad8f9357814be15a5956e1b9))

<strong><small>[View changes on Github](https://github.com/ranvier-org/Ranvier.Dag/compare/817df6b9a3dc169f05c30fe2b04935fb9874816e..eb7944b446533825ad8f9357814be15a5956e1b9)</small></strong>

## 0.1.0 - 2026-11-29

### 🚀 Features

* Initialise Ranvier.Dag ([817df6b](https://github.com/ranvier-org/Ranvier.Dag/commit/817df6b9a3dc169f05c30fe2b04935fb9874816e))
