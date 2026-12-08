# MCARPTIF Solution Checker

This repository provides the **solution checker, newly generated instances, and obtained solutions** accompanying the **upcoming Riveros et al. paper** (not yet published). It does **not** include the BnPnC algorithm developed in the paper.

**[Open the online checker](https://juanseripe-mcarptif-checker.share.connect.posit.cloud/)** · **[Browse the instances](library/instances)** · **[Browse the solutions](library/solutions)**

This Shiny application checks whether a solution is feasible for the Mixed Capacitated Arc Routing Problem under Time Restrictions with Intermediate Facilities (MCARPTIF). It displays the network, reconstructs vehicle routes, and distinguishes service from deadheading. You can explore an instance without a solution, inspect a saved solution, or upload your own files.

## Explore a solution

1. Open the [online checker](https://juanseripe-mcarptif-checker.share.connect.posit.cloud/).
2. Choose a benchmark set. Its first instance is selected automatically, and its saved solution is checked.
3. Select a route to highlight its service and deadheading traversals alongside its reconstructed sequence.

For a small worked example, choose **Illustrative example**. This is a made-up instance for demonstration, not a published benchmark. Its saved solution has cost **537** and uses **2 routes**.

![Instance graph, feasibility result, solution cost, and route checks](docs/images/checker-overview.jpg)

Green solid lines indicate service; orange dashed lines indicate deadheading. In the route text, `-` means deadheading, `=` means service, and `|14|` means a visit to intermediate facility 14.

![A selected route with service and deadheading highlighted](docs/images/route-highlight.jpg)

*Screenshots show the runnable public repository version using the illustrative example.*

## Instances and saved solutions

| Set | Instances included here | Saved solutions |
| --- | ---: | ---: |
| `gdb_IF` | Obtain from the original source below | [23](library/solutions/gdb_IF) |
| `bccm_IF` | Obtain from the original source below | [34](library/solutions/bccm_IF) |
| `mval_IF_minL` | [34 modified instances](library/instances/mval_IF_minL) | [34](library/solutions/mval_IF_minL) |
| Illustrative example (`Toy`) | [1 made-up instance](library/instances/Toy) | [1](library/solutions/Toy) |

The original benchmarks are available from [Willemse and Joubert’s benchmark dataset](https://data.mendeley.com/datasets/9x4vd92rcj/3), DOI **10.17632/9x4vd92rcj.3**. Their `gdb_IF` and `bccm_IF` instance files are not redistributed here. Download the corresponding instance from that source and upload it together with a solution from this repository. The hosted application also provides these benchmark sets directly.

**`mval_IF_minL`** is derived from the published `mval_IF_3L` set for the upcoming Riveros et al. paper. Starting from one third of the published route-duration limit, the limit is increased only where needed so that every required arc and both orientations of each required edge can individually be served on a feasible depot–service–IF–depot route. The road costs, demands, and capacities are retained; depot and IF locations are represented by separate nodes as described below. These are modified benchmark instances, not independently created original data. The original dataset is distributed under **CC BY 4.0**; please retain its attribution when reusing these derivatives.

For each of the 91 paper instances, the repository retains the lower-cost saved solution from the main `ng` and `kC` runs; ties within `1e-6` prefer `ng`. The illustrative solution was generated separately using the default `kC` configuration. These files are feasible incumbents, not a claim that every solution is optimal. The [index](library/index.json) records the selected method, objective, and file hashes.

## Upload your own files

Start with the annotated [instance example](example_inputs/Toy_Instance_Format.txt) and [matching solution example](example_inputs/Toy_Solution_Format.json). Both can be uploaded directly. The solution example uses the existing BnP JSON format with `serviced` and `deadhead` lists; its optional `_comments` section explains the fields and ordering. The checker also accepts the legacy `x`/`y` JSON format.

For an existing instance, choose **Upload a solution**. For a new instance, choose **Upload a custom instance**, then upload its solution. A graph can be inspected before supplying a solution.

### Depot and IF transformation

The checker accepts original public instance files and already transformed files. Where necessary, it adds a separate depot or IF node connected to its original road location by a nonrequired, zero-cost, bidirectional link. Passing through a road location therefore does not count as visiting a facility. Already detached facilities are left unchanged.

A solution must use the new depot and IF numbers shown by the checker after transformation; original road-node numbers stay unchanged. The transformed instance can be downloaded when a transformation is applied.

### Validation rules

The checker verifies exactly-once service, traversal direction and connectivity, depot-to-depot routes, vehicle capacity between IF visits, route-duration limits, empty return after the final IF visit, and any explicitly supplied fleet bound. It recomputes costs and compares them with reported costs when provided. `DUMPING_COST` is added once per IF entry to both cost and duration.

Bundled instance copies omit `VEHICLES` and have no fleet-size constraint. Uploaded files with an explicit `VEHICLES` value retain that bound; a missing field or `VEHICLES : UNBOUNDED` means no fleet bound. This distinction matters when comparing an original public file with the unrestricted-fleet setting used in the paper.

BnP exports do not record the complete traversal order. The checker reconstructs a compatible walk using all supplied traversals and the service order. Graphs with parallel links can be displayed, but endpoint-only solutions cannot identify which parallel link was used and return **Not verified**. A reconstruction limit can also return **Not verified**; this does not establish infeasibility. The checker verifies feasibility, not optimality.

## Run locally

Install R, then run the following from the repository root:

```r
install.packages(c("shiny", "shinydashboard", "plotly", "igraph", "jsonlite", "DT"))
shiny::runApp(".")
```

No optimization solver or BnP installation is required. The local library contains only `mval_IF_minL` and the illustrative example. The other 57 solution files remain available under `library/solutions` for use with externally obtained instances.

For validation without the interface:

```r
source("sol_checker.R")
result <- evaluate_solution(
  "example_inputs/Toy_Solution_Format.json",
  instancePath = "example_inputs/Toy_Instance_Format.txt"
)
result$status
result$finalCost
```

Run the included checks from the repository root:

```sh
Rscript tests/test_checker.R
Rscript tests/test_public_bundle.R
```

## Repository contents

- `sol_checker.R`, `instance_transform.R`: parsing, transformation, and validation.
- `graph_routes.R`: route visualization helpers.
- `ui.R`, `server.R`, `benchmark_library.R`: Shiny interface and local library loading.
- `library/`: modified/example instances, all saved solutions, and their index.
- `example_inputs/`: annotated upload-format examples.
- `tests/`: validation and public-bundle checks.
- `docs/images/`: screenshots used in this README.

This repository contains the public checker and supporting data. The BnP solver, deployment configuration, and private experiment-management files are not included.

## Related work

The accompanying **Riveros et al. paper is upcoming and has not yet been published**. Its full bibliographic reference will be added when available.

For the source benchmarks, please cite Willemse, E. J., and Joubert, J. W. (2016), “Constructive heuristics for the mixed capacity arc routing problem under time restrictions with intermediate facilities,” *Computers & Operations Research*, 68, 30–62. [DOI: 10.1016/j.cor.2015.10.010](https://doi.org/10.1016/j.cor.2015.10.010).

Questions or reproducible issues can be reported through [GitHub Issues](https://github.com/juanseripe/mcarptif-solution-checker/issues).
