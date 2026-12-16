"""Registry of every figure + table in ``main_thesis.tex``.

Each entry maps a stable ``id`` to:
  - ``label``: the LaTeX ``\\label{...}`` string (fig: or tab: prefix)
  - ``output``: path *relative to* ``THESIS/output/`` that ``\\includegraphics``
    or ``\\input`` in the tex points at. Must match the tex exactly.
  - ``kind``:  "figure" | "table" | "listing" (a .tex snippet of code listings)
  - ``source``: one-line description of what data the artifact needs
  - ``status``: "real" | "bogus" | "manual" — see below
  - ``generator``: callable(ctx, outpath) or None
  - ``notes``: TODOs / open questions
  - ``view``: for sweep figures (``tile_figures.VIEWABLE``), "raw" values,
    "pct" = % change per x step, or "both" (raw on top, % change below)

Status semantics:
  - real   → generator writes a real artifact from data. If it raises
             MissingDataError, orchestrator falls back to BOGUS + logs.
  - bogus  → intentionally BOGUS (data doesn't exist yet). Orchestrator
             always writes a red-watermark placeholder + notes it.
  - manual → hand-authored (block diagrams from a drawing tool, curated
             tables). Orchestrator SKIPS these — they must live in the
             tex source area already. Registry records them so nothing
             is silently forgotten.

Add a new figure by appending an ENTRY here. The comment above each
grouping documents which chapter/section the artifact belongs to.
"""

from __future__ import annotations

from dataclasses import dataclass, field
from typing import Callable, Optional

from . import generators as g
from . import halide_appendix as ha
from . import tile_figures as tf
from . import sb_figures as sbf

Generator = Callable[["g.GenContext", "object"], None]


@dataclass
class Entry:
    id: str
    label: str
    output: str
    kind: str
    source: str
    status: str
    generator: Optional[Generator] = None
    notes: str = ""
    view: str = "raw"


# ---------------------------------------------------------------------------
# Ch. 1–3 background: hand-drawn block diagrams (manual, live in tex tree).
# ---------------------------------------------------------------------------
BACKGROUND_MANUAL = [
    Entry("comp_systems_old", "fig:accelerator_evolution_old",
          "figures/comp_systems_old.pdf", "figure",
          "hand-drawn block diagram (early computer system w/ expansion cards)",
          "manual"),
    Entry("comp_systems_modern", "fig:accelerator_evolution",
          "figures/comp_systems_modern.pdf", "figure",
          "hand-drawn block diagram (mid-modern SoC w/ MMU + cache)", "manual"),
    Entry("comp_systems_new", "fig:accelerator_evolution",
          "figures/comp_systems_new.pdf", "figure",
          "hand-drawn block diagram (modern SoC w/ ML accelerator)", "manual"),
    Entry("end_to_end_gen_system", "fig:bg_end_to_end_system",
          "figures/end_to_end_gen_system.pdf", "figure",
          "hand-drawn block diagram (compiler-in-the-loop generator)", "manual"),
    Entry("basic_cgra", "fig:basic_cgra",
          "figures/basic_cgra.pdf", "figure",
          "hand-drawn CGRA fabric diagram", "manual"),
    Entry("basic_cgra_interconnections", "fig:cgra_topologies",
          "figures/basic_cgra_interconnections.pdf", "figure",
          "hand-drawn topologies (2D/toroidal/hierarchical mesh)", "manual"),
    Entry("basic_cgra_SB", "fig:cgra_sb_pipeline_regs",
          "figures/basic_cgra_SB.pdf", "figure",
          "hand-drawn Wilton switch box diagram", "manual"),
    Entry("basic_cgra_tile", "fig:cgra_tile",
          "figures/basic_cgra_tile.pdf", "figure",
          "hand-drawn CGRA tile layout", "manual"),
    Entry("cgra_software_flow", "fig:cgra_software_flow",
          "figures/cgra_software_flow.pdf", "figure",
          "hand-drawn software flow diagram", "manual"),
    Entry("cgra_interconnect_fork_ready_valid", "fig:interconnect_fork_ready_valid",
          "figures/cgra_interconnect_fork_ready_valid.pdf", "figure",
          "hand-drawn ready/valid forking diagram", "manual"),
    Entry("lake_software_flow", "fig:tool_flow",
          "figures/lake_software_flow.pdf", "figure",
          "hand-drawn Halide→Lake tool flow", "manual"),
    Entry("lake_system", "fig:lake_system",
          "figures/lake_system.pdf", "figure",
          "hand-drawn Lake system overview", "manual"),
    Entry("lake_simple_dual_port", "fig:simple_dual_port_code_and_diagram",
          "figures/lake_simple_dual_port.pdf", "figure",
          "hand-drawn dual-port streaming memory block diagram", "manual"),
    Entry("lake_components_iteration_domain", "fig:lake_components_iteration_domain",
          "figures/lake_components_iteration_domain.pdf", "figure",
          "hand-drawn IterationDomain schematic", "manual"),
    Entry("lake_components_address_generator", "fig:lake_components_address_generator",
          "figures/lake_components_address_generator.pdf", "figure",
          "hand-drawn AddressGenerator schematic (MAC form)", "manual"),
    Entry("lake_components_address_generator_custom", "fig:lake_components_address_generator_custom",
          "figures/lake_components_address_generator_custom.pdf", "figure",
          "hand-drawn AddressGenerator schematic (recurrence form)", "manual"),
    Entry("lake_components_schedule_generator", "fig:lake_components_schedule_generator",
          "figures/lake_components_schedule_generator.pdf", "figure",
          "hand-drawn ScheduleGenerator schematic", "manual"),
    Entry("lake_components_storage", "fig:lake_components_storage",
          "figures/lake_components_storage.pdf", "figure",
          "hand-drawn Storage schematic", "manual"),
    Entry("lake_components_port_vectorized_write", "fig:lake_components_port_vectorized_write",
          "figures/lake_components_port_vectorized_write.pdf", "figure",
          "hand-drawn vectorized-write Port schematic", "manual"),
    Entry("lake_components_port_vectorized_read", "fig:lake_components_port_vectorized_read",
          "figures/lake_components_port_vectorized_read.pdf", "figure",
          "hand-drawn vectorized-read Port schematic", "manual"),
    Entry("lake_strides_versus_deltas", "fig:strides_vs_deltas",
          "figures/lake_strides_versus_deltas.pdf", "figure",
          "hand-drawn strides-vs-deltas visualization", "manual"),
    Entry("lake_memory_hierarchy", "fig:memory_hierarchy_implementation_location",
          "figures/lake_memory_hierarchy.pdf", "figure",
          "hand-drawn CGRA two-level memory hierarchy diagram", "manual"),
]

# ---------------------------------------------------------------------------
# Ch. 4 Lake Component characterization: Tile_MemCore sweep (16-bit data,
# static; tile_figures.py), each component's own block of the lake controller;
# per-port blocks show one instance, port 0 (tile_sweep.INSTANCE0).
# Area = Genus cell area; power = PT synth-level active (solid) / idle (dashed).
# ---------------------------------------------------------------------------
COMPONENT_CHARACTERIZATION = [
    # Port
    Entry("port_area_vs_data_width", "fig:port_characterization_interface_width_area",
          "figures/port_characterization/PORT_EXP__synth_total_area_um2_vs_data_width.pdf",
          "figure", "Tile_MemCore sweep (dw8-64, static, vc2): one input Port (port_inst_0) area vs data_width, line per fw",
          "real", tf.port_area_vs_data_width,
          notes="Every data width the final run built, each at its own clock (named under each tick).",
          view="both"),
    Entry("port_power_vs_data_width", "fig:port_characterization_interface_width_power",
          "figures/port_characterization/PORT_EXP__synth_power_w_vs_data_width.pdf",
          "figure", "Tile_MemCore sweep (dw8-64, static, vc2): one input Port (port_inst_0) synth power vs data_width, line per fw",
          "real", tf.port_power_vs_data_width,
          notes="Every data width the final run built, each at its own clock (named under each tick).",
          view="both"),
    Entry("port_area_vs_vc", "fig:port_characterization_vectorization_area",
          "figures/port_characterization/PORT_EXP__synth_total_area_um2_vs_vc.pdf",
          "figure", "Tile_MemCore sweep (dw16, static): one input Port (port_inst_0) area vs vc, line per fw",
          "real", tf.port_area_vs_vc,
          view="both"),
    Entry("port_power_vs_vc", "fig:port_characterization_vectorization_power",
          "figures/port_characterization/PORT_EXP__synth_power_w_vs_vc.pdf",
          "figure", "Tile_MemCore sweep (dw16, static): one input Port (port_inst_0) active/idle synth power vs vc, line per fw",
          "real", tf.port_power_vs_vc,
          view="both"),

    # IterationDomain
    Entry("iter_dom_area_vs_dim", "fig:iteration_domain_characterization_dimensionality_area",
          "figures/iteration_domain_characterization_dimensionality_area.pdf",
          "figure", "Tile_MemCore sweep (dw16, static): one IterationDomain (port_id_0) area vs dim, line per max extent",
          "real", tf.iter_dom_area_vs_dim,
          view="both"),
    Entry("iter_dom_power_vs_dim", "fig:iteration_domain_characterization_dimensionality_power",
          "figures/iteration_domain_characterization_dimensionality_power.pdf",
          "figure", "Full-rate sweep (dw16, static fw1 2x2, port 0 alone fires every cycle): one IterationDomain "
          "(port_id_0) active/idle power vs dim, line per max extent",
          "real", tf.iter_dom_power_vs_dim,
          view="both"),
    Entry("iter_dom_area_vs_max_extent", "fig:iteration_domain_characterization_max_extent_area",
          "figures/iteration_domain_characterization_max_extent_area.pdf",
          "figure", "Tile_MemCore sweep (dw16, static): one IterationDomain (port_id_0) area vs max extent, line per dim",
          "real", tf.iter_dom_area_vs_max_extent,
          view="both"),
    Entry("iter_dom_power_vs_max_extent", "fig:iteration_domain_characterization_max_extent_power",
          "figures/iteration_domain_characterization_max_extent_power.pdf",
          "figure", "Full-rate sweep (dw16, static fw1 2x2, port 0 alone fires every cycle): one IterationDomain "
          "(port_id_0) active/idle power vs max extent, line per dim",
          "real", tf.iter_dom_power_vs_max_extent,
          view="both"),

    # Affine Pattern Generator
    Entry("affine_area_vs_dim", "fig:affine_pattern_generator_characterization_dimensionality_area",
          "figures/affine_pattern_generator_characterization_dimensionality_area.pdf",
          "figure", "Tile_MemCore sweep (dw16, static): one ScheduleGenerator (port_sg_0) area vs dim, line per max sequence width",
          "real", tf.affine_area_vs_dim,
          view="both"),
    Entry("affine_power_vs_dim", "fig:affine_pattern_generator_characterization_dimensionality_power",
          "figures/affine_pattern_generator_characterization_dimensionality_power.pdf",
          "figure", "Tile_MemCore sweep (dw16, static): one ScheduleGenerator (port_sg_0) active/idle power vs dim, line per max sequence width",
          "real", tf.affine_power_vs_dim,
          view="both"),
    Entry("affine_area_vs_max_value", "fig:affine_pattern_generator_characterization_max_value_area",
          "figures/affine_pattern_generator_characterization_max_value_area.pdf",
          "figure", "Tile_MemCore sweep (dw16, static): one ScheduleGenerator (port_sg_0) area vs max sequence width, line per dim",
          "real", tf.affine_area_vs_max_value,
          view="both"),
    Entry("affine_power_vs_max_value", "fig:affine_pattern_generator_characterization_max_value_power",
          "figures/affine_pattern_generator_characterization_max_value_power.pdf",
          "figure", "Tile_MemCore sweep (dw16, static): one ScheduleGenerator (port_sg_0) active/idle power vs max sequence width, line per dim",
          "real", tf.affine_power_vs_max_value,
          view="both"),
    # No stride / offset figures (dropped from the tex 2026-10-17): they are not
    # separate hardware parameters. The ScheduleGenerator sizes both from
    # max_sequence_width (the max_value figures above), the AddressGenerator from
    # the storage's address width.

    # Schedule Generator (commented out in tex — kept in registry for future).
    # ScheduleGenerator vs the iteration-domain axes, from the full-rate sweep (user 2026-11-18;
    # tile_sweep.FULL_RATE). Were one bogus figure per axis; now area/power subfigures like the
    # IterationDomain ones.
    Entry("sched_gen_area_vs_dim", "fig:schedule_generator_characterization_dimensionality_area",
          "figures/schedule_generator_characterization_dimensionality_area.pdf",
          "figure", "Full-rate sweep (dw16, static fw1 2x2): one ScheduleGenerator (port_sg_0) area vs dim, "
          "line per max extent",
          "real", tf.sched_gen_area_vs_dim,
          notes="The cycle counter is shared at the spec top (share_clk_ctr), so not in port_sg_0.",
          view="both"),
    Entry("sched_gen_power_vs_dim", "fig:schedule_generator_characterization_dimensionality_power",
          "figures/schedule_generator_characterization_dimensionality_power.pdf",
          "figure", "Full-rate sweep (dw16, static fw1 2x2, port 0 alone fires every cycle): one "
          "ScheduleGenerator (port_sg_0) active/idle power vs dim, line per max extent",
          "real", tf.sched_gen_power_vs_dim,
          view="both"),
    Entry("sched_gen_area_vs_max_extent", "fig:schedule_generator_characterization_max_extent_area",
          "figures/schedule_generator_characterization_max_extent_area.pdf",
          "figure", "Full-rate sweep (dw16, static fw1 2x2): one ScheduleGenerator (port_sg_0) area vs max "
          "extent, line per dim",
          "real", tf.sched_gen_area_vs_max_extent,
          view="both"),
    Entry("sched_gen_power_vs_max_extent", "fig:schedule_generator_characterization_max_extent_power",
          "figures/schedule_generator_characterization_max_extent_power.pdf",
          "figure", "Full-rate sweep (dw16, static fw1 2x2, port 0 alone fires every cycle): one "
          "ScheduleGenerator (port_sg_0) active/idle power vs max extent, line per dim",
          "real", tf.sched_gen_power_vs_max_extent,
          view="both"),

    # Memory Port + Storage
    Entry("memory_port_area_vs_interface_width",
          "fig:memory_port_characterization_interface_width_area",
          "figures/memory_port_characterization_interface_width_area.pdf",
          "figure", "Tile_MemCore sweep (dw16, static): MemoryPort logic vs SRAM bandwidth (read + write), SP vs DP (median over capacities)",
          "real", tf.memory_port_area_vs_interface_width,
          view="both"),
    Entry("memory_port_power_vs_interface_width",
          "fig:memory_port_characterization_interface_width_power",
          "figures/memory_port_characterization_interface_width_power.pdf",
          "figure", "Tile_MemCore sweep (dw16, static): MemoryPort active/idle power vs SRAM bandwidth (read + write), SP vs DP",
          "real", tf.memory_port_power_vs_interface_width,
          view="both"),
    Entry("storage_area_vs_capacity", "fig:storage_characterization_capacity_area",
          "figures/storage_characterization_capacity_area.pdf",
          "figure", "Tile_MemCore sweep (dw16, static): SRAM block area vs capacity, SP vs DP (relative under SRAM_NDA)",
          "real", tf.storage_area_vs_capacity,
          view="both"),
    Entry("storage_power_vs_capacity", "fig:storage_characterization_capacity_power",
          "figures/storage_characterization_capacity_power.pdf",
          "figure", "Tile_MemCore sweep (dw16, static): SRAM block active/idle power vs capacity, SP vs DP (relative under SRAM_NDA)",
          "real", tf.storage_power_vs_capacity,
          view="both"),
]

# ---------------------------------------------------------------------------
# Ch. 5 Application exploration figures: garnet whole-CGRA app power of the final run
# (cgra_app_power_thesis_dp, ingested 2026-11-16 with THESIS.apps.cgra_power_ingest;
# re-ingested 2026-11-23 and 2026-11-26 with the addon6 and addon8 rows, earlier cells
# unchanged).
# ---------------------------------------------------------------------------
EXPLORATION_APPS = [
    Entry("single_level_power", "fig:single_level_power",
          "figures/single_level_power.pdf", "figure",
          "per-app power across single-level design points",
          "real", g.single_level_power,
          notes="Reads THESIS/data/apps/**/results.json (static rows): synth-level power of "
                "the tiles the app places and routes through, over the kernel."),
    Entry("single_level_performance", "fig:single_level_performance",
          "figures/single_level_performance.pdf", "figure",
          "per-app kernel wall time on the 16-bit single-level designs",
          "real", g.single_level_performance,
          notes="Reads THESIS/data/apps/**/results.json: total_cycles (aha test's kernel "
                "cycles, the bundle manifest's kernel entry) x clock_period_ps (user "
                "2026-11-18: wall time, since each design point has its own clock)."),
    Entry("single_level_area", "fig:single_level_area",
          "figures/single_level_area.pdf", "figure",
          "per-app synth area of the CGRA tiles the app is placed on, per design point",
          "real", g.single_level_area,
          notes="placed tiles x tile area, not route-only tiles (user 2026-11-18). It "
                "includes the SRAM macros, so with "
                "tile_figures.SRAM_NDA each app's bars are relative to its first design point "
                "(the baseline)."),
    Entry("single_level_energy_efficiency", "fig:single_level_energy_efficiency",
          "figures/single_level_energy_efficiency.pdf", "figure",
          "per-app energy per completed run on single-level designs",
          "real", g.single_level_energy_efficiency,
          notes="Energy = synth_power_w * total_cycles * clock_period."),
    Entry("single_level_pareto", "fig:pareto_single_level",
          "figures/single_level_pareto.pdf", "figure",
          "single-level design points: (a) tile peak bandwidth vs tile area, every width; "
          "(b) 16-bit app power vs area; one Pareto front per data width; DESIGNS_PARETO_ONLY "
          "as diamonds",
          "real", g.single_level_pareto,
          notes="(a) tab:ul_ppa_summary's tile (tile sweep): area with the SRAM macros over "
                "the baseline's; peak bandwidth = min(Ports, SRAM words/cycle) in elements per "
                "cycle (user 2026-12-14: not GB/s, which mixes the data width into it); each "
                "data width has its own front, since widths are "
                "not comparable, and a width with one tile (8-bit) is left out (user "
                "2026-11-23). (b) per app relative to the baseline design point, then the "
                "geometric mean over the apps that ran on both; area = the tiles with "
                "a placed core only, not route-only ones. Also the 10 DESIGNS_PARETO_ONLY "
                "points (addon6 and addon8 bundles), which no other figure shows (user "
                "2026-11-19); their app power is in since the 2026-11-23 and 2026-11-26 "
                "ingests. A * marks a point with fewer apps in (b) than the baseline."),
    # The same comparison with one front per SRAM capacity instead of per data width, kept
    # beside single_level_pareto until the user picks one (user 2026-11-26).
    Entry("single_level_pareto_capacity", "fig:pareto_single_level_capacity",
          "figures/single_level_pareto_capacity.pdf", "figure",
          "16-bit design points with one Pareto front per SRAM capacity: (a) every comparable "
          "tile's peak bandwidth vs tile area, (b) app power vs area",
          "real", g.single_level_pareto_capacity,
          notes="Alternative to single_level_pareto (user 2026-11-26: capacity is something a "
                "tile offers that neither axis shows). (a) every static 16-bit thesis tile "
                "built like the design points (generators._capacity_tiles: gated, 6 dims, "
                "default extents, vc2; 29 tiles, 1-32 KB, 14 of them design points), the "
                "design points outlined, bandwidth in elements per cycle; (b) as "
                "single_level_pareto's (b), each point labeled "
                "with its fetch width and Ports. Color = capacity, marker = single/dual-port."),
    # Each two-level app against its single-level counterpart on every design point
    # (user 2026-10-30), not a sweep of two-level design points.
    Entry("two_level_power", "fig:two_level_power",
          "figures/two_level_power.pdf", "figure",
          "single- vs two-level (PE-tile pond) power of each app pair per design point",
          "real", g.two_level_power,
          notes="Reads the RV THESIS/data/apps results of each two-level app and its "
                "registry single_level_app (resnet_pond_agg/resnet_agg, matmul_pond_agg/"
                "matmul_agg); a cell without a result is drawn as an x."),
    Entry("two_level_performance", "fig:two_level_performance",
          "figures/two_level_performance.pdf", "figure",
          "single- vs two-level wall time per output word of each app pair per design point",
          "real", g.two_level_performance),
    Entry("two_level_area", "fig:two_level_area",
          "figures/two_level_area.pdf", "figure",
          "single- vs two-level area of the tiles each app pair is placed on", "real",
          g.two_level_area),
    Entry("two_level_energy_efficiency", "fig:two_level_energy_efficiency",
          "figures/two_level_energy_efficiency.pdf", "figure",
          "single- vs two-level energy per output word of each app pair", "real",
          g.two_level_energy_efficiency,
          notes="synth_power_w * total_cycles * clock_period / output_words: per word. The "
                "ResNet pair both output 2352 words but differ in schedule and input file "
                "(resnet_agg EXT=mat, resnet_pond_agg png)."),

    # Latency-insensitive variants
    Entry("single_level_power_LI", "fig:single_level_power_LI",
          "figures/single_level_power_LI.pdf", "figure",
          "per-app power on single-level LI designs", "real", g.single_level_power_LI,
          notes="single_level_power on the mode=rv results (THESIS.apps.cgra_power_ingest "
                "of RV-fabric app bundles)."),
    Entry("single_level_performance_LI", "fig:single_level_performance_LI",
          "figures/single_level_performance_LI.pdf", "figure",
          "per-app kernel wall time on single-level LI designs", "real",
          g.single_level_performance_LI),
    Entry("single_level_area_LI", "fig:single_level_area_LI",
          "figures/single_level_area_LI.pdf", "figure",
          "per-app area on single-level LI designs", "real", g.single_level_area_LI),
    Entry("single_level_energy_efficiency_LI", "fig:single_level_energy_efficiency_LI",
          "figures/single_level_energy_efficiency_LI.pdf", "figure",
          "per-app energy efficiency on single-level LI designs", "real",
          g.single_level_energy_efficiency_LI),
]

# ---------------------------------------------------------------------------
# Ch. 5 evaluation setup: the prototype CGRA the exploration assumes.
# ---------------------------------------------------------------------------
EVALUATION_SETUP = [
    Entry("pe_tile_pitch", "fig:pe_tile_height",
          "figures/pe_tile_height.pdf", "figure",
          "PE tile physical-design area -> unit tile pitch; MEM tile as 1-4 unit heights "
          "(width <= 1.5 unit tiles)", "real", tf.pe_tile_pitch,
          notes="Reads THESIS/data/pe_tile/thesis_tiles.csv (PnR areas copied by hand, 2026-11-16, "
                "from the final run: PE tiles from thesis_tiles_pe, Memory Tiles from thesis_dse "
                "correlation.csv; static 600 MHz, RV 700 MHz)."),
    Entry("evaluation_cgra_layout", "fig:evaluation_cgra_layout",
          "figures/evaluation_cgra_layout.pdf", "figure",
          "16x16 CGRA (the array the apps ran on), every fourth column MEM (3:1 PE:MEM), "
          "global buffer on top", "manual",
          notes="Drawn by thesis_figures/generator/diagrams_cgra.py (draw.io; outside the repo). "
                "Redrawn 8x16 -> 16x16 on 2026-12-15; the caption says the camera pipeline needs "
                "28x16 and matmul without a pond does not map on 16x16."),
]

# ---------------------------------------------------------------------------
# LI ScheduleGenerator + interconnect characterization — BOGUS until sweeps run.
# ---------------------------------------------------------------------------
LI_CHARACTERIZATION = [
    Entry("li_sched_ports_area", "fig:latency_insensitive_schedule_generator_characterization_ports_area",
          "figures/latency_insensitive_schedule_generator_characterization_ports_area.pdf",
          "figure", "Tile_MemCore sweep (dw16, RV): comparison network + RV SGs area vs ports "
          "(dims 6, MEMORY/PORT sweeps, median + min-max)",
          "real", tf.li_sched_ports_area,
          notes="tex also reuses this PDF as the Canal/PEak placeholders (fig:bg_end_to_end_system_*).",
          view="both"),
    Entry("li_sched_ports_power", "fig:latency_insensitive_schedule_generator_characterization_ports_power",
          "figures/latency_insensitive_schedule_generator_characterization_ports_power.pdf",
          "figure", "Tile_MemCore sweep (dw16, RV): LI SG active power vs ports, idle tick",
          "real", tf.li_sched_ports_power,
          view="both"),
    Entry("li_sched_loc_area", "fig:latency_insensitive_schedule_generator_characterization_loc_area",
          "figures/latency_insensitive_schedule_generator_characterization_loc_area.pdf",
          "figure", "Full-rate sweep (dw16, RV fw4 SP 2x2 vc2): LI SG area vs levels of comparison (ID dims), "
          "line per max extent",
          "real", tf.li_sched_loc_area,
          notes="Levels of comparison read as iteration-domain dims. Since 2026-11-18 from the full-rate "
          "sweep (all RTL after 8748240d); the fw1 2x2 RV points ran each port at 1/4.",
          view="both"),
    Entry("li_sched_loc_power", "fig:latency_insensitive_schedule_generator_characterization_loc_power",
          "figures/latency_insensitive_schedule_generator_characterization_loc_power.pdf",
          "figure", "Full-rate sweep (dw16, RV fw4 SP 2x2 vc2, every port fires every cycle): LI SG "
          "active/idle power vs levels of comparison",
          "real", tf.li_sched_loc_power,
          view="both"),
    # Switch boxes of the final run's static and RV PE / Memory Tiles by part (sb_ppa.py;
    # ingest: python3 -m THESIS.pipeline.sb_ppa), user 2026-11-16.
    Entry("interconnect_fork_ready_valid_data", "fig:interconnect_fork_ready_valid_data",
          "figures/cgra_interconnect_fork_ready_valid_data.pdf", "figure",
          "PE / Memory Tile switch box static vs RV by part, and the RV fork logic alone "
          "(ready reduction, valid gating, loopbacks), dw 8-64", "real", sbf.interconnect_fork_ready_valid_data,
          notes="Synthesis cell area (Genus, hierarchy kept). Area only: app power flattens the fork "
                "logic and the Memory Tile power test never drives the switch box."),
    Entry("interconnect_fifo_replace_ff", "fig:interconnect_fifo_replace_ff",
          "figures/cgra_interconnect_fifo_replace_ff.pdf", "figure",
          "track register as flip-flop vs depth-2 FIFO by width, and each switch box before / after "
          "that swap, PE and Memory Tile", "real", sbf.interconnect_fifo_replace_ff,
          notes="After = the static SB with its track registers replaced by the RV build's FIFOs "
                "(measured parts); the rest of the RV SB is in fig:interconnect_fork_ready_valid_data."),
]

# ---------------------------------------------------------------------------
# Tables — curated in tex today; registered so nothing is silently forgotten.
# ---------------------------------------------------------------------------
TABLES = [
    Entry("hardware_generator_tools", "tab:hardware_generator_tools",
          "tables/hardware_generator_tools.tex", "table",
          "curated list of hardware generators", "manual",
          notes="Content lives inline in main_thesis.tex; migrate to \\input{} to enable programmatic edits."),
    Entry("lake_interfaces", "tab:lake_interfaces",
          "tables/lake_interfaces.tex", "table",
          "Lake Component interface summary (constructor signatures auto-scraped)",
          "real", g.lake_interfaces,
          notes="Skeleton: signatures from lake/spec/*.py; prose descriptions are hand-authored (marked % TODO in-file)."),
    Entry("compiler_info", "tab:compiler_info",
          "tables/compiler_info.tex", "table",
          "compiler↔component metadata handshake (structure only)",
          "real", g.compiler_info,
          notes="Skeleton: Component list scraped; per-column prose is hand-authored."),
    Entry("PE_operations_support", "tab:PE_operations_support",
          "tables/PE_operations_support.tex", "table",
          "PE ALU supported operations", "manual"),
    Entry("exploration_applications", "tab:exploration_applications",
          "tables/exploration_applications.tex", "table",
          "app suite: what each computes, Memory Tiles per mode, memory classes "
          "(THESIS/apps/registry.py + the app results)",
          "real", g.exploration_applications),
    Entry("ul_design_points", "tab:ul_design_points",
          "tables/ul_design_points.tex", "table",
          "single-level memory design points (rendered from THESIS/apps/design_points.py)",
          "real", g.ul_design_points),
    Entry("ul_perf", "tab:ul_perf",
          "tables/ul_perf.tex", "table",
          "per-app perf + memory usage on single-level designs", "real", g.ul_perf,
          notes="Static app results (THESIS/data/apps), aggressive schedules only: per app the "
                "UL memories, output words per cycle and kernel cycles, each a range over the "
                "design points it ran on (the final run's app power, ingested 2026-11-16)."),
    Entry("ul_ppa_summary", "tab:ul_ppa_summary",
          "tables/ul_ppa_summary.tex", "table",
          "PPA summary per single-level design point, all from the in-CGRA MemTile sweep",
          "real", g.ul_ppa_summary,
          notes="The static thesis MemTile of each design point, synth level at its own clock "
                "(the final run's thesis_dse, via tile_sweep.load(); ingested 2026-11-16): std-cell "
                "area, tile area and active power (relative to the baseline under SRAM_NDA), clock, "
                "synth slack. Pasted inline into main.tex (Overleaf)."),
    Entry("clock_gating_ab", "tab:clock_gating_ab",
          "tables/clock_gating_ab.tex", "table",
          "static A/B of share_clk_ctr and clock_gate_ports, fw4 dw16 4KB SP 2x2 at 750 MHz "
          "(the 2026-10-18/19 gf12 run; CLAUDE.md 'Clock gating')", "manual",
          notes="Inline in main.tex (Overleaf), after fig:memtile_block_breakdown; numbers from the "
                "second gf12 A/B run in CLAUDE.md, tile power relative (SRAM_NDA), port logic mW and "
                "std-cell area absolute. Static only: the RV power steps failed (/sim/docker full); "
                "an open TODO item and a \\todo under the table wait for the power-only re-run."),
]


# ---------------------------------------------------------------------------
# Ch. 5 CGRA memory-tile characterization (area): garnet Tile_MemCore lake-spec
# sweep (garnet mflowgen/sweep_specs.py --spec-set thesis), GF12, 1.333 ns,
# Genus synthesis (+ Innovus signoff for the PnR anchors). Data:
# `python3 -m THESIS.pipeline.tile_sweep <sweep.zip>` -> THESIS/data/tile_sweep/.
# ---------------------------------------------------------------------------
MEMTILE_SWEEP_SRC = "garnet Tile_MemCore lake-spec sweep (tile_sweep.load)"
MEMTILE_CHARACTERIZATION = [
    Entry("memtile_capacity_area", "fig:memtile_capacity_area",
          "figures/memtile/memtile_capacity_area.pdf", "figure",
          f"{MEMTILE_SWEEP_SRC}: MEMORY_EXP static, area vs capacity per memory organization",
          "real", tf.memtile_capacity_area,
          notes="Fits subsec:physical_unified_buffer_characterization (Capacity), currently "
                "a placeholder reusing storage_characterization_capacity_area.pdf."),
    Entry("memtile_bandwidth_area", "fig:memtile_bandwidth_area",
          "figures/memtile/memtile_bandwidth_area.pdf", "figure",
          f"{MEMTILE_SWEEP_SRC}: MEMORY_EXP static @ 8 KB, SRAM vs std-cell, SP vs DP per bandwidth",
          "real", tf.memtile_bandwidth_area,
          notes="Fits the Bandwidth paragraph (fig:pub_bandwidth_characterization placeholder)."),
    Entry("memtile_interconnect_area", "fig:memtile_characterization",
          "figures/memtile/memtile_interconnect_area.pdf", "figure",
          f"{MEMTILE_SWEEP_SRC}: CB/SB/top-level area vs ports and vs port data width",
          "real", tf.memtile_interconnect_area,
          notes="subsec:tile_level_characterization. No track-count sweep exists (5 tracks fixed).",
          view="both"),
    Entry("memtile_port_buffer_area", "fig:memtile_port_buffer_area",
          "figures/memtile/memtile_port_buffer_area.pdf", "figure",
          f"{MEMTILE_SWEEP_SRC}: PORT_EXP static, logic vs vectorization buffer bits",
          "real", tf.memtile_port_buffer_area),
    Entry("memtile_control_area", "fig:memtile_control_area",
          "figures/memtile/memtile_control_area.pdf", "figure",
          f"{MEMTILE_SWEEP_SRC}: ITERATION_DOMAIN/AFFINE static, logic vs dims per counter range",
          "real", tf.memtile_control_area),
    Entry("memtile_rv_overhead_area", "fig:memtile_rv_overhead_area",
          "figures/memtile/memtile_rv_overhead_area.pdf", "figure",
          f"{MEMTILE_SWEEP_SRC}: static vs RV std-cell area per config",
          "real", tf.memtile_rv_overhead_area,
          notes="Fits sec Logical Synchronization (Latency-Insensitive Memory Design Characterization)."),
    Entry("memtile_rv_energy_breakdown", "fig:memtile_rv_energy_breakdown",
          "figures/memtile/memtile_rv_energy_breakdown.pdf", "figure",
          f"{MEMTILE_SWEEP_SRC}: static vs RV per-block non-SRAM active energy/bit and idle power, 5 geometries",
          "real", tf.memtile_rv_energy_breakdown,
          notes="Logical Synchronization, after fig:memtile_rv_overhead_area."),
    Entry("memtile_interconnect_power", "fig:memtile_characterization_power",
          "figures/memtile/memtile_interconnect_power.pdf", "figure",
          f"{MEMTILE_SWEEP_SRC}: CB/SB/top-level active power vs ports, idle tick",
          "real", tf.memtile_interconnect_power,
          notes="Power half of fig:memtile_characterization.",
          view="both"),
    Entry("memtile_block_breakdown", "fig:memtile_block_breakdown",
          "figures/memtile/memtile_block_breakdown.pdf", "figure",
          f"{MEMTILE_SWEEP_SRC}: area / idle / active share per tile block, 3 sizes x static/RV",
          "real", tf.memtile_block_breakdown,
          notes="subsec:tile_level_characterization, after fig:memtile_characterization."),
    Entry("pub_capacity_area", "fig:pub_capacity_characterization_area",
          "figures/memtile/pub_capacity_area.pdf", "figure",
          f"{MEMTILE_SWEEP_SRC}: PUB (controller + SRAM) area vs capacity per organization",
          "real", tf.pub_capacity_area,
          view="both"),
    Entry("pub_capacity_power", "fig:pub_capacity_characterization_power",
          "figures/memtile/pub_capacity_power.pdf", "figure",
          f"{MEMTILE_SWEEP_SRC}: PUB active power vs capacity per organization",
          "real", tf.pub_capacity_power,
          view="both"),
    Entry("pub_bandwidth_area", "fig:pub_bandwidth_characterization_area",
          "figures/memtile/pub_bandwidth_area.pdf", "figure",
          f"{MEMTILE_SWEEP_SRC}: PUB @ 8 KB, SRAM vs controller, SP vs DP per bandwidth",
          "real", tf.pub_bandwidth_area,
          view="both"),
    Entry("pub_bandwidth_power", "fig:pub_bandwidth_characterization_power",
          "figures/memtile/pub_bandwidth_power.pdf", "figure",
          f"{MEMTILE_SWEEP_SRC}: PUB @ 8 KB active power split, idle tick",
          "real", tf.pub_bandwidth_power,
          view="both"),
    Entry("memtile_synth_vs_pnr_area", "fig:memtile_synth_vs_pnr_area",
          "figures/memtile/memtile_synth_vs_pnr_area.pdf", "figure",
          f"{MEMTILE_SWEEP_SRC}: synth->PnR total-area model, 8 fit builds (dots) vs 4 held out (stars)",
          "real", tf.memtile_synth_vs_pnr_area,
          notes="subsec:building_a_model. Per-mode fits as in garnet correlation_fit.csv."),
    Entry("memtile_synth_vs_pnr_power", "fig:memtile_synth_vs_pnr_power",
          "figures/memtile/memtile_synth_vs_pnr_power.pdf", "figure",
          f"{MEMTILE_SWEEP_SRC}: synth->PnR idle/active power model, fit vs held out",
          "real", tf.memtile_synth_vs_pnr_power,
          notes="subsec:building_a_model. Per-mode fits as in garnet memtile_power_fit.csv."),
]


# ---------------------------------------------------------------------------
# Appendix: the Halide code of the tab:exploration_applications apps.
# ---------------------------------------------------------------------------
APPENDIX = [
    Entry("halide_appendix", "app:halide_code",
          "listings/halide_appendix.tex", "listing",
          "Halide-to-Hardware generators at aha's pinned commit, with the dirs and args the "
          "app bundles record (THESIS/apps/registry.py, else aha application_parameters.json)",
          "real", ha.halide_appendix,
          notes="Pasted inline into the appendix of main.tex (Overleaf); one lstlisting per app."),
]


REGISTRY: list[Entry] = (
    BACKGROUND_MANUAL
    + COMPONENT_CHARACTERIZATION
    + EXPLORATION_APPS
    + EVALUATION_SETUP
    + LI_CHARACTERIZATION
    + MEMTILE_CHARACTERIZATION
    + TABLES
    + APPENDIX
)

for _e in REGISTRY:
    if _e.view not in tf.VIEWS:
        raise ValueError(f"{_e.id}: view {_e.view!r} is not one of {tf.VIEWS}")
    if _e.view != "raw" and _e.generator not in tf.VIEWABLE:
        raise ValueError(f"{_e.id}: view {_e.view!r} but its generator ignores ctx.view")


def by_id(id_: str) -> Entry:
    for e in REGISTRY:
        if e.id == id_:
            return e
    raise KeyError(id_)
