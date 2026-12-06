---
title: "Lumi-o"
type: docs
url: "hub/about/lumi-o"
weight: 1
---

Lumi is a Linux-only application for raster image making, developed in the open. Its design decisions, architecture documents, and development history are public so users can understand how it evolves.

Lumi is biased toward digital painting and illustration while remaining capable of structured image editing and photographic correction. Corrective adjustments, lens style effects, tone based color grading, and non destructive filter layers support a wide range of editing workflows.

Lumi is built around the idea that digital painting software should behave like a dependable studio tool: predictable, transparent, and focused on the act of making images.

## Purpose

Lumi supports a structured, non-destructive method of image making, whether the source is painted, drawn, or photographic. It is free and open source, without subscriptions, lock-in, cloud dependence, or AI image generation.

Reliability and long-term access are core features. The open, directory-based file format remains readable without proprietary software, with XCF and PSD import and export supported.

## Artistic Foundation

Lumi is developed by an independent artist with experience in pixel art, traditional drawing and painting, game development, technical art, illustration, and 3D animation. That background shapes its approach to color, linework, layers, performance, data recovery, scripting, and user experience.

## The Philosophy

Lumi combines a pigment-based color system with a responsive, non-destructive, layer-based workflow. Its color system is a deliberate departure from conventional HSV sliders and arbitrary RGB pickers.

- **Pigment-centric color**: Real world pigment profiles (Colour Index codes) are mixed spectrally so palettes behave more like real paint.
- **Palette-driven workflow**: Saved, switchable palettes organize pigments, mixes, value bands, and gradients, keeping color decisions coherent across an individual painting or a project.
- **Tactile, focused tools**: Brushes integrate stylus pressure, tilt, and velocity for direct, nuanced control. Surface texture can give a stroke the grain and tooth of a surface, including on calligraphic strokes, and a turn can shift that grain. Bristle brushes can be shaped closely and animated along a stroke.
- **Responsive canvas**: OpenGL can draw the layer stack and paint brush strokes for individual tool presets. Large airbrushes and large texture stamps stay with the hand, and moving around the canvas stays smooth.
- **Non-destructive reliability**: Layers and editable filters scale to complex projects while remaining predictable. Autosave, incremental saves, and recovery protect long painting sessions and large images.
- **Live workspaces**: Named workspaces keep docks, tools, presets, palettes, and device bindings, and switch them all at once without a restart.
- **Scheme scripting**: Lumi extends the Script-Fu tradition with a Scheme-based plug-in language and additional utility functions for building plug-ins and automating workflows.

[Filters](/hub/features/filters/), including shaped bokeh lens blur, tilt shift, tonal grading, sharpening, and noise reduction, can remain editable alongside brush work.

## Boundaries

- **Focused, not exhaustive**: Lumi is not aimed at web design or desktop publishing.
- **Linux-only**: Lumi is developed on Debian with Cinnamon (X11). Its windows, its OpenGL canvas, and its rendering are tested on both X11 and GNOME on Wayland. Windows and macOS are not supported.

## Acknowledgments

Lumi is built on the foundation of the GNU Image Manipulation Program (GIMP). Lumi acknowledges and is deeply grateful for the many years of work by the developers, artists, and contributors.

![Lumi logo](/images/lumi.png)
