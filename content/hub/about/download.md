---
title: "Download"
type: docs
url: "hub/about/download"
weight: 6
---

Lumi is available both as a ready-to-run development AppImage and as source code in the public repository. The AppImage is the quickest way to try the software on Linux, while the repository is the right place if you want to follow development closely, inspect the code, or build it yourself.

{{< cards >}}
  {{< card link="https://gitlab.gnome.org/pixelmixer/lumi-dev/-/artifacts" pageRef="download-appimage" icon="download" >}}
  {{< card link="https://gitlab.gnome.org/pixelmixer/lumi-dev" pageRef="visit-source-repository" icon="code" >}}
{{< /cards >}}

## System Requirements

- **System**: Linux on a 64-bit Intel or AMD processor, on X11 or Wayland. Windows and macOS are not supported.
- **Minimum graphics**: the fast canvas needs OpenGL 3.2 on Intel or AMD graphics, through the drivers the AppImage carries. Otherwise Lumi draws with a slower canvas.
- **Recommended graphics**: integrated graphics from about 2022 (such as Intel UHD 770) or an AMD graphics card from 2024 on. With NVIDIA's own driver the AppImage draws with the slower canvas.
- **Memory**: 16 GB minimum, 32 GB or more for large images. Lumi keeps an image's pixels in memory up to half the computer's memory; beyond that it moves them to disk, which is much slower.
- **Disk**: the AppImage is about 160 MB.
- **Pen tablet**: optional; pen pressure, tilt and the tablet's pad buttons and rings are read.
- **Developed and tested on**: Debian 13, a 13th-generation Intel Core i5 with its integrated Intel UHD Graphics 770, and 64 GB of memory.
