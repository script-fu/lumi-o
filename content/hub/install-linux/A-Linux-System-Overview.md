---
title: "A Linux System Overview"
type: docs
url: "hub/install-linux/A-Linux-System-Overview"
---

A Linux system is built from several parts: the kernel, distribution, package manager, display manager, desktop environment, and display server (X11 or Wayland).

Lumi is developed on Debian with Cinnamon (X11). Its windows, its OpenGL canvas, and its rendering are tested on both X11 and GNOME on Wayland.

**Common Current Linux Distribution Defaults**

| **Distribution**   | **Package Manager** | **Display Manager** | **Desktop Environment** | **Display Server** |
|--------------------|----------------------|----------------------|-------------------------|--------------------|
| Debian             | APT                  | GDM                  | GNOME                   | Wayland            |
| Ubuntu             | APT                  | GDM                  | GNOME                   | Wayland            |
| Debian             | APT                  | GDM                  | Cinnamon                | X11                |
| Fedora             | DNF                  | GDM                  | GNOME                   | Wayland            |
| Arch Linux         | Pacman               | User choice          | User choice             | User choice        |

### Key Terms

#### Kernel
The core of the operating system that interfaces directly with the hardware, usually Linux.

#### Distribution
The Linux distribution, which packages the kernel along with user space tools, libraries, and software. Examples include Debian, Arch Linux, and Fedora.

#### Package Manager
A tool used to install, update, and remove software applications from repositories. Examples include APT for Debian-based distributions, DNF for Fedora, and Pacman for Arch Linux.

#### Display Manager
Manages the graphical login screen and session initiation. Examples include GDM (GNOME Display Manager), LightDM, and SDDM (Simple Desktop Display Manager).

#### Desktop Environment
Provides the graphical user interface (GUI) and manages the overall appearance and user experience. Examples include GNOME, Cinnamon, and KDE Plasma.

#### Display Server
Manages the display output and input events. Examples include X11 (X Window System) and Wayland. X11 is a traditional display server, while Wayland is a newer, more secure alternative.