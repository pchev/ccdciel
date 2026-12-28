---
title: Installation on Linux
parent: Installation
nav_order: 2
---

# Installation on Linux

If your Linux system use deb packages,see [Installation on Ubuntu,
Debian](installation_on_ubuntu).

On Fedora you can install ccdciel packaged with the system.

On Gentoo Linux use the overlay available here:
<https://github.com/jamesbates/gentoo-overlay>

For other Linux system you can download rpm or tar packages from the
Sourceforge [download](http://sourceforge.net/projects/ccdciel/files/){:target="_blank"}
link.

For FITS file compression support the fpack, funpack command are
required. The installation is not automatic when installing from a RPM
file because of inconsistencies between Fedora and OpenSuse. Be sure you
install them using the package from your distribution, it can be fpack,
cfitsio, cfitsio-utils, …

The requirement are Qt5, LibQt5Pas or Qt6, LibQt6Pas and
[libpasastro](https://github.com/pchev/libpasastro){:target="_blank"}.

See also the list of [dependencies](external/) to
install to take full advantage of the software.

You can also compile the [source code](https://github.com/pchev/ccdciel){:target="_blank"}
using [Lazarus](http://www.lazarus-ide.org/index.php){:target="_blank"}.

### Specific instruction for DSLR

To open DSLR raw files you need the library libpasraw to interface with
LibRaw.  
Unfortunately the LibRaw programming interface is not stable across
LibRaw version, so libpasraw must be build specifically for your system
or it not work.  
For Ubuntu you can simply install libpasraw from this PPA:  
<https://launchpad.net/~pch/+archive/ubuntu/ppa-skychart>  
For a few other system you can find a package at:  
<https://github.com/pchev/libpasraw/releases>

For other system you need to compile and install libpasraw from source
after installing the libraw-dev package. See
<https://github.com/pchev/libpasraw/blob/master/README.md>

As a last resort you can install the libraw-bin or dcraw package, but
this is less performant as it need to work with temporary files.
