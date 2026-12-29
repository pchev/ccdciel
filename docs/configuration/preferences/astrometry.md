---
title: Astrometry
parent: Preferences
nav_order: 10
---

## Astrometry

**Software selection**  
Select the software you want to use for the astrometry resolution of the
images, you can use [ASTAP](../../installation/external/astap), [astrometry.net](../../installation/external/astrometry.net) or
[PlateSolve2/PlateSolve3](../../installation/external/platesolve_2).

You can also adjust the timeout (in seconds) for a solve operation.  
For each software you can adjust a few option to make them work quickly
and reliably with your images.

**ASTAP options**

![pref4.png](../../media/pref4.png)

- Program folder: the folder you install the ASTAP program.
- Maximum search radius: Is a tolerance in degrees to the telescope
  position. As ASTAP is very fast there is no reason to change the 90°
  default value.
- Downsample: For large images (\>3000 pixels wide) select binning. It
  is recommended to keep the default value of 0 that let ASTAP select
  the best depending on the image size.

**Astrometry.net options**  
![pref5.png](../../media/pref5.png)

- Maximum search radius: Is a tolerance in degrees to the telescope
  position. Set this value high enough if you use the plate solving to
  make a pointing model.
- Scale tolerance: The tolerance on the pixel scale derived from the
  focal length and pixel size.
- Downsample: the image by this factor. Use at least 4 or 8 for DSLR
  images. For CCD it is better to use binning.
- Maximum number of source to consider.
- Other options: any other option you want to give to the solve-field
  command. See `man solve-field`, for example `--use-sextractor`.
- Use online nova.astrometry.net, in this case specify your API key from
  this site.
- Use custom script: Use a script instead of the solve-field command.
  There is two example with the program, one for remote execution using
  ssh, the other for remote solving with the astrometry.net python
  script.
- On Linux or macOS you can specify the path to the solve-field program
  if it is not installed at a standard location. Let this field blank to
  use the default system search path.
- On Windows only, you need to specify the Cygwin path to where
  astrometry.net is installed, for example C:\\cygwin. See the
  [installation instruction](../../installation/external/astrometry.net) for more details.
- You can setup astrometry.net as the fallback option if the primary
  configured solver fail. This let you use a faster software like ASTAP
  as the primary solution and retry with astrometry.net only if it fail
  because of difficult condition like half cloudy sky.

**PlateSolve 2/3 options**

![pref5a.png](../../media/pref5a.png)

- Program folder: the folder you install the PlateSolve2/PlateSolve3
  program.
- Wait after solve: the number of second the PlateSolve2 window remain
  visible after solving is complete.
