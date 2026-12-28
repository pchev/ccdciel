---
title: Observatory
parent: Preferences
nav_order: 3
---

## Observatory

![pref2.png](../../media/pref2.png)

**Preset list**  
Each new observatory name is added to the preset list for an easy later
retrieval.  
This is useful if you transport the same equipment at different
location.  
But please do not use this option to work with different equipment, in
this case you need a specific profile for each.

**General information**  
The information on top will be set in each FITS file for the OBSERVER,
ORIGIN, TELESCOP and INSTRUME keyword.

**Observatory coordinates**  
The latitude and longitude of the observatory is used to get the Alt/Az
position of the object, or for the scope_alignment script. It is
mandatory you set them before you can use the timing functions in the
sequence planner.

**Rise/Set condition**  
The “Horizon profile” and “Minimum observing elevation” are used to
compute the object rise and set time in the [sequence
planner](sequence#target-editor). If this values are set the rise/set
time are relative to this limits.  
You can set only one value or both. In the last case the highest
elevation is used.  
The horizon profile file is the same as the local horizon line in
[Skychart](https://www.ap-i.net/skychartmedia/observatory#horizon){:target="_blank"}.

**Azimuth origin**  
Select if you prefer to use the azimuth counted from the North or from
the South. This only affect some display in the program, the object
azimuth recorded in the FITS header is always from the North.
