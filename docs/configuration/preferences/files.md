---
title: Files
parent: Preferences
nav_order: 2
---


## Files

![pref1.png](../../media/pref1.png)

**Capture folder**  
The base capture folder should be specified. The other configured
sub-folder are created under this one.

**File and folder name**  
You can specify how the image files are named and if they are stored in
named folders. A typical imaging session will produce a great number of
files, so this help to select files in the processing software.

One way of working is to make subfolders based on object name and select
for file names all details; object name, the filter, a date sequence,
exposure time, binning.

For **folder name** you have the choice between two date. One to make a
folder with the same UT time as for the file name, the other is based on
local time and change at noon to allow to put all the files for a given
night to the same folder.

For **file name**, if Date/Sequence is checked the UT date and time is
appended, otherwise a sequence number is appended. You can select a
**fixed sequence length** or let unchecked for variable length.  
You can reorder the different elements with a mouse drag and drop of the
sequence number column.

Select the **separator** character you want between the fields, and the
length of numeric sequence. It is also possible to **remove space** from
the object name if your processing software has difficulties with that.

The file format can be [FITS](https://fits.gsfc.nasa.gov/fits_home.html){:target="_blank"}
or [Astro-TIFF](https://astro-tiff.sourceforge.io/){:target="_blank"}, a 16bit TIFF file
with addition of all the FITS header information that is supported by a
number of processing software.

The saved FITS files can be **compressed** with a method compatible with 
[fpack](https://heasarc.gsfc.nasa.gov/docs/software/fitsio/fpack/fpack.html){:target="_blank"} to use less disk space.

You can save the image in bitmap format in addition to the standard FITS
or Astro-TIFF file.  
Select also the file format you want. BMP and JPG are stretched 8bit
images, PNG and TIFF are saved as linear 16bit, the same as the [Save
picture](../../tools/save_picture_file) menu.

If you use a customized INDI driver that produce a FITS file exactly the
way you need it, you can select to not modify the FITS header in
CCDciel.


**Custom headers**  
It is possible to define custom headers to add to every captured FITS
file.  
Enter valid keyword and values in the table. It is possible to set text
or numeric values.  
If a keyword is already set by the standard CCDciel processing and you
add the same keyword here your value take precedence and replace the
standard value.  
For example the following input:  
![custheader1.png](../../media/custheader1.png)

Add the following to the header:  
![custheader2.png](../../media/custheader2.png)

Use the available [script](../../scripts/ccdscript) function if you need to add
headers with a dynamic value.

The following keyword are reserved and cannot be used in this function:

SIMPLE, BITPIX, NAXIS, NAXIS1, NAXIS2, NAXIS3, XTENSION, END, BZERO,
BSCALE, ROWORDER, DATAMIN, DATAMAX, DATE, DATE-OBS, SWCREATE, IMAGETYP,
MJD-OBS, EXPTIME, STACKCNT, STACKEXP, STACKOP, STACKALN, GAIN, OFFSET,
ISOSPEED, GAMMA, BRIGHTNS, F_STOP, XPIXSZ, YPIXSZ, PIXSIZE1, PIXSIZE2,
XBINNING, YBINNING, XBAYROFF, YBAYROFF, BAYERPAT, MULT_R, MULT_G,
MULT_B, FRAMEX, FRAMEY, FRAMEHGT, FRAMEWDH, XORGSUBF, YORGSUBF, GUIDEX,
GUIDEY
