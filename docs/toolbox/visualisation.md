---
title: Visualisation Tool
parent: Toolbox
nav_order: 26
---

# Visualisation Tool

This tool is to control the aspect of the preview image. None of this
setting have any influence to the image saved as a FITS file. They are
only to help you to view the most of detail on the single raw images.

![tool_visu.png](../media/tool_visu.png)

On the left part is the histogram display with the two vertical line
that indicate the current truncation level.  
This lines can be moved using the red/green button at the bottom. They
can be moved directly with the mouse or by a click in the bar. The
position of the histogram below the mouse cursor is show at the bottom
of the screen.  
The color of the bar remind that only the part in the gray section is
show in the image, below truncation it is black, and white above.

The default truncation level for a new image is selected in the dropdown
list on the right.

- **Data range** preserve the highlight and is good for well exposed
  images.
- **Very Low** cut 0.01% of the highlight, this is useful when this is
  only hot pixels.
- **Low**, **Medium**, **High** and **Very High** can be used for DSO
  images.
- **Extreme** is to show the faintest details above the sky background.
- **Manual** do not modify the current truncation level when a new image
  is loaded.

Right of this is the Gamma value that control the stretching between the
truncation levels. A value of 1.0 is linear, values between 0.3 and 0.5
are a good stretch for DSO.

On the last row are the exact minimum and maximum truncation level, the
value can be modified here.

At the bottom right is the button ![pin.png](../media/pin.png)
to detach this box to a separate window. It can be
resized for a more precise use of the histogram display.

On the top-right part are the geometric adjustment button. Four button
are preselected zoom level for the image. You can also get other zoom
level using the mouse wheel rotation.  
When the zoomed image is bigger than the screen you can move it with the
left mouse button.

Next are two buttons to mirror the image
![flip-horizontal.png](../media/flip-horizontal.png) horizontally and
![flip-vertical.png](../media/flip-vertical.png) vertically,

On the second row the button
![hist.png](../media/hist.png) is to limit the histogram display to the current
selection or to show the full range 0-65535 for a quick estimate of
exposure margin (not active with floating point images).  
When checked it make more easy to visualize the data and make a fine
manual adjustment.

The button ![invert.png](../media/invert.png) show a negative image that can help to see faint
details.  
The ![bullseye.png](../media/bullseye.png) crosshair button show the mark at the center of
the image. It is possible to move it at another position using Ctrl +
click, or to make it follow a star using a double click.

![bulleye.jpg](../media/bulleye.jpg)

It is also possible to temporarily show a large cross at the cursor
position by pressing the Alt or Meta key at the same time as the left
mouse button.
![large_cross.png](../media/large_cross.png)

If the image is plate solved it also display an arrow with the North and
East direction and print the image rotation angle.

Finally the ![clipping-info.png](../media/clipping-info.png) button let you check for saturation in the
image.

![tool_visu3.png](../media/tool_visu3.png)

The overflow in the highlight area is marked in pink.  
The clipped shadows area is marked in yellow.  
You can define the clipping level for your camera in ADU in the
[preferences](../configuration/preferences/preview), the default are 0 and 65535.

When using the [option](../configuration/preferences/performance) to not display the
images during a capture, a new button ![btn_image.png](../media/btn_image.png) appear on the right, 
allowing to temporarily show the captured images.
