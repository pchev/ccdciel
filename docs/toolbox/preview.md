---
title: Preview Tool
parent: Toolbox
nav_order: 3
---

# Preview Tool

![tool_preview.png](../media/tool_preview.png)

This tool is to take a preview exposure for focusing or centering
purpose.

Set the **Exposure time** and the **Binning** to use for the preview.  
The camera lens **F-Stop** when using a supported INDI DSLR.

This setting is totally independent of the [Capture](capture) setting.

By default the **Gain** and **Offset** use the global setting from the
[camera preferences](../configuration/preferences/camera). This is the recommended way to
use the preview in the same conditions as the captures.

If you want to experiment other values you can check the **Gain** box to
unlock. But first look at the predefined truncation level in the
[Visualisation](visualisation) tool.  
The values entered here are not used in the other part of the program
and will reset to the default when the box is unchecked or the program
is restarted.

Click **Preview** for a single exposure or **Loop** to take exposure
continuously until you stop it with the same button. The light change to
green when the loop is active. If supported by the camera driver you can
press the Shift key and click the stop button to get the partially
exposed image.

The Option on top let you select an action to do on every preview image.

- **Astrometry** , every preview image is solved and the current center
  coordinates are shown at the bottom of the preview tool:  
  ![tool_preview2.png](../media/tool_preview2.png)
- **Image inspection** , show the [image
  inspection](../tools/collimation#image-inspection) overlay.
- **Stack** , visible only if you activate the “stacking option” in the
  [preferences](../configuration/preferences/camera)  
  When it is checked, every preview loop frame is added to the previous
  ones. If available the images are processed with [Dark](../tools/dark_frame)
  and [BPM](../tools/bad_pixel_map). If the option is activated the frames can be
  aligned.  
  After you start the Loop, you see the object image to appear
  progressively in the screen as the number of frame increase. This
  function is often use in public demonstration.  
  You can use the menu [File/ Save FITS file...](../tools/save_fits_file) to
  record the stacked image after you stop the Loop.  
  A new stack is started when you restart the Loop.
- **Preprocessing** , preprocess every image with the loaded
  [dark](../tools/dark_frame) and [flat](../tools/flat_frame) frames.

When the FITS file contain multiple image extension it is possible to
navigate from one image to the other using the arrow at the bottom of
the image window.
