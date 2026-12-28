---
title: Global
parent: Preferences
nav_order: 1
---

## Global

![pref0.png](../../media/pref0.png)


**Language**  
You can change the program language from the list.

The **highlight color** allow to quickly recognize different instances
of the program running a different profile.

Select if you want to use Celsius or Fahrenheit **temperature scale** in
the program.

**Journaling**  
The program record all the messages to a file. You can look at the log
using the function in the [Help](../../menu/help) menu. It also save the images in
the case the auto-focus fail to find stars or when plate solving fail,
they can be used later to help to adjust the parameters.  
The log file and failed auto-focus images are conserved for a period of
30 days, then they are automatically removed.  
In case of problem with a device driver you can get more detailed
information by checking **Verbose device log**.  
By default the program **show hint** text over the buttons, you can
disable this option here.

**Python command**  
Set the command to start a [Python script](../../scripts/ccdscript). You can use a
specific Python virtual environment by setting the path of the python
executable in this environment.

**TCP/IP server port**  
Set the port the TCP/IP server will listen on. Use the default unless it
is already taken by another program or if you run multiple instance of
CCDciel.

**Log folder**  
The location to save the session log.

**Sequence folder**  
The location to save and load the sequence files. This can be modified
for a more simple file access location.

**Temporary folder**  
Normally you not need to change the temporary file folder. This is only
required on Windows if the default path based on your user name contain
accentuated non-ASCII characters. Be sure you specify a path with only
ASCII characters.
