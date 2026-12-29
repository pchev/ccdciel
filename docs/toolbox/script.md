---
title: Script
parent: Toolbox
nav_order: 23
---

# Script

![tool_script.png](../media/tool_script.png)

This tool let you create or run a [script](../scripts/ccdscript)

The scripts can be used to automate some task in CCDciel or to interface
with external program for example to manage your observatory and
equipment.

The same scripts can be used as a step in a [sequence](sequence), or in
specific conditions, but this box is a convenient way to create, test
and quickly run any script.

To create a new script click the **New** button, a prompt ask you for
the script name.

![tool_script1.png](../media/tool_script1.png)

This create a new script with the following template, see the full
[reference documentation](../scripts/jsonrpc_reference) and how to use the
[editor](../scripts/ccdscript) for the details.

    # Python program for CCDciel
    # see: https://www.ap-i.net/ccdcielmedia/jsonrpc_reference

    from ccdciel import ccdcielex              

The button **Download** allow to get [script example](../scripts/install_script)
you can directly use or customize.

To specify the arguments for the script click the button **“…”**. This
add an input box where you can type the parameters.  
![tool_script3.png](../media/tool_script3.png)


The **Script list** button open a list of the script that are currently
running.  
If you want to stop one of this script, select the corresponding row and
click **Stop selected**

![tool_script4.png](../media/tool_script4.png)
