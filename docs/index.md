---
title: CCDciel
nav_order: 0
---
### CCDciel is a free image capture software intended for the amateur astronomer.


CCDciel has all [functionality](features) required for advanced imaging
of celestial objects including sequences for fully automated unattended
operation. But it is also easy to use to make simple capture in a manual
way.

For devices connection it uses the [INDI](http://www.indilib.org/){:target="_blank"},
[Alpaca](https://www.ascom-alpaca.org//){:target="_blank"} and
[ASCOM](http://ascom-standards.org/){:target="_blank"} standards drivers. It can control
the CCD/CMOS camera, focuser, filter wheel, rotator and telescope mount
and uses image resolving software such ASTAP for accurate positioning.
It can serve both the beginner astro photographer as the advanced who
can take a nap while the equipment is imaging.  
Look at [AlpacaBridge](https://www.openastro.net/){:target="_blank"} for device connection
via an SBC at the telescope pier.

You can use CCDciel on Windows, macOS or Linux.  
To install the program, look a the [installation
instruction](installation/) for your computer and
[download from SourceForge](http://sourceforge.net/projects/ccdciel/files/){:target="_blank"} for the
platform you need, always get the latest version as it is frequently
improved!  
The program is still in beta version but it is now stable and run
smoothly on every platform.  
If you need to test the very latest code you can also install the
[nightly build](https://vega.ap-i.net/pub/ccdciel/daily_build){:target="_blank"}.

![The main window](./media/ccdciel.png)

You can ask the [user group](https://groups.io/g/ccdciel){:target="_blank"} for any
question about the software usage.

In any case I will appreciate your help for testing this software and
[reporting any
bug](https://www.ap-i.net/mantis/set_project.php?project_id=3){:target="_blank"} or other
problem you may encounter.

The source code is available from
[GitHub](https://github.com/pchev/ccdciel){:target="_blank"}

[Contact](contact)

<button class="btn js-toggle-dark-mode">Toggle dark/light mode</button>

<script>
const toggleDarkMode = document.querySelector('.js-toggle-dark-mode');

jtd.addEvent(toggleDarkMode, 'click', function(){
  if (jtd.getTheme() === 'dark') {
    jtd.setTheme('light');
    toggleDarkMode.textContent = 'Toggle dark/light mode';
  } else {
    jtd.setTheme('dark');
    toggleDarkMode.textContent = 'Toggle dark/light mode';
  }
});
</script>
