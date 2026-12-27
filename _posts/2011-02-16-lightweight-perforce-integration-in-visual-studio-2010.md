---
title: "Lightweight Perforce integration in Visual Studio 2010"
date: "2011-02-16"
categories: 
  - "programming"
tags: 
  - "perforce"
  - "vs2010"
description: "Adding Perforce Add and Edit commands to Visual Studio 2010 as external tools, without source control bindings in the solution."
---

This is something I’ve been doing to add very light-weight Perforce integration in Visual Studio 2010 without having to use source control bindings in the projects or solutions.

Basically I wanted a way to reduce context switches caused by needing to go to the command line to check out or add files in Perforce.

I ended up creating a few external commands (Tools -> External Tools) for perforce commands “Add” and “Edit” …

![Visual Studio External Tools dialog with an Edit entry that runs p4.exe with the arguments edit $(ItemPath)](/images/archive/clip_image002_thumb.webp)

Then I created a new toolbar (Tools -> Customize)

![Customize dialog, Toolbars tab, with a new My Tools toolbar checked](/images/archive/clip_image004_thumb.webp)

And then from the toolbar in the IDE shell (which is empty so may be hard to find if you have many toolbars open) I clicked on the little down arrow and choose “Add or Remove Buttons” -> Customize.

From there I selected the “My Tools” toolbar I created:

![Customize dialog, Commands tab, showing the My Tools toolbar with Edit and Add commands](/images/archive/clip_image006_thumb.webp)

And clicked “Add Command”

From there I picked “Tools” from Categories and “External Command 1” (this is the first item in the External Tools list – so “Edit” in this case)

![Add Command dialog with the Tools category and External Command 1 selected](/images/archive/clip_image008_thumb.webp)

And then back at the Customize window I clicked “Modify Selection” and renamed “External Command 1” to “Edit” to match the command.

Now when I have a file open in VS I can just click the “Edit” button and the file is checked out for edit and the output of the command line goes to the Output window (notice I had that option selected above when defining the External Tool).

![NuGet package manager dialog showing the log4net package](/images/archive/image_thumb.webp)

It saves me from having to bounce back and forth between VS and the command line when I need to add/edit a file – this keeps my fingers on the keyboard and off the mouse.
