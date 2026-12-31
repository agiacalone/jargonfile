Welcome to the Jargon File (Community Edition)
==========

This is the Jargon File, a comprehensive compendium of hacker slang illuminating many aspects of hackish tradition, folklore, and humor.

[Jump directly to the Jargon File](https://agiacalone.github.io/jargonfile/html/index.html)

[See the changes over the years](https://agiacalone.github.io/jargonfile/chaff/chaff.html)

The original Jargon File, through version 4.4.7, is in the public domain, to be freely used, shared, and modified. Changes and additions made in this Community Edition are licensed under [CC BY-SA 4.0](LICENSE.txt): credit the Community Edition, and share adapted versions under the same license. There are (by intention) no legal restraints on what you can do with the original, but there are traditions about its proper use to which many hackers are quite strongly attached. Please extend the courtesy of proper citation when you quote the File. Historical citations would ideally be with a version number. Since the File is intended to be a "living" document, changing over time, it is best to use the date of access as your reference if you are accessing it today on "modern" interfaces.

Versions will periodically be created when enough changes are adopted to warrant one.

The Jargon File is a common heritage of the hacker culture. Over the years a number of individuals have volunteered considerable time to maintaining the File and been recognized by the net at large as editors of it. Editorial responsibilities include: to collate contributions and suggestions from others; to seek out corroborating information; to cross-reference related entries; to keep the file in a consistent format; and to announce and distribute updated versions periodically.

Although there is no requirement that you do so, it is considered good form to check with an editor before quoting the File in a published work or commercial product. We may have additional information that would be helpful to you and can assist you in framing your quote to reflect not only the letter of the File but its spirit as well.

All contributions and suggestions about this file sent to a volunteer editor are gratefully received and will be regarded, unless otherwise labelled, as freely given for possible use in the Community Edition under CC BY-SA 4.0.

### Want to make a submission?

Check out our [discussion page](https://github.com/agiacalone/jargonfile/discussions/2) on how to submit a change to the Jargon File

### Building the HTML

`template/jargon.xml` is the source of the File. The pages in `html/` are generated from it, so edit the XML and never the pages. To rebuild the pages, install Python 3 and `xsltproc`, then run:

    python3 template/build.py

Commit the XML and the rebuilt pages together. The stylesheet works the same way: edit `template/jargon.css`, and the build copies it to the rest of the site.

### Info on the editor / maintainers

The current editor is Anthony Giacalone <anthonyg@sdf.org>. He is a lecturer at CSU Long Beach and long-time hacker.

The official maintenance repository can be found at <https://github.com/agiacalone/jargonfile>
