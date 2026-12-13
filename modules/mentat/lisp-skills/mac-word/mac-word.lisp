(defpackage #:mac-word
  (:use #:cl)
  (:documentation
   "Verify how Microsoft Word on Bob's Mac renders a generated DOCX: styles,
colors, outline levels and the printed page.  Drive Word with osascript
from bash; Bob has approved AppleScript control of Word.  Touch only
documents you created, never ones Bob has open.

1. Build the test document in a fresh mktemp directory, with the generator
   script in a separate directory, and run Python with -I.  python-docx is
   installed system-wide.  Confirm the XML first, which is cheap:

     unzip -p test.docx word/styles.xml | grep -o 'w:styleId=\"Heading[1-4]\"\\|<w:color [^>]*>'

2. Open it in the background so Word does not steal focus:

     open -g -a 'Microsoft Word' /tmp/dir/test.docx; sleep 4

3. Read what Word resolved, per paragraph.  This reports effective values
   after style inheritance, which the XML alone does not show:

     tell application \"Microsoft Word\"
       set p to paragraph i of document \"test.docx\"
       name local of style of p        -- e.g. Heading 2
       outline level of p              -- levels 1-9 appear in the Navigation Pane
       color of font object of (text object of p)   -- 000 is black
     end tell

4. Look at the page by exporting a PDF and converting it, then read the
   PNG with the read tool.  Window screenshots need Accessibility and Screen
   Recording permissions; the PDF export needs neither:

     osascript -e 'tell application \"Microsoft Word\" to save as document \"test.docx\" file name \"/tmp/dir/test.pdf\" file format format PDF'
     sips -s format png /tmp/dir/test.pdf --out /tmp/dir/page.png

   sips renders only the first page.

5. Close the document without saving:

     osascript -e 'tell application \"Microsoft Word\" to close document \"test.docx\" saving no'

Report what was checked directly and what was inferred, for example that
outline levels imply Navigation Pane entries when the pane itself was not
viewed."))
