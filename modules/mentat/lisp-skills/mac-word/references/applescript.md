# Word AppleScript recipes

Run each script with `run-command`, passing the script on stdin and values
as arguments, so paths and text never need quoting inside the script:

    (run-command (list "osascript" "-" path "pay rent") :input script)

    on run argv
      tell application "Microsoft Word"
        set d to first document whose posix full name is (item 1 of argv)
        ...
      end tell
    end run

`posix full name` matches the path exactly as it was passed to `open`
(`/tmp/...`, not the `/private/tmp/...` truename).

## Document state

    {name of d, saved of d, track revisions of d, count of paragraphs of d}
    get {name, posix full name, saved} of every document

## Tracked changes

    set track revisions of d to true

Iterate over the list `get` returns. `count of revisions of d` fails with
-1708, and an index loop over `revisions of text object of d` sees zero
items:

    repeat with v in (get revisions of text object of d)
      {revision type of v as text, author of v, content of (text object of v)}
    end repeat

## Comments

    make new Word comment at d with properties {comment text:"Check this"}
    repeat with i from 1 to (count of Word comments of d)
      set c to Word comment i of d
      {author of c, content of comment text of c, content of scope of c}
    end repeat

## Selecting text for the add-in

Selecting text in a background window does not raise Word. Call `offset`
outside the Word `tell` block, because it is a Standard Additions command
and Word rejects it with -1723:

    on run argv
      set needle to item 2 of argv
      tell application "Microsoft Word"
        set d to first document whose posix full name is (item 1 of argv)
        set c to content of text object of d
      end tell
      set i to offset of needle in c
      if i = 0 then error "Text not found"
      tell application "Microsoft Word"
        select (create range d start (i - 1) end (i - 1 + (length of needle)))
      end tell
    end run

Word's `find object` / `execute find` returned `missing value`, so locate
text with `offset` and `create range` as shown above.
