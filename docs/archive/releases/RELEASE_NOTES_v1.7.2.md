# cli-fp v1.7.2 — Unicode text on Windows

One bug fix. No code changes needed to upgrade.

## Fixed

- Unicode text printed with `TConsole`, and Unicode progress captions, appeared
  as garbage or `?` in most Windows consoles. They now show the right symbols,
  given a terminal font that contains them.
- Plain ASCII text, redirected output, and Linux behave as before.

## Known limitations

These apply when Windows does not use UTF-8 as its system code page:

- Free Pascal can damage symbols when it joins strings. Write the symbol in its
  own call. With `-FcUTF8`, this includes progress captions and help text.
- Text that happens to be valid UTF-8 is read as UTF-8, so a short string in
  another encoding may occasionally be misread.
