# nvEmacs home

Last updated {written}.

## Your notes

- Notes indexed: {notes} ({notes-size})
{notes-by-type}

## Watched directories

{directories}

## Recently edited

{recent}

## Index

- Database: {index-file} ({index-size})
- Last full rebuild: {last-rebuild}
- First screen of the notelist: {list-time}
- Index ready: {index-ready}

## Note format

- [malformed.org](<file:{malformed-file}>): {malformed-count}

## Versions

- nvEmacs {version}, Emacs {emacs-version}, Org {org-version}, SQLite {sqlite-version}

## Searching

- Type words: a note matches when it contains all of them, in any order.
- `tag:work` lists notes with a tag starting with "work".
- `-tag:old` leaves out notes with a tag starting with "old".
- `"blue whale"` finds that phrase, even across a line break.
- `-whale` leaves out notes with that word, and `"-whale"` is the literal text.
- `key:notes` lists notes with that key, and `meta:whale` searches key values.
- `dir:work` lists the notes in a directory starting with "work", and its subdirectories.
- `created:2026-11` lists notes by date.  Also `added:` and `modified:`.
- `M-x nvemacs-usage` shows every form, with examples.

## Search History

- Search history: {history-state}
- Searches kept: {history-count}
- History file: {history-file}

## Keys

A key works only where the table says.  Inside a note, every other key keeps
its usual meaning: in an Org note, `C-c C-q` is Org's own tag command.

{commands}

## Customizing this page

nvEmacs rewrites this page when it exits, so edit the template, not this
file.  Copy `homepage.md` from the `templates` directory of nvEmacs to your
`nvemacs-template-directory` and change it there, and set
`nvemacs-homepage-template` to `homepage.md`.  Without a Markdown mode
installed, this page is mostly plain text.  `TEMPLATES.org`, in nvEmacs's
`docs` directory, explains more.
