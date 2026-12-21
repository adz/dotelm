# 10. Editor support

**Done.** [editor.md](../../docs/editor.md) says what it does. `Resolve` records what every name in a module stands for,
`Session.examine` checks one module alone with any text, `Editing` answers questions from those two, and `LanguageServer` is the
protocol. Nothing is kept for an editor between questions about different versions.

`EditorTests` runs whole sessions through the real process. The speed runner measures the time from a key to the error it made.
