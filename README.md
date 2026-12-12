# ♟️ Scala Chess

A terminal-based chess game written in Scala 3.

Built as a learning project to practice functional state management,
pattern matching, and immutable data structures.

## ✨ Features

- ASCII board rendering
- Full legal move validation for all pieces:
  - Pawn (single/double advance, diagonal capture)
  - Knight (jump)
  - Bishop / Rook / Queen (with path-clear check)
  - King (one step)
- Prevents capturing your own pieces
- Turn enforcement (White / Black)
- Recursive REPL loop (functional, no mutable game state)

## 🛠️ Requirements

- JDK 17+ (JDK 21 recommended)
- [sbt](https://www.scala-sbt.org/)

## 🚀 Run

```bash
sbt run
