# Text Editor (Kilo Clone)

*A simple terminal text editor written in C.*

![C](https://img.shields.io/badge/C-00599C?style=flat&logo=c&logoColor=white)
![Platform](https://img.shields.io/badge/platform-Unix--like-lightgrey?style=flat)
![License](https://img.shields.io/badge/license-MIT-green?style=flat)

![Text editor running in a terminal](https://github.com/user-attachments/assets/b1582394-d44f-439a-b0da-762aa875e110)

**[kilo tutorial](https://viewsourcecode.org/snaptoken/kilo/)**

## 🔎 overview/

This is a simple text editor written in **C** by following the official [kilo tutorial](https://viewsourcecode.org/snaptoken/kilo/). It is **not my original creation**: I implemented it step by step while studying the guide.

- **Why:** I wanted a deeper understanding of **C at a low level**, working directly with **POSIX system calls** to build a functioning text editor from scratch.
- **Learning objectives:**
  - Explore **low-level C programming** beyond the standard libraries.
  - Interact with the terminal in **raw input mode**.
  - Practice handling **POSIX system calls** (`read`, `write`, `open`, `tcsetattr` and others).
  - Understand how a minimal **text editor** works internally.

## 🕹️ functional/

### Quick start

**Requirements**

- A **Unix-like operating system** (Linux, macOS, WSL, etc.)
- A **C compiler** (e.g. `gcc` or `clang`)

**Build & run**

```bash
make
./kilo filename.txt
```

### Features

- Opens and edits text files directly in the terminal
- Basic cursor movement and text navigation
- Simple text editing (insert and delete)
- File saving
- Status bar and message bar
- Support for Unix-like environments

## ⚙️ technical/

The architecture and design are those of **kilo**, the text editor written by Salvatore Sanfilippo (antirez). For the technical side, refer to the original repository: **[antirez/kilo](https://github.com/antirez/kilo)**.

## License & credits

Released under the [MIT License](LICENSE).
