# Character literals

```ebnf
character        ::= "L"? "'" character-element+ "'"
                   | utf-prefix "'" character-element "'"
character-element ::= character-source | escape
utf-prefix       ::= "u8" | "u" | "U"
encoding-prefix  ::= utf-prefix | "L"
character-source ::= [^#x27#x5C#xA#xD]
escape           ::= #x5C (simple-escape | octal-escape | hexadecimal-escape | universal-character-name)
simple-escape    ::= [abfnrtv?#x22#x27#x5C]
octal-escape     ::= octal-digit (octal-digit octal-digit?)?
hexadecimal-escape ::= "x" hex-digit+
universal-character-name ::= "u" hex-quad | "U" hex-quad hex-quad
hex-quad         ::= hex-digit hex-digit hex-digit hex-digit
```
