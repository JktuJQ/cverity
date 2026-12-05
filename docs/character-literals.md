# Character literals

```ebnf
character        ::= "'" (character-source | escape) "'"
character-source ::= [^#x27#x5C#xA#xD]
escape           ::= #x5C (simple-escape | octal-escape | hexadecimal-escape)
simple-escape    ::= [abfnrtv?#x22#x27#x5C]
octal-escape     ::= octal-digit (octal-digit octal-digit?)?
hexadecimal-escape ::= "x" hex-digit+
```
