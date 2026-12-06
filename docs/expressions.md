# Expressions

```ebnf
input          ::= spacing expression !.
expression     ::= multiplicative ("+" spacing multiplicative)*
multiplicative ::= atom ("*" spacing atom)*
atom           ::= (integer | floating | character | string-literal | predefined-constant) spacing
                 | "(" spacing expression ")" spacing
predefined-constant ::= ("true" | "false" | "nullptr") !identifier-continuation

spacing        ::= (white-space | line-comment | block-comment)*
line-comment   ::= "//" [^#xA]*
block-comment  ::= "/*" ([^*] | "*"+ [^*/])* "*"+ "/"
```
