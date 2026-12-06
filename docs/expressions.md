# Expressions

```ebnf
input          ::= spacing expression !.
expression     ::= multiplicative ("+" spacing multiplicative)*
multiplicative ::= atom ("*" spacing atom)*
atom           ::= (integer | floating | character | string-literal) spacing | "(" spacing expression ")" spacing

spacing        ::= (white-space | line-comment | block-comment)*
line-comment   ::= "//" [^#xA]*
block-comment  ::= "/*" ([^*] | "*"+ [^*/])* "*"+ "/"
```
