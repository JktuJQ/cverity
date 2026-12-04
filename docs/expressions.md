# Expressions

```ebnf
input          ::= spacing expression !.
expression     ::= multiplicative ("+" spacing multiplicative)*
multiplicative ::= atom ("*" spacing atom)*
atom           ::= integer spacing | "(" spacing expression ")" spacing

spacing        ::= (white-space | line-comment | block-comment)*
line-comment   ::= "//" [^#xA]*
block-comment  ::= "/*" ([^*] | "*"+ [^*/])* "*"+ "/"
```
