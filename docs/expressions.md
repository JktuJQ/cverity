# Expressions

```ebnf
input          ::= spacing expression !.
expression     ::= assignment ("," spacing assignment)*
assignment     ::= logical-or (assignment-op spacing assignment)?
assignment-op  ::= "=" | "*=" | "/=" | "%=" | "+=" | "-=" | "<<=" | ">>=" | "&=" | "^=" | "|="
logical-or     ::= logical-and ("||" spacing logical-and)*
logical-and    ::= bitwise-or ("&&" spacing bitwise-or)*
bitwise-or     ::= bitwise-xor ("|" spacing bitwise-xor)*
bitwise-xor    ::= bitwise-and ("^" spacing bitwise-and)*
bitwise-and    ::= equality ("&" spacing equality)*
equality       ::= relational (("==" | "!=") spacing relational)*
relational     ::= shift (("<" | "<=" | ">" | ">=") spacing shift)*
shift          ::= additive (("<<" | ">>") spacing additive)*
additive       ::= multiplicative (("+" | "-") spacing multiplicative)*
multiplicative ::= prefix (("*" | "/" | "%") spacing prefix)*
prefix         ::= (("++" | "--" | "+" | "-" | "!" | "~" | "&" | "*") spacing)* postfix
postfix        ::= atom (("++" | "--") spacing)*
atom           ::= (integer | floating | character | string-literal | predefined-constant | identifier) spacing
                 | "(" spacing expression ")" spacing
predefined-constant ::= ("true" | "false" | "nullptr") !identifier-continuation
identifier     ::= !(keyword !identifier-continuation) identifier-start identifier-continuation*
identifier-start ::= [A-Za-z_]
identifier-continuation ::= [A-Za-z_0-9]

spacing        ::= (white-space | line-comment | block-comment)*
line-comment   ::= "//" [^#xA]*
block-comment  ::= "/*" ([^*] | "*"+ [^*/])* "*"+ "/"
```
