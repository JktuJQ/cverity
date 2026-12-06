# String literals

```ebnf
string-literal ::= string-fragment (spacing string-fragment)*
string-fragment ::= encoding-prefix? '"' (string-source | escape)* '"'
string-source  ::= [^#x22#x5C#xA#xD]
```
