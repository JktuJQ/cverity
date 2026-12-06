# Integer literals

```ebnf
integer         ::= (binary | hexadecimal | octal | decimal) suffix? !number-continuation
hexadecimal     ::= ("0x" | "0X") hex-digit ("'"? hex-digit)*
binary          ::= ("0b" | "0B") binary-digit ("'"? binary-digit)*
octal           ::= "0" ("'"? octal-digit)*
decimal         ::= nonzero-digit ("'"? digit)*
suffix          ::= unsigned length-suffix? | length-suffix unsigned?
length-suffix   ::= long | "wb" | "WB"
unsigned        ::= [uU]
long            ::= "ll" | "LL" | [lL]

digit           ::= [0-9]
nonzero-digit   ::= [1-9]
octal-digit     ::= [0-7]
hex-digit       ::= [0-9a-fA-F]
binary-digit    ::= [01]
number-continuation ::= [0-9a-zA-Z_] | "." | "'"
```
