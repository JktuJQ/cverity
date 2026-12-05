# Floating literals

```ebnf
floating              ::= (decimal-floating | hexadecimal-floating) !number-continuation
decimal-floating      ::= (decimal-fraction decimal-exponent? | decimal-digits decimal-exponent) decimal-suffix?
hexadecimal-floating  ::= ("0x" | "0X") (hex-fraction | hex-digits) binary-exponent floating-suffix?

decimal-fraction      ::= decimal-digits? "." decimal-digits | decimal-digits "."
hex-fraction          ::= hex-digits? "." hex-digits | hex-digits "."
decimal-exponent      ::= [eE] sign? decimal-digits
binary-exponent       ::= [pP] sign? decimal-digits
sign                  ::= [+-]
decimal-digits        ::= digit ("'"? digit)*
hex-digits            ::= hex-digit ("'"? hex-digit)*
floating-suffix       ::= [fFlL]
decimal-suffix        ::= floating-suffix | "df" | "DF" | "dd" | "DD" | "dl" | "DL"
```
