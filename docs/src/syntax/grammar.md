# Grammar

This page shows the whole syntax in one place. It is for looking up exactly what can be written, and for creating tools such as editors. To learn the language, read the other pages first.

A program that matches the grammar can still have errors, such as wrong types. The tests of the compiler check that this page and the compiler accept the same programs.

## Notation

The grammar is written in [the EBNF of W3C](https://www.w3.org/TR/xml/#sec-notation). The names in uppercase, such as `IDENTIFIER`, are the [tokens](#tokens). Spaces, line breaks and comments can be written between them, but not in them.

| Notation         | Meaning                                                        |
| :--------------- | :------------------------------------------------------------- |
| `Name ::= A`     | `Name` is `A`                                                  |
| `'fn'`, `"'"`    | The characters in the quotes                                   |
| `A B`            | `A` followed by `B`                                            |
| `A \| B`         | `A` or `B`                                                     |
| `A?`             | `A` can be omitted                                             |
| `A*`             | `A` is repeated 0 or more times                                |
| `A+`             | `A` is repeated 1 or more times                                |
| `( A )`          | Groups `A`                                                     |
| `[a-z]`, `[^"\]` | One of the characters, and one character other than them       |
| `#xA`            | The character with this code point in hexadecimal              |

## Items

A program is a list of items.

<!-- i18n:skip -->

```ebnf
Program ::= Item*
Item ::= Attribute* ( Visibility? ( Module | Use | Constant | TypeAlias
                                  | Function | Struct | Enum | Trait )
                    | Implementation
                    | ExternBlock )
Visibility ::= 'pub' ( '(' ( 'crate' | 'self' | 'super' | 'in' Path ) ')' )?
Attribute ::= '#' '[' ( Derive | Link | Test ) ']'
Derive ::= 'derive' '(' ( IDENTIFIER ( ',' IDENTIFIER )* ','? )? ')'
Link ::= 'link' '(' LinkValue ( ',' LinkValue )* ')'
LinkValue ::= IDENTIFIER '=' STRING
Test ::= 'test' ( '(' 'panics' '=' STRING ')' )?

Module ::= 'mod' IDENTIFIER ( ';' | '{' Item* '}' )
Use ::= 'use' UseTree ';'
UseTree ::= UsePath
          | PathPrefix ( 'as' UseName | '::' UseRest )
          | '{' ( UseTree ( ',' UseTree )* ','? )? '}'
UsePath ::= IDENTIFIER ( 'as' UseName | '::' UseRest )?
UseRest ::= UsePath | '*' | '{' ( UseMember ( ',' UseMember )* ','? )? '}'
UseMember ::= UseRest | 'self' ( 'as' UseName )?
UseName ::= IDENTIFIER | '_'

Constant ::= 'const' IDENTIFIER ':' Type '=' Expression ';'
TypeAlias ::= 'type' IDENTIFIER TypeParams? '=' Type ';'
```

### Functions

<!-- i18n:skip -->

```ebnf
Function ::= FunctionSignature Block
FunctionSignature ::= 'fn' IDENTIFIER GenericParams? '(' Params? ')'
                      ( '->' ReturnType )? WhereClause?
Params ::= ( SelfParam | Param ) ( ',' Param )* ','?
SelfParam ::= ( '&' 'mut'? | 'mut' )? 'self'
Param ::= BindingPattern ':' Type ( '=' Expression )?
        | ( 'mut'? IDENTIFIER | '_' ) ':' '...' Type
ReturnType ::= '!' | Type

GenericParams ::= '<' ( GenericParam ( ',' GenericParam )* ','? )? '>'
GenericParam ::= IDENTIFIER ( ':' Bounds )?
WhereClause ::= 'where' ( WhereBound ( ',' WhereBound )* ','? )?
WhereBound ::= Type ':' Bounds
Bounds ::= Bound ( '+' Bound )*
Bound ::= Path BoundArgs?
BoundArgs ::= '<' ( Type ( ',' Type )* ( ',' AssociatedArg )*
                  | AssociatedArg ( ',' AssociatedArg )* ) ','? '>'
AssociatedArg ::= IDENTIFIER '=' Type
```

### Structs, enums and traits

<!-- i18n:skip -->

```ebnf
Struct ::= 'struct' IDENTIFIER TypeParams?
           ( '{' Fields? '}' | '(' Visibility? Type ','? ')' ';' )
Fields ::= Field ( ',' Field )* ','?
Field ::= Visibility? IDENTIFIER ':' Type
Enum ::= 'enum' IDENTIFIER TypeParams? '{' ( Variant ( ',' Variant )* ','? )? '}'
Variant ::= ( '#' '[' 'default' ']' )? IDENTIFIER VariantValue?
VariantValue ::= '=' '-'? INTEGER
               | '(' ( Type ( ',' Type )* ','? )? ')'
               | '{' ( VariantField ( ',' VariantField )* ','? )? '}'
VariantField ::= IDENTIFIER ':' Type

Trait ::= 'trait' IDENTIFIER TraitParams? ( ':' TraitName ( '+' TraitName )* )?
          '{' TraitItem* '}'
TypeParams ::= '<' ( IDENTIFIER ( ',' IDENTIFIER )* ','? )? '>'

TraitParams ::= '<' ( TraitParam ( ',' TraitParam )* ','? )? '>'
TraitParam ::= IDENTIFIER ( '=' Type )?
TraitItem ::= 'type' IDENTIFIER ';'
            | FunctionSignature ( Block | ';' )
TraitName ::= Path GenericArgs?

Implementation ::= 'impl' GenericParams? Path GenericArgs? WhereClause?
                   '{' ImplItem* '}'
                 | 'impl' GenericParams? TraitName 'for' TypeWithoutSend WhereClause?
                   '{' TraitImplItem* '}'
ImplItem ::= Visibility? ( Function | Constant )
TraitImplItem ::= 'type' IDENTIFIER '=' Type ';'
                | Function
```

### External dlls

These are the declarations of the types in [external dlls](foreign-function-interface.md).

<!-- i18n:skip -->

```ebnf
ExternBlock ::= 'extern' '{' ExternItem* '}'
ExternItem ::= Visibility? ( Use | ExternModule | Class | Struct | Enum
                           | ExternFunction )
             | ExternImplementation
ExternModule ::= 'mod' IDENTIFIER ( ';' | '{' ExternItem* '}' )
Class ::= 'class' IDENTIFIER ( ':' TypeWithoutSend )? '{' ClassItem* Field? '}'
ClassItem ::= Field ','
            | ( Class | ExternImplementation ) ','?
ExternImplementation ::= 'impl' Path '{' ( Visibility? ExternFunction )* '}'
ExternFunction ::= 'fn' ( IDENTIFIER | '.' 'ctor' ) '(' Params? ')'
                   ( '->' ReturnType )? Block
```

## Statements

The last expression in a block without `;` is the value of the block.

<!-- i18n:skip -->

```ebnf
Block ::= '{' Statement* ( ExpressionWithoutBlock | Jump )? '}'
Statement ::= ';'
            | LocalItem
            | Let
            | Jump ';'
            | ExpressionWithBlock ';'?
            | ExpressionWithoutBlock ';'
LocalItem ::= Use
            | Attribute* ( Constant | TypeAlias | Function | Struct | Enum | Trait
                         | Implementation )
Let ::= 'let' BindingPattern ( ':' Type )? '=' Expression ( 'else' Block )? ';'
      | 'let' ( 'mut'? IDENTIFIER | '_' ) ( ':' Type )? ';'
Jump ::= 'return' Expression?
       | 'break' LABEL? Expression?
       | 'continue' LABEL?

ExpressionWithoutBlock ::= Expression
```

`ExpressionWithoutBlock` is an `Expression` that does not start with an [`ExpressionWithBlock`](#blocks), unless `.` or `?` follows it. So `{ 1 } - 2` at the beginning of a statement is `{ 1 }` and `-2`, which are not calculated together, but `match a { .. }.len()` is one expression.

## Expressions

The operators are listed from the weakest to the strongest. `a + b * c` is `a + (b * c)`, because `Product` is a part of `Sum`. The operators in the same rule are applied from the left: `a - b - c` is `(a - b) - c`.

<!-- i18n:skip -->

```ebnf
Expression ::= Closure | Assignment
Closure ::= ( '||' | '|' ( ClosureParam ( ',' ClosureParam )* ','? )? '|' )
            ( Expression | '->' ReturnType Block )
ClosureParam ::= BindingPattern ( ':' Type )?

Assignment ::= Range ( AssignmentOperator Expression )?
             | Targets '=' Expression
AssignmentOperator ::= '=' | '+=' | '-=' | '*=' | '/=' | '%='
                     | '&=' | '|=' | '^=' | '<<=' | '>>='
Targets ::= '(' ( '..' | Target ',' ( Target ( ',' Target )* ','? )? )? ')'
          | '[' ( Target ( ',' Target )* ','? )? ']'
Target ::= '_' | '..' | Targets | Range

Range ::= Or ( ( '..<' | '..<=' ) Or )?
Or ::= And ( '||' And )*
And ::= Equality ( '&&' Equality )*
Equality ::= Comparison ( ( '==' | '!=' ) Comparison )*
Comparison ::= BitOr ( ( '<' | '<=' | '>' | '>=' ) BitOr )*
BitOr ::= BitXor ( '|' BitXor )*
BitXor ::= BitAnd ( '^' BitAnd )*
BitAnd ::= Shift ( '&' Shift )*
Shift ::= Sum ( ( '<<' | '>>' ) Sum )*
Sum ::= Product ( ( '+' | '-' ) Product )*
Product ::= Cast ( ( '*' | '/' | '%' ) Cast )*
Cast ::= Unary ( 'as' TypeWithoutSend )*
Unary ::= ( '-' | '!' | '*' | ( '&' | '&&' ) 'mut'? ) Unary
        | Postfix
Postfix ::= Primary ( Call | Member | Index | '?' )*
Call ::= '(' Args? ')'
Member ::= '.' ( TUPLE_INDEX | IDENTIFIER ( ( '::' GenericArgs )? Call )? )
Index ::= '[' ( Expression ( ',' Expression )*
              | Or? '..'
              | ( '..<' | '..<=' ) Or ) ']'
Args ::= Arg ( ',' Arg )* ','?
Arg ::= ( ( IDENTIFIER | KEYWORD ) ':' )? Expression

Primary ::= Literal
          | PathExpression
          | StructExpression
          | BuiltinCall
          | '(' Expressions? ')'
          | '[' Expressions? ']'
          | '[' Expression ';' Expression ']'
          | ExpressionWithBlock
Expressions ::= Expression ( ',' Expression )* ','?
Literal ::= Number | CHAR | BYTE | STRING | 'true' | 'false'
Number ::= INTEGER ( INTEGER_TYPE | FLOAT_TYPE )?
         | FLOAT FLOAT_TYPE?
PathExpression ::= PathStart PathEnd?
PathEnd ::= '::' ( GenericArgs | ( GenericArgs '::' )? IDENTIFIER PathEnd? )
PathStart ::= PathPrefix | IDENTIFIER | 'Self' | PrimitiveType '::' IDENTIFIER
StructExpression ::= PathExpression Call? '{' FieldValues? '}'
FieldValues ::= FieldValue ( ',' FieldValue )* ( ',' ( '..' Expression )? )?
              | '..' Expression
FieldValue ::= IDENTIFIER ( ':' Expression )?
BuiltinCall ::= BuiltinName '!' '(' Expressions? ')'
              | 'matches' '!' '(' Expression ',' Pattern ( 'if' Expression )? ','? ')'
BuiltinName ::= 'assert' | 'assert_eq' | 'assert_ne' | 'dbg' | 'eprint' | 'eprintln'
              | 'format' | 'include_bytes' | 'include_dir' | 'include_str' | 'panic'
              | 'print' | 'println' | 'read_line'
```

There is no space between a number and its type, as in `1u8`.

### Blocks

<!-- i18n:skip -->

```ebnf
ExpressionWithBlock ::= Block | If | Match | Loop
If ::= 'if' Conditions Block ( 'else' ( If | Block ) )?
Conditions ::= HeaderCondition
             | Condition ( '&&' Condition )*
Condition ::= ( 'let' Pattern '=' )? HeaderOperand
Match ::= 'match' HeaderExpression
          '{' ( MatchArm ',' | MatchArmWithBlock ','? )* MatchArm? '}'
MatchArm ::= MatchPattern '=>' ( ExpressionWithoutBlock | Jump )
MatchArmWithBlock ::= MatchPattern '=>' ExpressionWithBlock
MatchPattern ::= Pattern ( 'if' Expression )?
Loop ::= ( LABEL ':' )? ( 'loop' Block
                        | 'while' Conditions Block
                        | 'for' Pattern 'in' HeaderExpression Block )

HeaderExpression ::= Expression
HeaderCondition ::= Or
HeaderOperand ::= Equality
```

In the rules that start with `Header`, a `StructExpression` can be written only in brackets, because its `{` looks like the beginning of the block. For example, write `if p == (Point { x: 1, y: 2 }) { .. }`.

## Patterns

<!-- i18n:skip -->

```ebnf
Pattern ::= '|'? BindingPattern ( '|' BindingPattern )*
BindingPattern ::= '_'
                 | 'mut'? IDENTIFIER ( '@' BindingPattern )?
                 | LiteralPattern
                 | RangePattern
                 | ConstantPath
                 | ConstructorPath '(' PatternFields? ')'
                 | ConstructorPath '{' NamedPatterns? '}'
                 | '(' PatternFields? ')'
                 | '[' ( ListPattern ( ',' ListPattern )* ','? )? ']'
LiteralPattern ::= Literal | '-' Number
RangePattern ::= RangeEnd? ( '..<' | '..<=' ) RangeEnd
               | RangeEnd '..'
RangeEnd ::= LiteralPattern | ConstantPath
ConstantPath ::= UPPER_IDENTIFIER
               | PathStart PathEnd
               | PrimitiveType '::' IDENTIFIER
ConstructorPath ::= IDENTIFIER | 'Self' | ConstantPath
PatternFields ::= ( Pattern | '..' ) ( ',' ( Pattern | '..' ) )* ','?
NamedPatterns ::= NamedPattern ( ',' NamedPattern )* ( ',' '..'? )?
                | '..'
NamedPattern ::= IDENTIFIER ':' Pattern
               | 'mut'? IDENTIFIER
ListPattern ::= Pattern
              | ( 'mut'? IDENTIFIER '@' )? '..'
```

In a `Pattern`, a name that starts with an uppercase letter is a value of an enum or a constant, and the others are new variables.

## Types

<!-- i18n:skip -->

```ebnf
Type ::= TypeWithoutSend
       | ( FunctionType | DynType ) '+' 'Send'
TypeWithoutSend ::= PrimitiveType
                  | '_'
                  | Path GenericArgs?
                  | 'Self' ( '::' IDENTIFIER )?
                  | ( '&' | '&&' ) 'mut'? TypeWithoutSend
                  | FunctionType
                  | DynType
                  | '(' ( Type ( ',' Type )* ','? )? ')'
                  | '[' Type ( ';' Expression )? ']'
PrimitiveType ::= INTEGER_TYPE | FLOAT_TYPE | 'bool' | 'char' | 'string'
FunctionType ::= 'fn' '(' ( FunctionTypeParam ( ',' FunctionTypeParam )* ','? )? ')'
                 ( '->' ( '!' | TypeWithoutSend ) )?
FunctionTypeParam ::= ( IDENTIFIER ':' )? Type
DynType ::= 'dyn' Bound
GenericArgs ::= '<' Type ( ',' Type )* ','? '>'

Path ::= ( PathPrefix | IDENTIFIER ) ( '::' IDENTIFIER )*
PathPrefix ::= 'crate' | ( 'self' | 'super' ) ( '::' 'super' )*
```

## Tokens

The longest possible token is read, except in the following cases:

- `1.max(2)` and `1..<9` start with an `INTEGER`, not with a `FLOAT`.
- The number after `.` is a `TUPLE_INDEX`, as in `t.0.1`.
- `>>` is read as two `>` where a type ends, as in `Vec<Vec<i32>>`.

<!-- i18n:skip -->

```ebnf
IDENTIFIER ::= [A-Za-z_] [A-Za-z0-9_]*
UPPER_IDENTIFIER ::= [A-Z] [A-Za-z0-9_]*
KEYWORD ::= 'as' | 'break' | 'class' | 'continue' | 'crate' | 'dyn' | 'else' | 'enum'
          | 'extern' | 'false' | 'fn' | 'for' | 'if' | 'impl' | 'in' | 'let' | 'loop'
          | 'match' | 'mod' | 'mut' | 'pub' | 'return' | 'self' | 'Self' | 'struct'
          | 'super' | 'trait' | 'true' | 'use' | 'where' | 'while'
LABEL ::= "'" IDENTIFIER
TUPLE_INDEX ::= [0-9]+

INTEGER ::= DIGITS
          | '0x' '_'* [0-9A-Fa-f] [0-9A-Fa-f_]*
          | '0o' '_'* [0-7] [0-7_]*
          | '0b' '_'* [01] [01_]*
FLOAT ::= DIGITS ( '.' ( DIGITS EXPONENT? )? | EXPONENT )
DIGITS ::= [0-9] [0-9_]*
EXPONENT ::= [eE] [+-]? DIGITS
INTEGER_TYPE ::= 'i8' | 'i16' | 'i32' | 'i64' | 'u8' | 'u16' | 'u32' | 'u64'
FLOAT_TYPE ::= 'f32' | 'f64'

CHAR ::= "'" ( [^'\#xA#xD] | ESCAPE ) "'"
BYTE ::= 'b' CHAR
STRING ::= '"' ( [^"\] | ESCAPE | LINE_CONTINUATION )* '"'
         | 'r' RAW_STRING
RAW_STRING ::= '"' [^"]* '"'
             | '#' ( '"' [#x0-#x10FFFF]* '"' | RAW_STRING ) '#'
ESCAPE ::= '\' ( [nrt0\'"] | 'x' [0-7] [0-9A-Fa-f] | 'u{' [0-9A-Fa-f]+ '}' )
LINE_CONTINUATION ::= '\' #xD? #xA [ #x9#xD#xA]*

COMMENT ::= '//' [^#xA]*
          | BLOCK_COMMENT
BLOCK_COMMENT ::= '/*' ( BLOCK_COMMENT | [#x0-#x10FFFF] )* '*/'
```

- An `IDENTIFIER` is not a `KEYWORD`, a `PrimitiveType` or `_`. The other words in the grammar, such as `type`, `const` and `println`, can be used as names.
- A raw string ends at the first `"` that is followed by the same number of `#` as at the beginning, and a `BLOCK_COMMENT` ends at the first `*/` that does not belong to a comment in it.
- A `CHAR` is a character up to U+FFFF, and a `BYTE` is an ASCII character. The number in `\u{..}` is the code point of a character.
- The spaces between the tokens are the characters that Unicode defines as `White_Space`. The characters that change the direction of the text, such as U+202E, cannot be used even in strings and comments.

## Format strings

The strings passed to `println!`, `format!` and so on contain the following. `{{` and `}}` are shown as `{` and `}`.

<!-- i18n:skip -->

```ebnf
FORMAT_STRING ::= ( [^{}] | '{{' | '}}' | PLACEHOLDER )*
PLACEHOLDER ::= '{' ( FORMAT_ARG | Expression )? ( ':' FORMAT_SPEC )? '}'
FORMAT_ARG ::= [0-9]+ | IDENTIFIER | 'self'
FORMAT_SPEC ::= FORMAT_ALIGN? '+'? '0'* FORMAT_SIZE
              | FORMAT_ALIGN? '+'? '#'? '0'* FORMAT_SIZE [xXob]
              | FORMAT_ALIGN? '#'? FORMAT_SIZE '?'
FORMAT_ALIGN ::= [#x0-#x7C#x7E-#xFFFF]? [<^>]
FORMAT_SIZE ::= FORMAT_WIDTH? ( '.' ( [0-9]+ | FORMAT_ARG '$' ) )?
FORMAT_WIDTH ::= [1-9] [0-9]* '$'? | '0$' | ( IDENTIFIER | 'self' ) '$'
```

- Spaces can be written around `FORMAT_ARG` and `Expression`, and before `}`.
- An `Expression` cannot contain strings, closures, assignments, `?` or `{`, except for a `CHAR` such as `'{'`. The only keywords in it are `as`, `crate`, `false`, `mut`, `self`, `Self`, `super` and `true`.
- The numbers of the width and the precision are at most 65535.
