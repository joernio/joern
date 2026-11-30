grammar Semantics;

taintSemantics: NEWLINE* singleSemantic* EOF;
singleSemantic: methodName mapping* NEWLINE*;
methodName : QUOTE name QUOTE;
name : ~(NEWLINE|QUOTE)*?;

mapping: PASSTHROUGH | (src '->' dst);
argName: QUOTE name QUOTE;
argIdx: NUMBER;
src: argIdx (argName)?;
dst: argIdx (argName)?;

// Keywords

PASSTHROUGH: 'PASSTHROUGH';

// Lexing

QUOTE : '"';
NUMBER: [-]?[0-9]+;
NEWLINE          : '\r'? '\n';
LINE_COMMENT : '#' .*? ('\n'|EOF)	-> channel(HIDDEN) ;
// Must not contain '\n': line breaks are significant and terminate a mapping list (see NEWLINE).
// Otherwise a line break followed by more whitespace is lexed as a single skipped token, and the method name of the
// next entry is parsed as the argument name of the previous mapping.
WHITESPACE : [ \r\t\u000C]+ -> skip;
OTHER: .;
