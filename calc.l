%{
/* calc.l - Lexical analyzer for the Scientific Calculator (Lex/Flex) */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <math.h>
#include "y.tab.h"

void yyerror(const char *msg);

/* If the input ends without a newline, supply one so the last line is parsed */
static int need_nl = 0;
#define YY_USER_ACTION need_nl = (yytext[0] != '\n');

/* prev_ends = 1 when the previous token ended an operand (number, ')', ']', '!',
   variable, constant, ans). Then 2pi, 3(4+5), 2sin(30), 2x get an implicit '*'.
   prev_var = 1 when that operand was a plain name: "f(" is a call, not f*( ). */
static int prev_ends = 0, prev_var = 0;
#define SET(e, v)       do { prev_ends = (e); prev_var = (v); } while (0)
#define IMPLICIT_MUL()  do { if (prev_ends) { SET(0,0); yyless(0); return '*'; } } while (0)
#define PAREN_MUL()     do { if (prev_ends && !prev_var) { SET(0,0); yyless(0); return '*'; } } while (0)
%}

%option noyywrap

DIGIT    [0-9]
NUMBER   ({DIGIT}+\.?{DIGIT}*|\.{DIGIT}+)([eE][-+]?{DIGIT}+)?
HEXNUM   0[xX][0-9a-fA-F]+
BINNUM   0[bB][01]+
OCTNUM   0[oO][0-7]+
ID       [A-Za-z_][A-Za-z_0-9]*

FUNCNAME (sin|cos|tan|sec|csc|cot|asin|acos|atan|sinh|cosh|tanh|asinh|acosh|atanh|sqrt|cbrt|exp|ln|log|log2|abs|floor|ceil|round|trunc|sign|fact|gamma|todeg|torad|re|im|arg|conj|not|pow|mod|atan2|hypot|logb|root|ncr|npr|gcd|lcm|and|or|xor|shl|shr|max|min|sum|sumsq|count|mean|median|var|varp|stdev|stdevp|normpdf|normcdf|quad|cubic|roots|linreg|fromdms|det|inv|transpose|trace|identity|linsolve|rank|eig|dot|cross|norm|rows|cols|if|solve|deriv|integral|sigma|prod)

%%

[ \t\r]+        { /* ignore whitespace */ }

{HEXNUM}        { yylval.dval = (double)strtoull(yytext + 2, NULL, 16); SET(1,0); return NUMBER; }
{BINNUM}        { yylval.dval = (double)strtoull(yytext + 2, NULL, 2);  SET(1,0); return NUMBER; }
{OCTNUM}        { yylval.dval = (double)strtoull(yytext + 2, NULL, 8);  SET(1,0); return NUMBER; }
{NUMBER}        { yylval.dval = strtod(yytext, NULL); SET(1,0); return NUMBER; }

"pi"            { IMPLICIT_MUL(); yylval.dval = M_PI; SET(1,0); return NUMBER; }
"e"             { IMPLICIT_MUL(); yylval.dval = M_E;  SET(1,0); return NUMBER; }
"rand"          { IMPLICIT_MUL(); yylval.dval = rand() / (RAND_MAX + 1.0); SET(1,0); return NUMBER; }
"ans"           { IMPLICIT_MUL(); SET(1,0); return ANS; }
"mr"            { IMPLICIT_MUL(); SET(1,0); return MEMR; }

"deg"           { SET(0,0); return DEG; }
"rad"           { SET(0,0); return RAD; }
"help"|"?"      { SET(0,0); return HELP; }
"vars"          { SET(0,0); return VARS; }
"clear"         { SET(0,0); return CLEAR; }
"quit"|"exit"   { SET(0,0); return QUIT; }
"mc"            { SET(0,0); return MC; }
"mplus"         { SET(0,0); return MPLUS; }
"mminus"        { SET(0,0); return MMINUS; }

"hex"|"bin"|"oct"|"frac"|"dms" {
                  yylval.sval = strdup(yytext); SET(0,0); return DISPFN; }

{FUNCNAME}      { IMPLICIT_MUL(); yylval.sval = strdup(yytext); SET(0,0); return FUNC; }

{ID}            { IMPLICIT_MUL(); yylval.sval = strdup(yytext); SET(1,1); return VAR; }

"**"            { SET(0,0); return '^'; }
"<="            { SET(0,0); return LE; }
">="            { SET(0,0); return GE; }
"=="            { SET(0,0); return EQ; }
"!="            { SET(0,0); return NE; }
"("|"["         { PAREN_MUL(); SET(0,0); return yytext[0]; }
[-+*/%^!),=;<>\]\n] { SET(yytext[0] == ')' || yytext[0] == ']' || yytext[0] == '!', 0); return yytext[0]; }

<<EOF>>         { if (need_nl) { need_nl = 0; return '\n'; } return 0; }

.               {
                  char m[64];
                  unsigned char c = (unsigned char)yytext[0];
                  if (c > 127)
                      snprintf(m, sizeof m, "invalid (non-ASCII) character");
                  else if (c < 32 || c == 127)
                      snprintf(m, sizeof m, "invalid control character (code %d)", c);
                  else
                      snprintf(m, sizeof m, "invalid character '%s'", yytext);
                  yyerror(m);
                  SET(0,0);
                  return INVALID;
                }

%%
