calc: lex.yy.c y.tab.c
	gcc lex.yy.c y.tab.c -o calc -lm

y.tab.c y.tab.h: calc.y
	yacc -d calc.y

lex.yy.c: calc.l y.tab.h
	lex calc.l

test: calc
	bash run_tests.sh

clean:
	rm -f lex.yy.c y.tab.c y.tab.h calc actual.txt
