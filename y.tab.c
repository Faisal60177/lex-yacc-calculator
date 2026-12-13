/* A Bison parser, made by GNU Bison 3.8.2.  */

/* Bison implementation for Yacc-like parsers in C

   Copyright (C) 1984, 1989-1990, 2000-2015, 2018-2021 Free Software Foundation,
   Inc.

   This program is free software: you can redistribute it and/or modify
   it under the terms of the GNU General Public License as published by
   the Free Software Foundation, either version 3 of the License, or
   (at your option) any later version.

   This program is distributed in the hope that it will be useful,
   but WITHOUT ANY WARRANTY; without even the implied warranty of
   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
   GNU General Public License for more details.

   You should have received a copy of the GNU General Public License
   along with this program.  If not, see <https://www.gnu.org/licenses/>.  */

/* As a special exception, you may create a larger work that contains
   part or all of the Bison parser skeleton and distribute that work
   under terms of your choice, so long as that work isn't itself a
   parser generator using the skeleton or a modified version thereof
   as a parser skeleton.  Alternatively, if you modify or redistribute
   the parser skeleton itself, you may (at your option) remove this
   special exception, which will cause the skeleton and the resulting
   Bison output files to be licensed under the GNU General Public
   License without this special exception.

   This special exception was added by the Free Software Foundation in
   version 2.2 of Bison.  */

/* C LALR(1) parser skeleton written by Richard Stallman, by
   simplifying the original so-called "semantic" parser.  */

/* DO NOT RELY ON FEATURES THAT ARE NOT DOCUMENTED in the manual,
   especially those whose name start with YY_ or yy_.  They are
   private implementation details that can be changed or removed.  */

/* All symbols defined below should begin with yy or YY, to avoid
   infringing on user name space.  This should be done even for local
   variables, as they might otherwise be expanded by user macros.
   There are some unavoidable exceptions within include files to
   define necessary library symbols; they are noted "INFRINGES ON
   USER NAME SPACE" below.  */

/* Identify Bison output, and Bison version.  */
#define YYBISON 30802

/* Bison version string.  */
#define YYBISON_VERSION "3.8.2"

/* Skeleton name.  */
#define YYSKELETON_NAME "yacc.c"

/* Pure parsers.  */
#define YYPURE 0

/* Push parsers.  */
#define YYPUSH 0

/* Pull parsers.  */
#define YYPULL 1




/* First part of user prologue.  */
#line 1 "calc.y"

/* calc.y - Parser and evaluator for the Scientific Calculator (Yacc/Bison)
 *
 * The grammar builds an abstract syntax tree (AST); the tree is then evaluated.
 * Values are complex numbers or matrices of complex numbers.
 */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <math.h>
#include <complex.h>
#include <setjmp.h>
#include <stdarg.h>
#include <unistd.h>
#include <time.h>

typedef double complex cplx;

/* ---------------- value types ---------------- */
typedef struct Mat { int r, c; cplx *a; } Mat;
typedef struct Val { int type; cplx z; Mat *m; } Val;      /* type 0 = number, 1 = matrix */

/* ---------------- syntax tree ---------------- */
enum { N_NUM, N_VAR, N_ANS, N_MEM, N_BIN, N_NEG, N_FACT, N_CALL, N_UCALL, N_MAT };
#define OP_LE 1001
#define OP_GE 1002
#define OP_EQ 1003
#define OP_NE 1004

typedef struct Node {
    int kind, op;
    cplx num;
    char *name;
    struct Node *a, *b;
    struct Node **args;
    int nargs, rows, cols;
} Node;
typedef struct NodeList { Node **v; int n, cap; } NodeList;
typedef struct MatB { NodeList *el; int rows, cols; } MatB;

int  yylex(void);
void yyerror(const char *msg);

static int    deg_mode = 0;        /* 0 = radians, 1 = degrees */
static int    interactive = 0, err_reported = 0, depth = 0;
static Val    last_ans;
static cplx   memory = 0;
static jmp_buf jb;
static char   errbuf[256];

static void rt_error(const char *fmt, ...) __attribute__((noreturn));
static void rt_error(const char *fmt, ...) {
    va_list ap;
    va_start(ap, fmt);
    vsnprintf(errbuf, sizeof errbuf, fmt, ap);
    va_end(ap);
    longjmp(jb, 1);
}

static Val sv(cplx z) { Val v; v.type = 0; v.z = z; v.m = NULL; return v; }
static Val mv(Mat *m) { Val v; v.type = 1; v.z = 0; v.m = m; return v; }
static Mat *mat_new(int r, int c) {
    Mat *m = malloc(sizeof *m);
    m->r = r; m->c = c;
    m->a = calloc((size_t)r * c, sizeof(cplx));
    return m;
}
#define MA(m, i, j) ((m)->a[(i) * (m)->c + (j)])
#define MAXDIM 20

static cplx chk(cplx z) {
    if (!isfinite(creal(z)) || !isfinite(cimag(z))) rt_error("result is undefined or too large");
    return z;
}
static double need_real(cplx z, const char *what) {
    if (cimag(z) != 0) rt_error("%s needs a real number", what);
    return creal(z);
}
static cplx need_num(Val v, const char *what) {
    if (v.type != 0) rt_error("%s needs a number, not a matrix", what);
    return v.z;
}
static void need_args(const char *f, int n, int k) {
    if (n != k) rt_error("%s needs %d argument%s", f, k, k == 1 ? "" : "s");
}
static long long to_ll(double x, const char *f) {
    if (x != floor(x) || fabs(x) > 9e15) rt_error("%s needs integers (|n| <= 9e15)", f);
    return (long long)x;
}

/* ---------------- AST builders ---------------- */
static Node *newnode(int kind) { Node *n = calloc(1, sizeof *n); n->kind = kind; return n; }
static Node *mk_num(double d) { Node *n = newnode(N_NUM); n->num = d; return n; }
static Node *mk_var(char *s)  { Node *n = newnode(N_VAR); n->name = s; return n; }
static Node *mk_bin(int op, Node *a, Node *b) { Node *n = newnode(N_BIN); n->op = op; n->a = a; n->b = b; return n; }
static Node *mk_un(int kind, Node *a) { Node *n = newnode(kind); n->a = a; return n; }
static NodeList *nl_new(Node *x) {
    NodeList *l = malloc(sizeof *l);
    l->cap = 8; l->n = 0; l->v = malloc(l->cap * sizeof(Node *));
    l->v[l->n++] = x;
    return l;
}
static NodeList *nl_add(NodeList *l, Node *x) {
    if (l->n == l->cap) { l->cap *= 2; l->v = realloc(l->v, l->cap * sizeof(Node *)); }
    l->v[l->n++] = x;
    return l;
}
static Node *mk_call(int kind, char *name, NodeList *l) {
    Node *n = newnode(kind);
    n->name = name; n->args = l->v; n->nargs = l->n;
    return n;
}
static Node *mk_matrix(MatB *mb) {
    Node *n = newnode(N_MAT);
    n->args = mb->el->v; n->nargs = mb->el->n; n->rows = mb->rows; n->cols = mb->cols;
    return n;
}

/* ---------------- variables, locals, user functions ---------------- */
#define MAXVARS 128
#define MAXLOC  512
static struct { char name[32]; Val v; } vars[MAXVARS], loc[MAXLOC];
static int nvars = 0, nloc = 0;

typedef struct { char name[32]; int np; char par[8][32]; Node *body; } UFunc;
static UFunc ufuncs[64];
static int nuf = 0;

static void push_local(const char *name, Val v) {
    if (nloc >= MAXLOC) rt_error("too many nested calls");
    strncpy(loc[nloc].name, name, 31); loc[nloc].name[31] = 0;
    loc[nloc].v = v;
    nloc++;
}
static int find_var(const char *name, Val *out) {
    for (int i = nloc - 1; i >= 0; i--)
        if (!strcmp(loc[i].name, name)) { *out = loc[i].v; return 1; }
    for (int i = 0; i < nvars; i++)
        if (!strcmp(vars[i].name, name)) { *out = vars[i].v; return 1; }
    return 0;
}
static int set_var(const char *name, Val v) {
    for (int i = 0; i < nvars; i++)
        if (!strcmp(vars[i].name, name)) { vars[i].v = v; return 1; }
    if (nvars >= MAXVARS || strlen(name) >= 32) return 0;
    strcpy(vars[nvars].name, name);
    vars[nvars++].v = v;
    return 1;
}
static UFunc *find_ufunc(const char *name) {
    for (int i = 0; i < nuf; i++) if (!strcmp(ufuncs[i].name, name)) return &ufuncs[i];
    return NULL;
}

/* ---------------- number formatting ---------------- */
static double round_sig(double x, int d) {
    char b[64];
    snprintf(b, sizeof b, "%.*g", d, x);
    return strtod(b, NULL);
}

static void fmt_cplx(char *out, size_t n, cplx z, double scale) {
    double re = creal(z), im = cimag(z);
    double thr = 1e-12 * (scale > 0 ? scale : hypot(re, im));
    if (fabs(im) <= thr) im = 0;
    if (fabs(re) <= thr) re = 0;
    re += 0.0; im += 0.0;                       /* turn -0 into 0 */
    if (im == 0) { snprintf(out, n, "%.12g", re); return; }
    char ms[40], rs[40];
    snprintf(ms, sizeof ms, "%.12g", fabs(im));
    int unit = !strcmp(ms, "1");
    if (re == 0) {
        snprintf(out, n, "%s%si", im < 0 ? "-" : "", unit ? "" : ms);
    } else {
        snprintf(rs, sizeof rs, "%.12g", re);
        snprintf(out, n, "%s%s%si", rs, im < 0 ? "-" : "+", unit ? "" : ms);
    }
}

static void val_to_str(char *buf, size_t n, Val v) {
    if (v.type == 0) { fmt_cplx(buf, n, v.z, 0); return; }
    Mat *m = v.m;
    double scale = 0;
    for (int i = 0; i < m->r * m->c; i++) if (cabs(m->a[i]) > scale) scale = cabs(m->a[i]);
    size_t len = 0;
    buf[len++] = '[';
    for (int i = 0; i < m->r; i++) {
        for (int j = 0; j < m->c; j++) {
            char t[96];
            fmt_cplx(t, sizeof t, MA(m, i, j), scale > 0 ? scale : 1);
            len += snprintf(buf + len, n - len, "%s%s", t, j + 1 < m->c ? ", " : "");
        }
        if (i + 1 < m->r) len += snprintf(buf + len, n - len, "; ");
    }
    snprintf(buf + len, n - len, "]");
}

/* ---------------- matrix algorithms ---------------- */
static Mat *mat_copy(Mat *A) {
    Mat *m = mat_new(A->r, A->c);
    memcpy(m->a, A->a, (size_t)A->r * A->c * sizeof(cplx));
    return m;
}
static Mat *mat_ident(int n) {
    Mat *m = mat_new(n, n);
    for (int i = 0; i < n; i++) MA(m, i, i) = 1;
    return m;
}
static double mat_scale(Mat *A) {
    double s = 0;
    for (int i = 0; i < A->r * A->c; i++) if (cabs(A->a[i]) > s) s = cabs(A->a[i]);
    return s;
}
static Mat *mat_mul(Mat *A, Mat *B) {
    if (A->c != B->r) rt_error("matrix dimensions do not match for multiplication");
    Mat *m = mat_new(A->r, B->c);
    for (int i = 0; i < A->r; i++)
        for (int j = 0; j < B->c; j++) {
            cplx s = 0;
            for (int k = 0; k < A->c; k++) s += MA(A, i, k) * MA(B, k, j);
            MA(m, i, j) = s;
        }
    return m;
}
static void swap_rows(Mat *M, int a, int b) {
    for (int j = 0; j < M->c; j++) { cplx t = MA(M, a, j); MA(M, a, j) = MA(M, b, j); MA(M, b, j) = t; }
}
static cplx mat_det(Mat *A) {
    if (A->r != A->c) rt_error("determinant needs a square matrix");
    int n = A->r;
    Mat *a = mat_copy(A);
    double scale = mat_scale(a);
    cplx det = 1;
    for (int col = 0; col < n; col++) {
        int p = col;
        for (int r = col + 1; r < n; r++) if (cabs(MA(a, r, col)) > cabs(MA(a, p, col))) p = r;
        if (cabs(MA(a, p, col)) <= 1e-13 * scale || scale == 0) return 0;
        if (p != col) { swap_rows(a, p, col); det = -det; }
        det *= MA(a, col, col);
        for (int r = col + 1; r < n; r++) {
            cplx f = MA(a, r, col) / MA(a, col, col);
            for (int j = col; j < n; j++) MA(a, r, j) -= f * MA(a, col, j);
        }
    }
    return det;
}
static Mat *mat_inv(Mat *A) {
    if (A->r != A->c) rt_error("inverse needs a square matrix");
    int n = A->r;
    Mat *a = mat_copy(A), *b = mat_ident(n);
    double scale = mat_scale(a);
    for (int col = 0; col < n; col++) {
        int p = col;
        for (int r = col + 1; r < n; r++) if (cabs(MA(a, r, col)) > cabs(MA(a, p, col))) p = r;
        if (cabs(MA(a, p, col)) <= 1e-13 * scale || scale == 0) rt_error("matrix is singular (no inverse)");
        swap_rows(a, p, col); swap_rows(b, p, col);
        cplx d = MA(a, col, col);
        for (int j = 0; j < n; j++) { MA(a, col, j) /= d; MA(b, col, j) /= d; }
        for (int r = 0; r < n; r++) {
            if (r == col) continue;
            cplx f = MA(a, r, col);
            if (f == 0) continue;
            for (int j = 0; j < n; j++) { MA(a, r, j) -= f * MA(a, col, j); MA(b, r, j) -= f * MA(b, col, j); }
        }
    }
    return b;
}
static int mat_rank(Mat *A) {
    Mat *a = mat_copy(A);
    double scale = mat_scale(a);
    int rank = 0;
    for (int col = 0; col < a->c && rank < a->r; col++) {
        int p = rank;
        for (int r = rank + 1; r < a->r; r++) if (cabs(MA(a, r, col)) > cabs(MA(a, p, col))) p = r;
        if (cabs(MA(a, p, col)) <= 1e-10 * scale || scale == 0) continue;
        swap_rows(a, p, rank);
        for (int r = rank + 1; r < a->r; r++) {
            cplx f = MA(a, r, col) / MA(a, rank, col);
            for (int j = col; j < a->c; j++) MA(a, r, j) -= f * MA(a, rank, j);
        }
        rank++;
    }
    return rank;
}
static Mat *mat_pow(Mat *A, long long n) {
    if (A->r != A->c) rt_error("matrix power needs a square matrix");
    if (n < 0) { A = mat_inv(A); n = -n; }
    if (n > 1000000) rt_error("exponent too large");
    Mat *result = mat_ident(A->r), *base = mat_copy(A);
    while (n > 0) {
        if (n & 1) result = mat_mul(result, base);
        base = mat_mul(base, base);
        n >>= 1;
    }
    return result;
}

/* ---------------- polynomial roots (Durand-Kerner + Newton polish) ---------------- */
static cplx horner(cplx *p, int deg, cplx x) {
    cplx r = p[0];
    for (int i = 1; i <= deg; i++) r = r * x + p[i];
    return r;
}
static int cmp_roots(const void *pa, const void *pb) {
    cplx a = *(const cplx *)pa, b = *(const cplx *)pb;
    double ra = creal(a), rb = creal(b);
    if (fabs(ra - rb) > 1e-9 * (1 + fabs(ra) + fabs(rb))) return ra < rb ? -1 : 1;
    double ia = cimag(a), ib = cimag(b);
    return ia < ib ? -1 : (ia > ib ? 1 : 0);
}
static void poly_roots(cplx *c, int deg, cplx *z) {
    cplx p[32], dp[32];
    int allreal = 1;
    for (int i = 0; i <= deg; i++) { p[i] = c[i] / c[0]; if (cimag(c[i]) != 0) allreal = 0; }
    double R = 0;
    for (int i = 1; i <= deg; i++) if (cabs(p[i]) > R) R = cabs(p[i]);
    R += 1;
    for (int k = 0; k < deg; k++) z[k] = 0.5 * R * cexp(I * (2 * M_PI * k / deg + 0.7));
    for (int it = 0; it < 2000; it++) {
        double maxd = 0;
        for (int k = 0; k < deg; k++) {
            cplx den = 1;
            for (int j = 0; j < deg; j++) if (j != k) den *= (z[k] - z[j]);
            if (den == 0) den = 1e-12;
            cplx d = horner(p, deg, z[k]) / den;
            z[k] -= d;
            if (cabs(d) > maxd) maxd = cabs(d);
        }
        if (maxd < 1e-15 * R) break;
    }
    for (int i = 0; i < deg; i++) dp[i] = p[i] * (deg - i);
    for (int k = 0; k < deg; k++)
        for (int it = 0; it < 6; it++) {
            cplx d = horner(dp, deg - 1, z[k]);
            if (d == 0) break;
            cplx step = horner(p, deg, z[k]) / d;
            if (cabs(step) > 1e-6) break;
            z[k] -= step;
        }
    if (allreal)
        for (int k = 0; k < deg; k++)
            if (fabs(cimag(z[k])) < 1e-9 * (1 + cabs(z[k]))) z[k] = creal(z[k]);
    qsort(z, deg, sizeof(cplx), cmp_roots);
}
static Val roots_val(cplx *c, int deg) {
    cplx z[32];
    if (cabs(c[0]) == 0) rt_error("the leading coefficient must not be zero");
    poly_roots(c, deg, z);
    Mat *m = mat_new(deg, 1);
    for (int i = 0; i < deg; i++) MA(m, i, 0) = z[i];
    return mv(m);
}

/* eigenvalues: characteristic polynomial (Faddeev-LeVerrier) then its roots */
static Val mat_eig(Mat *A) {
    if (A->r != A->c) rt_error("eig needs a square matrix");
    int n = A->r;
    if (n > 8) rt_error("eig supports matrices up to 8 x 8");
    cplx c[10];                       /* c[k] = coefficient of lambda^k */
    c[n] = 1;
    Mat *M = mat_new(n, n);
    for (int k = 1; k <= n; k++) {
        Mat *AM = mat_mul(A, M);
        for (int i = 0; i < n; i++) MA(AM, i, i) += c[n - k + 1];
        M = AM;
        Mat *T = mat_mul(A, M);
        cplx tr = 0;
        for (int i = 0; i < n; i++) tr += MA(T, i, i);
        c[n - k] = -tr / k;
    }
    cplx hi[10];
    for (int i = 0; i <= n; i++) hi[i] = c[n - i];
    return roots_val(hi, n);
}

/* ---------------- scalar math ---------------- */
static double trad(double x) { return deg_mode ? x * M_PI / 180.0 : x; }
static double frad(double x) { return deg_mode ? x * 180.0 / M_PI : x; }
static cplx   trz(cplx z)    { return deg_mode ? z * (M_PI / 180.0) : z; }
static cplx   frz(cplx z)    { return deg_mode ? z * (180.0 / M_PI) : z; }
static double clean(double x) { return fabs(x) < 1e-12 ? 0.0 : x; }
static int    is_int(double x) { return x == floor(x); }

static double factorial(double x) {
    if (x < 0 || !is_int(x)) rt_error("factorial needs a non-negative integer");
    if (x > 170) rt_error("factorial too large (n > 170)");
    double r = 1;
    for (int i = 2; i <= (int)x; i++) r *= i;
    return r;
}

static cplx zlog(cplx x) {                         /* natural log, complex-aware */
    if (cimag(x) == 0) {
        double r = creal(x);
        if (r > 0) return log(r);
        if (r == 0) rt_error("logarithm of zero");
        return CMPLX(log(-r), M_PI);
    }
    return clog(x);
}
static cplx zpow(cplx a, cplx b) {
    a = CMPLX(creal(a), cimag(a) + 0.0);               /* -0 -> +0 so branch cuts are consistent */
    b = CMPLX(creal(b), cimag(b) + 0.0);
    if (cimag(a) != 0 && cimag(b) == 0 && creal(b) == floor(creal(b)) && fabs(creal(b)) <= 1024) {
        long long k = (long long)fabs(creal(b));          /* exact repeated multiplication: i^2 = -1 */
        cplx result = 1, base = a;
        while (k > 0) { if (k & 1) result *= base; base *= base; k >>= 1; }
        return chk(creal(b) < 0 ? 1.0 / result : result);
    }
    if (cimag(a) == 0 && cimag(b) == 0) {
        double x = creal(a), y = creal(b);
        if (x == 0 && y < 0) rt_error("division by zero");
        if (x >= 0 || y == floor(y)) return chk(pow(x, y));
    }
    if (a == 0) {
        if (creal(b) > 0) return 0;
        if (b == 0) return 1;
        rt_error("division by zero");
    }
    return chk(cpow(a, b));
}

#define IS(s) (strcmp(f, (s)) == 0)

static cplx scalar1(const char *f, cplx x) {
    x = CMPLX(creal(x), cimag(x) + 0.0);
    int isr = (cimag(x) == 0);
    double r = creal(x);
    if (IS("sin")) return isr ? clean(sin(trad(r))) : chk(csin(trz(x)));
    if (IS("cos")) return isr ? clean(cos(trad(r))) : chk(ccos(trz(x)));
    if (IS("tan")) {
        if (isr) {
            if (fabs(cos(trad(r))) < 1e-12) rt_error("tan is undefined at this angle");
            return clean(tan(trad(r)));
        }
        return chk(ctan(trz(x)));
    }
    if (IS("sec") || IS("csc") || IS("cot")) {
        cplx s, c;
        if (isr) { s = sin(trad(r)); c = cos(trad(r)); }
        else     { s = csin(trz(x)); c = ccos(trz(x)); }
        cplx d = IS("sec") ? c : s;
        if (cabs(d) < 1e-12) rt_error("%s is undefined at this angle", f);
        return chk(IS("sec") ? 1.0 / c : IS("csc") ? 1.0 / s : c / s);
    }
    if (IS("asin")) return (isr && fabs(r) <= 1) ? frad(asin(r)) : chk(frz(casin(x)));
    if (IS("acos")) return (isr && fabs(r) <= 1) ? frad(acos(r)) : chk(frz(cacos(x)));
    if (IS("atan")) return isr ? frad(atan(r)) : chk(frz(catan(x)));
    if (IS("sinh")) return isr ? chk(sinh(r)) : chk(csinh(x));
    if (IS("cosh")) return isr ? chk(cosh(r)) : chk(ccosh(x));
    if (IS("tanh")) return isr ? tanh(r) : chk(ctanh(x));
    if (IS("asinh")) return isr ? asinh(r) : chk(casinh(x));
    if (IS("acosh")) return (isr && r >= 1) ? acosh(r) : chk(cacosh(x));
    if (IS("atanh")) {
        if (isr && fabs(r) == 1) rt_error("atanh is infinite at 1 and -1");
        return (isr && fabs(r) < 1) ? atanh(r) : chk(catanh(x));
    }
    if (IS("sqrt")) {
        if (isr) return r >= 0 ? sqrt(r) : CMPLX(0, sqrt(-r));
        return csqrt(x);
    }
    if (IS("cbrt")) return isr ? cbrt(r) : chk(cpow(x, 1.0 / 3.0));
    if (IS("exp"))  return isr ? chk(exp(r)) : chk(cexp(x));
    if (IS("ln"))   return zlog(x);
    if (IS("log"))  return zlog(x) / M_LN10;
    if (IS("log2")) return zlog(x) / M_LN2;
    if (IS("abs"))  return isr ? fabs(r) : cabs(x);
    if (IS("floor")) return floor(need_real(x, f));
    if (IS("ceil"))  return ceil(need_real(x, f));
    if (IS("round")) return round(need_real(x, f));
    if (IS("trunc")) return trunc(need_real(x, f));
    if (IS("sign")) { double v = need_real(x, f); return v > 0 ? 1 : (v < 0 ? -1 : 0); }
    if (IS("fact")) return factorial(need_real(x, f));
    if (IS("gamma")) {
        double v = need_real(x, f);
        if (v <= 0 && is_int(v)) rt_error("gamma is undefined for 0 and negative integers");
        return chk(tgamma(v));
    }
    if (IS("todeg")) return x * (180.0 / M_PI);
    if (IS("torad")) return x * (M_PI / 180.0);
    if (IS("re"))   return creal(x);
    if (IS("im"))   return cimag(x);
    if (IS("arg"))  return frad(carg(x));
    if (IS("conj")) return conj(x);
    if (IS("not"))  return (double)(~to_ll(need_real(x, f), f));
    rt_error("unknown function '%s'", f);
}

static cplx scalar2(const char *f, cplx a, cplx b) {
    a = CMPLX(creal(a), cimag(a) + 0.0); b = CMPLX(creal(b), cimag(b) + 0.0);
    double x = creal(a), y = creal(b);
    if (IS("pow")) return zpow(a, b);
    if (IS("mod")) {
        need_real(a, f); need_real(b, f);
        if (y == 0) rt_error("division by zero");
        return fmod(x, y);
    }
    if (IS("atan2")) { need_real(a, f); need_real(b, f); return frad(atan2(x, y)); }
    if (IS("hypot")) { need_real(a, f); need_real(b, f); return hypot(x, y); }
    if (IS("logb")) {
        cplx la = zlog(a), lb = zlog(b);
        if (lb == 0) rt_error("invalid logb(x, base)");
        return chk(la / lb);
    }
    if (IS("root")) {
        if (b == 0) rt_error("root index cannot be zero");
        if (cimag(a) == 0 && cimag(b) == 0) {
            if (x >= 0) return pow(x, 1.0 / y);
            if (is_int(y) && fmod(y, 2) != 0) return -pow(-x, 1.0 / y);
        }
        return chk(cpow(a, 1.0 / b));
    }
    if (IS("ncr") || IS("npr")) {
        need_real(a, f); need_real(b, f);
        if (!is_int(x) || !is_int(y) || x < 0 || y < 0 || y > x)
            rt_error("nCr/nPr need integers with 0 <= r <= n");
        int comb = (f[1] == 'c');
        if (comb && y > x - y) y = x - y;
        double r = 1;
        for (int i = 0; i < (int)y; i++) { r *= (x - i); if (comb) r /= (i + 1); }
        return chk(comb ? round(r) : r);
    }
    if (IS("gcd") || IS("lcm")) {
        need_real(a, f); need_real(b, f);
        if (!is_int(x) || !is_int(y) || fabs(x) > 9e15 || fabs(y) > 9e15)
            rt_error("gcd/lcm need integers (|n| <= 9e15)");
        double p = fabs(x), q = fabs(y);
        while (q != 0) { double t = fmod(p, q); p = q; q = t; }
        if (f[0] == 'g') return p;
        return p == 0 ? 0 : fabs(x) / p * fabs(y);
    }
    if (IS("and") || IS("or") || IS("xor")) {
        long long u = to_ll(need_real(a, f), f), v = to_ll(need_real(b, f), f);
        return (double)(IS("and") ? (u & v) : IS("or") ? (u | v) : (u ^ v));
    }
    if (IS("shl") || IS("shr")) {
        double u = need_real(a, f), n = need_real(b, f);
        to_ll(u, f);
        if (!is_int(n) || n < 0 || n > 60) rt_error("shift count must be an integer from 0 to 60");
        return IS("shl") ? chk(u * pow(2, n)) : floor(u / pow(2, n));
    }
    rt_error("unknown function '%s'", f);
}

/* ---------------- operators ---------------- */
static cplx zop(int op, cplx a, cplx b) {
    int re = (cimag(a) == 0 && cimag(b) == 0);
    switch (op) {
    case '+': return chk(a + b);
    case '-': return chk(a - b);
    case '*': return chk(re ? creal(a) * creal(b) : a * b);
    case '/':
        if (b == 0) rt_error("division by zero");
        return chk(re ? creal(a) / creal(b) : a / b);
    case '%':
        need_real(a, "%"); need_real(b, "%");
        if (creal(b) == 0) rt_error("division by zero");
        return fmod(creal(a), creal(b));
    case '^': return zpow(a, b);
    case '<': return need_real(a, "<") < need_real(b, "<");
    case '>': return need_real(a, ">") > need_real(b, ">");
    case OP_LE: return need_real(a, "<=") <= need_real(b, "<=");
    case OP_GE: return need_real(a, ">=") >= need_real(b, ">=");
    case OP_EQ: return a == b;
    case OP_NE: return a != b;
    }
    rt_error("bad operator");
}

static Mat *mat_map(Mat *A, cplx k, int op, int kfirst) {
    Mat *m = mat_new(A->r, A->c);
    for (int i = 0; i < A->r * A->c; i++)
        m->a[i] = kfirst ? zop(op, k, A->a[i]) : zop(op, A->a[i], k);
    return m;
}
static Val binop(int op, Val x, Val y) {
    if (x.type == 0 && y.type == 0) return sv(zop(op, x.z, y.z));
    if (op == '+' || op == '-') {
        if (x.type == 0 || y.type == 0) rt_error("cannot add or subtract a number and a matrix");
        if (x.m->r != y.m->r || x.m->c != y.m->c) rt_error("matrix dimensions do not match");
        Mat *m = mat_new(x.m->r, x.m->c);
        for (int i = 0; i < m->r * m->c; i++) m->a[i] = zop(op, x.m->a[i], y.m->a[i]);
        return mv(m);
    }
    if (op == '*') {
        if (x.type == 1 && y.type == 1) return mv(mat_mul(x.m, y.m));
        if (x.type == 0) return mv(mat_map(y.m, x.z, '*', 1));
        return mv(mat_map(x.m, y.z, '*', 0));
    }
    if (op == '/') {
        if (x.type == 1 && y.type == 0) return mv(mat_map(x.m, y.z, '/', 0));
        rt_error("cannot divide by a matrix; use inv()");
    }
    if (op == '^') {
        if (x.type == 1 && y.type == 0) {
            double p = need_real(y.z, "matrix power");
            if (!is_int(p)) rt_error("matrix power must be an integer");
            return mv(mat_pow(x.m, (long long)p));
        }
        rt_error("invalid use of a matrix with ^");
    }
    rt_error("this operator does not work with matrices");
}

/* ---------------- statistics helpers ---------------- */
static int gather(Val *a, int n, double *out, int max) {
    int k = 0;
    for (int i = 0; i < n; i++) {
        int cnt = (a[i].type == 0) ? 1 : a[i].m->r * a[i].m->c;
        for (int j = 0; j < cnt; j++) {
            cplx z = (a[i].type == 0) ? a[i].z : a[i].m->a[j];
            if (cimag(z) != 0) rt_error("statistics need real numbers");
            if (k >= max) rt_error("too many values (max %d)", max);
            out[k++] = creal(z);
        }
    }
    return k;
}
static int cmp_dbl(const void *p, const void *q) {
    double a = *(const double *)p, b = *(const double *)q;
    return a < b ? -1 : (a > b ? 1 : 0);
}
#define MAXSTAT 400
static Val stats(const char *f, Val *a, int n) {
    double d[MAXSTAT];
    int k = gather(a, n, d, MAXSTAT);
    if (k == 0) rt_error("%s needs at least one value", f);
    double s = 0, sq = 0, mn = d[0], mx = d[0];
    for (int i = 0; i < k; i++) { s += d[i]; sq += d[i] * d[i]; if (d[i] < mn) mn = d[i]; if (d[i] > mx) mx = d[i]; }
    if (IS("sum"))   return sv(chk(s));
    if (IS("sumsq")) return sv(chk(sq));
    if (IS("count")) return sv(k);
    if (IS("max"))   return sv(mx);
    if (IS("min"))   return sv(mn);
    double mean = s / k;
    if (IS("mean"))  return sv(mean);
    if (IS("median")) {
        qsort(d, k, sizeof(double), cmp_dbl);
        return sv(k % 2 ? d[k / 2] : (d[k / 2 - 1] + d[k / 2]) / 2);
    }
    double ss = 0;
    for (int i = 0; i < k; i++) ss += (d[i] - mean) * (d[i] - mean);
    int sample = (IS("var") || IS("stdev"));
    if (sample && k < 2) rt_error("%s needs at least 2 values", f);
    double var = ss / (sample ? k - 1 : k);
    return sv((IS("var") || IS("varp")) ? var : sqrt(var));
}

/* ---------------- matrix / list builtins ---------------- */
static Mat *need_mat(Val v, const char *f) {
    if (v.type != 1) rt_error("%s needs a matrix", f);
    return v.m;
}
static Val linreg(Val *a) {
    double x[MAXSTAT], y[MAXSTAT];
    int nx = gather(&a[0], 1, x, MAXSTAT), ny = gather(&a[1], 1, y, MAXSTAT);
    if (nx != ny) rt_error("linreg needs two lists of the same length");
    if (nx < 2) rt_error("linreg needs at least 2 points");
    double mx = 0, my = 0;
    for (int i = 0; i < nx; i++) { mx += x[i]; my += y[i]; }
    mx /= nx; my /= nx;
    double sxx = 0, syy = 0, sxy = 0;
    for (int i = 0; i < nx; i++) {
        sxx += (x[i] - mx) * (x[i] - mx); syy += (y[i] - my) * (y[i] - my); sxy += (x[i] - mx) * (y[i] - my);
    }
    if (sxx == 0) rt_error("all x values are equal");
    double b = sxy / sxx, A = my - b * mx;
    double r = (syy == 0) ? 1 : sxy / sqrt(sxx * syy);
    Mat *m = mat_new(3, 1);
    MA(m, 0, 0) = A; MA(m, 1, 0) = b; MA(m, 2, 0) = r;
    return mv(m);
}
static int vec_len(Mat *m) { return (m->r == 1 || m->c == 1) ? m->r * m->c : -1; }

static const char *ONE[] = {"sin","cos","tan","sec","csc","cot","asin","acos","atan","sinh","cosh","tanh",
    "asinh","acosh","atanh","sqrt","cbrt","exp","ln","log","log2","abs","floor","ceil","round","trunc",
    "sign","fact","gamma","todeg","torad","re","im","arg","conj","not", NULL};
static const char *TWO[] = {"pow","mod","atan2","hypot","logb","root","ncr","npr","gcd","lcm",
    "and","or","xor","shl","shr", NULL};
static const char *STAT[] = {"max","min","sum","sumsq","count","mean","median","var","varp","stdev","stdevp", NULL};
static int in_list(const char *f, const char **l) {
    for (; *l; l++) if (!strcmp(f, *l)) return 1;
    return 0;
}

static Val builtin(const char *f, Val *a, int n) {
    if (in_list(f, STAT)) return stats(f, a, n);

    if (IS("det"))  { need_args(f, n, 1); return sv(mat_det(need_mat(a[0], f))); }
    if (IS("inv"))  { need_args(f, n, 1); return mv(mat_inv(need_mat(a[0], f))); }
    if (IS("rank")) { need_args(f, n, 1); return sv(mat_rank(need_mat(a[0], f))); }
    if (IS("eig"))  { need_args(f, n, 1); return mat_eig(need_mat(a[0], f)); }
    if (IS("rows")) { need_args(f, n, 1); return sv(a[0].type ? a[0].m->r : 1); }
    if (IS("cols")) { need_args(f, n, 1); return sv(a[0].type ? a[0].m->c : 1); }
    if (IS("transpose")) {
        need_args(f, n, 1);
        Mat *A = need_mat(a[0], f), *m = mat_new(A->c, A->r);
        for (int i = 0; i < A->r; i++) for (int j = 0; j < A->c; j++) MA(m, j, i) = MA(A, i, j);
        return mv(m);
    }
    if (IS("trace")) {
        need_args(f, n, 1);
        Mat *A = need_mat(a[0], f);
        if (A->r != A->c) rt_error("trace needs a square matrix");
        cplx t = 0;
        for (int i = 0; i < A->r; i++) t += MA(A, i, i);
        return sv(t);
    }
    if (IS("identity")) {
        need_args(f, n, 1);
        double k = need_real(need_num(a[0], f), f);
        if (!is_int(k) || k < 1 || k > MAXDIM) rt_error("identity size must be an integer from 1 to %d", MAXDIM);
        return mv(mat_ident((int)k));
    }
    if (IS("linsolve")) {
        need_args(f, n, 2);
        Mat *A = need_mat(a[0], f), *B = need_mat(a[1], f);
        if (A->r != A->c || B->r != A->r) rt_error("linsolve needs a square matrix A and a column b with the same rows");
        return mv(mat_mul(mat_inv(A), B));
    }
    if (IS("dot") || IS("cross")) {
        need_args(f, n, 2);
        Mat *u = need_mat(a[0], f), *v = need_mat(a[1], f);
        int lu = vec_len(u), lv = vec_len(v);
        if (lu < 0 || lv < 0 || lu != lv) rt_error("%s needs two vectors of the same length", f);
        if (IS("dot")) { cplx s = 0; for (int i = 0; i < lu; i++) s += u->a[i] * v->a[i]; return sv(chk(s)); }
        if (lu != 3) rt_error("cross needs 3-element vectors");
        Mat *m = mat_new(u->r, u->c);
        m->a[0] = u->a[1] * v->a[2] - u->a[2] * v->a[1];
        m->a[1] = u->a[2] * v->a[0] - u->a[0] * v->a[2];
        m->a[2] = u->a[0] * v->a[1] - u->a[1] * v->a[0];
        return mv(m);
    }
    if (IS("norm")) {
        need_args(f, n, 1);
        if (a[0].type == 0) return sv(cabs(a[0].z));
        double s = 0;
        for (int i = 0; i < a[0].m->r * a[0].m->c; i++) s += creal(a[0].m->a[i] * conj(a[0].m->a[i]));
        return sv(sqrt(s));
    }
    if (IS("linreg")) { need_args(f, n, 2); return linreg(a); }

    /* from here on all arguments must be plain numbers */
    for (int i = 0; i < n; i++) need_num(a[i], f);

    if (IS("quad")) {
        need_args(f, n, 3);
        cplx A = a[0].z, B = a[1].z, C = a[2].z;
        if (A == 0) rt_error("quad: the coefficient a must not be zero");
        cplx d = csqrt(B * B - 4 * A * C);
        if (cimag(A) == 0 && cimag(B) == 0 && cimag(C) == 0) {
            double disc = creal(B) * creal(B) - 4 * creal(A) * creal(C);
            d = disc >= 0 ? sqrt(disc) : CMPLX(0, sqrt(-disc));
        }
        cplx c[3] = { (-B - d) / (2 * A), (-B + d) / (2 * A) };
        if (cmp_roots(&c[0], &c[1]) > 0) { cplx t = c[0]; c[0] = c[1]; c[1] = t; }
        Mat *m = mat_new(2, 1);
        MA(m, 0, 0) = c[0]; MA(m, 1, 0) = c[1];
        return mv(m);
    }
    if (IS("cubic")) {
        need_args(f, n, 4);
        cplx c[4] = { a[0].z, a[1].z, a[2].z, a[3].z };
        return roots_val(c, 3);
    }
    if (IS("roots")) {
        if (n < 3 || n > 11) rt_error("roots needs 2 to 10 degrees: roots(an, ..., a1, a0)");
        cplx c[12];
        for (int i = 0; i < n; i++) c[i] = a[i].z;
        return roots_val(c, n - 1);
    }
    if (IS("normpdf") || IS("normcdf")) {
        if (n != 1 && n != 3) rt_error("%s needs 1 or 3 arguments: (x) or (x, mean, sigma)", f);
        double x = need_real(a[0].z, f), mu = 0, sg = 1;
        if (n == 3) { mu = need_real(a[1].z, f); sg = need_real(a[2].z, f); }
        if (sg <= 0) rt_error("sigma must be positive");
        double z = (x - mu) / sg;
        if (IS("normpdf")) return sv(exp(-0.5 * z * z) / (sg * sqrt(2 * M_PI)));
        return sv(0.5 * erfc(-z / M_SQRT2));
    }
    if (IS("fromdms")) {
        need_args(f, n, 3);
        double d = need_real(a[0].z, f), m = need_real(a[1].z, f), s = need_real(a[2].z, f);
        double v = fabs(d) + m / 60.0 + s / 3600.0;
        return sv(d < 0 ? -v : v);
    }
    if (in_list(f, ONE)) { need_args(f, n, 1); return sv(scalar1(f, a[0].z)); }
    if (in_list(f, TWO)) { need_args(f, n, 2); return sv(scalar2(f, a[0].z, a[1].z)); }
    rt_error("unknown function '%s'", f);
}

/* ---------------- calculus and other lazy (special) forms ---------------- */
static Val eval(Node *n);

static double eval_at(Node *e, const char *var, double t) {
    int base = nloc;
    push_local(var, sv(t));
    Val v = eval(e);
    nloc = base;
    if (v.type != 0 || cimag(v.z) != 0) rt_error("the expression must give a real number");
    return creal(v.z);
}
static const char *var_name(Node *n, const char *f) {
    if (n->kind != N_VAR) rt_error("%s: the second argument must be a variable name, e.g. %s(x^2, x, ...)", f, f);
    return n->name;
}

static double ridders(Node *e, const char *v, double x, double h, double *err) {
    enum { NT = 10 };
    const double CON = 1.4, CON2 = CON * CON, BIG = 1e30, SAFE = 2.0;
    double a[NT][NT], ans = 0;
    a[0][0] = (eval_at(e, v, x + h) - eval_at(e, v, x - h)) / (2 * h);
    *err = BIG;
    for (int i = 1; i < NT; i++) {
        h /= CON;
        a[0][i] = (eval_at(e, v, x + h) - eval_at(e, v, x - h)) / (2 * h);
        double fac = CON2;
        for (int j = 1; j <= i; j++) {
            a[j][i] = (a[j - 1][i] * fac - a[j - 1][i - 1]) / (fac - 1);
            fac *= CON2;
            double errt = fmax(fabs(a[j][i] - a[j - 1][i]), fabs(a[j][i] - a[j - 1][i - 1]));
            if (errt <= *err) { *err = errt; ans = a[j][i]; }
        }
        if (fabs(a[i][i] - a[i - 1][i - 1]) >= SAFE * (*err)) break;
    }
    return ans;
}

static long evals_used;
static double simpson(Node *e, const char *v, double a, double fa, double b, double fb,
                      double m, double fm, double whole, double eps, int lvl) {
    double lm = (a + m) / 2, rm = (m + b) / 2;
    double flm = eval_at(e, v, lm), frm = eval_at(e, v, rm);
    evals_used += 2;
    if (evals_used > 400000) rt_error("integral did not converge");
    double left = (m - a) / 6 * (fa + 4 * flm + fm), right = (b - m) / 6 * (fm + 4 * frm + fb);
    if (lvl <= 0 || fabs(left + right - whole) <= 15 * eps) return left + right + (left + right - whole) / 15;
    return simpson(e, v, a, fa, m, fm, lm, flm, left, eps / 2, lvl - 1)
         + simpson(e, v, m, fm, b, fb, rm, frm, right, eps / 2, lvl - 1);
}
static double do_integral(Node *n) {
    need_args("integral", n->nargs, 4);
    const char *v = var_name(n->args[1], "integral");
    double a = need_real(need_num(eval(n->args[2]), "integral"), "integral");
    double b = need_real(need_num(eval(n->args[3]), "integral"), "integral");
    if (a == b) return 0;
    evals_used = 0;
    const int P = 8;
    double total = 0, w = (b - a) / P;
    for (int i = 0; i < P; i++) {
        double x0 = a + i * w, x1 = x0 + w, xm = (x0 + x1) / 2;
        double f0 = eval_at(n->args[0], v, x0), f1 = eval_at(n->args[0], v, x1), fm = eval_at(n->args[0], v, xm);
        double whole = (x1 - x0) / 6 * (f0 + 4 * fm + f1);
        total += simpson(n->args[0], v, x0, f0, x1, f1, xm, fm, whole, 1e-12, 40);
    }
    return round_sig(total, 10);
}
static double do_deriv(Node *n) {
    need_args("deriv", n->nargs, 3);
    const char *v = var_name(n->args[1], "deriv");
    double x = need_real(need_num(eval(n->args[2]), "deriv"), "deriv");
    double err;
    double d = ridders(n->args[0], v, x, 0.1 * fmax(1.0, fabs(x)), &err);
    if (fabs(d) <= 10 * err) d = 0;
    return round_sig(d, 10);
}
static double do_solve(Node *n) {
    need_args("solve", n->nargs, 3);
    const char *v = var_name(n->args[1], "solve");
    double x0 = need_real(need_num(eval(n->args[2]), "solve"), "solve");
    Node *e = n->args[0];
    double x = x0;
    for (int it = 0; it < 200; it++) {                       /* Newton, numeric derivative */
        double fx = eval_at(e, v, x);
        if (fx == 0) return round_sig(x, 12);
        double h = 1e-6 * fmax(1.0, fabs(x));
        double d = (eval_at(e, v, x + h) - eval_at(e, v, x - h)) / (2 * h);
        if (d == 0 || !isfinite(d)) break;
        double dx = fx / d;
        x -= dx;
        if (!isfinite(x)) break;
        if (fabs(dx) <= 1e-14 * fmax(1.0, fabs(x))) {
            if (fabs(eval_at(e, v, x)) < 1e-8) return round_sig(x, 12);
            break;
        }
    }
    double s = 0.5 * fmax(1.0, fabs(x0));                    /* fallback: bracket + bisection */
    for (int k = 0; k < 40; k++, s *= 2) {
        double lo[2] = { x0 - s, x0 }, hi[2] = { x0, x0 + s };
        for (int side = 0; side < 2; side++) {
            double a = lo[side], b = hi[side], fa = eval_at(e, v, a), fb = eval_at(e, v, b);
            if (fa == 0) return round_sig(a, 12);
            if (fb == 0) return round_sig(b, 12);
            if ((fa < 0) != (fb < 0)) {
                for (int i = 0; i < 200; i++) {
                    double m = (a + b) / 2, fm = eval_at(e, v, m);
                    if ((fa < 0) == (fm < 0)) { a = m; fa = fm; } else b = m;
                }
                return round_sig((a + b) / 2, 12);
            }
        }
    }
    rt_error("solve could not find a real root near the guess");
}
static Val do_series(Node *n, int is_sum) {
    const char *f = is_sum ? "sigma" : "prod";
    need_args(f, n->nargs, 4);
    const char *v = var_name(n->args[1], f);
    double a = need_real(need_num(eval(n->args[2]), f), f), b = need_real(need_num(eval(n->args[3]), f), f);
    if (!is_int(a) || !is_int(b)) rt_error("%s limits must be integers", f);
    if (b - a > 1e7) rt_error("%s has too many terms", f);
    cplx acc = is_sum ? 0 : 1;
    for (double k = a; k <= b; k++) {
        int base = nloc;
        push_local(v, sv(k));
        cplx t = need_num(eval(n->args[0]), f);
        nloc = base;
        acc = is_sum ? chk(acc + t) : chk(acc * t);
    }
    return sv(acc);
}

#define MAXARGS 64
static Val eval_call(Node *n) {
    const char *f = n->name;
    int k = n->nargs;
    if (IS("if")) {
        need_args(f, k, 3);
        cplx c = need_num(eval(n->args[0]), f);
        return c != 0 ? eval(n->args[1]) : eval(n->args[2]);
    }
    if (IS("deriv"))    return sv(do_deriv(n));
    if (IS("integral")) return sv(do_integral(n));
    if (IS("solve"))    return sv(do_solve(n));
    if (IS("sigma"))    return do_series(n, 1);
    if (IS("prod"))     return do_series(n, 0);
    if (k > MAXARGS) rt_error("too many arguments");
    Val a[MAXARGS];
    for (int i = 0; i < k; i++) a[i] = eval(n->args[i]);
    return builtin(f, a, k);
}

static Val call_user(UFunc *u, Node *n) {
    if (n->nargs != u->np) rt_error("%s needs %d argument%s", u->name, u->np, u->np == 1 ? "" : "s");
    Val av[8];
    for (int i = 0; i < u->np; i++) av[i] = eval(n->args[i]);
    if (++depth > 200) rt_error("recursion too deep");
    int base = nloc;
    for (int i = 0; i < u->np; i++) push_local(u->par[i], av[i]);
    Val r = eval(u->body);
    nloc = base;
    depth--;
    return r;
}

static Val index_matrix(Val v, Node *n) {
    Mat *m = v.m;
    double i = need_real(need_num(eval(n->args[0]), "index"), "index"), j = 1;
    if (n->nargs == 2) j = need_real(need_num(eval(n->args[1]), "index"), "index");
    if (n->nargs == 1) {
        int len = vec_len(m);
        if (len < 0) rt_error("use A(row, column) for a matrix");
        if (!is_int(i) || i < 1 || i > len) rt_error("index out of range");
        return sv(m->a[(int)i - 1]);
    }
    if (!is_int(i) || !is_int(j) || i < 1 || j < 1 || i > m->r || j > m->c) rt_error("index out of range");
    return sv(MA(m, (int)i - 1, (int)j - 1));
}

static Val eval(Node *n) {
    switch (n->kind) {
    case N_NUM: return sv(n->num);
    case N_ANS: return last_ans;
    case N_MEM: return sv(memory);
    case N_VAR: {
        Val v;
        if (find_var(n->name, &v)) return v;
        if (!strcmp(n->name, "i")) return sv(CMPLX(0, 1));
        rt_error("undefined variable '%s'", n->name);
    }
    case N_NEG: {
        Val v = eval(n->a);
        if (v.type == 0) return sv(CMPLX(-creal(v.z), 0.0 - cimag(v.z)));
        return mv(mat_map(v.m, -1, '*', 0));
    }
    case N_FACT: return sv(factorial(need_real(need_num(eval(n->a), "!"), "!")));
    case N_BIN: {
        Val x = eval(n->a), y = eval(n->b);
        return binop(n->op, x, y);
    }
    case N_MAT: {
        Mat *m = mat_new(n->rows, n->cols);
        for (int i = 0; i < n->nargs; i++) m->a[i] = need_num(eval(n->args[i]), "a matrix element");
        return mv(m);
    }
    case N_CALL: return eval_call(n);
    case N_UCALL: {
        UFunc *u = find_ufunc(n->name);
        if (u) return call_user(u, n);
        Val v;
        if (find_var(n->name, &v)) {
            if (v.type == 0 && n->nargs == 1) return binop('*', v, eval(n->args[0]));
            if (v.type == 1 && n->nargs <= 2) return index_matrix(v, n);
            rt_error("'%s' is not a function", n->name);
        }
        rt_error("undefined function or variable '%s'", n->name);
    }
    }
    rt_error("internal error");
}

/* ---------------- running statements ---------------- */
static void report(const char *msg) {
    if (!err_reported) { printf("Error: %s\n", msg); err_reported = 1; }
}
static int run(Node *n, Val *out) {
    volatile int saved = nloc;
    if (setjmp(jb) == 0) { *out = eval(n); return 1; }
    nloc = saved; depth = 0;
    report(errbuf);
    return 0;
}
static void show(Val v) {
    static char buf[40000];
    val_to_str(buf, sizeof buf, v);
    puts(buf);
}
static void exec_expr(Node *e) {
    Val v;
    if (!run(e, &v)) return;
    show(v);
    last_ans = v;
}
static void exec_assign(char *name, Node *e) {
    Val v;
    if (run(e, &v)) {
        if (!set_var(name, v)) report("too many variables or name too long");
        else {
            static char buf[40000], out[40100];
            val_to_str(buf, sizeof buf, v);
            snprintf(out, sizeof out, "%s = %s", name, buf);
            puts(out);
            last_ans = v;
        }
    }
    free(name);
}
static void exec_defun(char *name, NodeList *params, Node *body) {
    UFunc *u = find_ufunc(name);
    if (!u) {
        if (nuf >= 64) { report("too many functions"); free(name); return; }
        u = &ufuncs[nuf++];
    }
    if (params->n > 8) { report("a function can have at most 8 parameters"); free(name); return; }
    for (int i = 0; i < params->n; i++) {
        Node *p = params->v[i];
        if (p->kind != N_VAR || strlen(p->name) >= 32) { report("function parameters must be plain names"); free(name); return; }
        for (int j = 0; j < i; j++)
            if (!strcmp(params->v[j]->name, p->name)) { report("duplicate parameter name"); free(name); return; }
    }
    strncpy(u->name, name, 31); u->name[31] = 0;
    u->np = params->n;
    for (int i = 0; i < u->np; i++) strcpy(u->par[i], params->v[i]->name);
    u->body = body;
    printf("%s(", name);
    for (int i = 0; i < u->np; i++) printf("%s%s", u->par[i], i + 1 < u->np ? ", " : "");
    puts(") defined");
    free(name);
}
static void exec_mem(int sign, Node *e) {
    Val v = last_ans;
    if (e && !run(e, &v)) return;
    if (v.type != 0) { report("memory holds numbers only"); return; }
    memory += sign * v.z;
    char b[96];
    fmt_cplx(b, sizeof b, memory, 0);
    printf("M = %s\n", b);
}

static const char *disp_format(const char *fn, Val v, char *buf, size_t n) {
    if (v.type != 0 || cimag(v.z) != 0) return "this conversion needs a real number";
    double x = creal(v.z);
    if (!strcmp(fn, "dms")) {
        double total = round(fabs(x) * 3600 * 1e4) / 1e4;
        double d = floor(total / 3600), rem = total - d * 3600, m = floor(rem / 60), s = rem - m * 60;
        snprintf(buf, n, "%s%.0f\xC2\xB0%.0f'%.4g\"", x < 0 ? "-" : "", d, m, s);
        return NULL;
    }
    if (!strcmp(fn, "frac")) {
        double ax = fabs(x);
        if (ax > 9e15) return "number too large for a fraction";
        if (ax == floor(ax)) { snprintf(buf, n, "%.0f", x); return NULL; }
        double h0 = 0, h1 = 1, k0 = 1, k1 = 0, y = ax;
        for (int it = 0; it < 40; it++) {
            double a = floor(y), h = a * h1 + h0, k = a * k1 + k0;
            h0 = h1; h1 = h; k0 = k1; k1 = k;
            if (k1 > 1e6) return "no simple fraction found";
            if (fabs(ax - h1 / k1) < 1e-9 * ax) { snprintf(buf, n, "%s%.0f/%.0f", x < 0 ? "-" : "", h1, k1); return NULL; }
            double fr = y - a;
            if (fr < 1e-12) break;
            y = 1 / fr;
        }
        return "no simple fraction found";
    }
    if (x != floor(x) || fabs(x) > 9e15) return "base conversion needs an integer (|n| <= 9e15)";
    unsigned long long k = (unsigned long long)fabs(x);
    const char *sg = x < 0 ? "-" : "";
    if (!strcmp(fn, "hex")) snprintf(buf, n, "%s0x%llX", sg, k);
    else if (!strcmp(fn, "oct")) snprintf(buf, n, "%s0o%llo", sg, k);
    else {
        char t[80]; int len = 0;
        if (k == 0) t[len++] = '0';
        while (k > 0) { t[len++] = '0' + (k & 1); k >>= 1; }
        char r[80]; for (int i = 0; i < len; i++) r[i] = t[len - 1 - i]; r[len] = 0;
        snprintf(buf, n, "%s0b%s", sg, r);
    }
    return NULL;
}
static void exec_disp(char *fn, Node *e) {
    Val v;
    if (run(e, &v)) {
        char buf[160];
        const char *err = disp_format(fn, v, buf, sizeof buf);
        if (err) report(err);
        else { puts(buf); last_ans = v; }
    }
    free(fn);
}

static void prompt(void) {
    if (interactive) { printf("calc[%s]> ", deg_mode ? "deg" : "rad"); fflush(stdout); }
}
static void print_help(void) {
    puts("Scientific Calculator (Lex + Yacc)\n"
"  Operators  : + - * / %  ^ (or **)  !  ( )   unary - and +   < > <= >= == !=\n"
"  Constants  : pi  e  i (imaginary unit)  ans (last result)  rand\n"
"  Implicit * : 2pi  3(4+5)  2sin(30)  (1+2)(3+4)  2x  3+4i\n"
"  Trig       : sin cos tan sec csc cot asin acos atan atan2(y,x)   (deg / rad modes)\n"
"  Hyperbolic : sinh cosh tanh asinh acosh atanh\n"
"  Powers     : sqrt cbrt exp pow(a,b) root(x,n) hypot(a,b)\n"
"  Logs       : ln log(base 10) log2 logb(x,base)\n"
"  Other      : abs floor ceil round trunc sign fact gamma mod(a,b) gcd lcm ncr npr\n"
"  Convert    : todeg torad fromdms(d,m,s)   dms(x) frac(x) hex(n) bin(n) oct(n)\n"
"  Bitwise    : and(a,b) or(a,b) xor(a,b) not(a) shl(a,n) shr(a,n)   0xFF 0b101 0o17\n"
"  Complex    : 3+4i  abs arg re im conj  sqrt(-4)=2i  e^(i*pi)  (all functions accept them)\n"
"  Matrix     : A = [1,2;3,4]  + - * ^  det inv transpose trace rank eig identity(n)\n"
"               linsolve(A,b) dot cross norm rows cols   A(2,1) = element\n"
"  Equations  : quad(a,b,c)  cubic(a,b,c,d)  roots(an,...,a0)  solve(f(x), x, guess)\n"
"  Statistics : sum sumsq count mean median var varp stdev stdevp max min  (lists or matrix)\n"
"               linreg(xs, ys) -> [intercept; slope; r]   normpdf normcdf\n"
"  Calculus   : deriv(f(x), x, point)  integral(f(x), x, a, b)  sigma(f(k), k, a, b)  prod(...)\n"
"  Variables  : x = 5   vars   clear\n"
"  Functions  : f(x) = x^2 + 1     g(x,y) = x*y     fib(n) = if(n<2, n, fib(n-1)+fib(n-2))\n"
"  Memory     : mplus [expr]  mminus [expr]  mr  mc\n"
"  Modes      : deg / rad        Other: help, quit (or exit)");
}
static void print_vars(void) {
    if (nvars == 0 && nuf == 0) { puts("(no variables)"); return; }
    static char buf[40000];
    for (int i = 0; i < nvars; i++) { val_to_str(buf, sizeof buf, vars[i].v); printf("%s = %s\n", vars[i].name, buf); }
    for (int i = 0; i < nuf; i++) {
        printf("%s(", ufuncs[i].name);
        for (int j = 0; j < ufuncs[i].np; j++) printf("%s%s", ufuncs[i].par[j], j + 1 < ufuncs[i].np ? ", " : "");
        puts(")");
    }
}

#line 1239 "y.tab.c"

# ifndef YY_CAST
#  ifdef __cplusplus
#   define YY_CAST(Type, Val) static_cast<Type> (Val)
#   define YY_REINTERPRET_CAST(Type, Val) reinterpret_cast<Type> (Val)
#  else
#   define YY_CAST(Type, Val) ((Type) (Val))
#   define YY_REINTERPRET_CAST(Type, Val) ((Type) (Val))
#  endif
# endif
# ifndef YY_NULLPTR
#  if defined __cplusplus
#   if 201103L <= __cplusplus
#    define YY_NULLPTR nullptr
#   else
#    define YY_NULLPTR 0
#   endif
#  else
#   define YY_NULLPTR ((void*)0)
#  endif
# endif

/* Use api.header.include to #include this header
   instead of duplicating it here.  */
#ifndef YY_YY_Y_TAB_H_INCLUDED
# define YY_YY_Y_TAB_H_INCLUDED
/* Debug traces.  */
#ifndef YYDEBUG
# define YYDEBUG 0
#endif
#if YYDEBUG
extern int yydebug;
#endif

/* Token kinds.  */
#ifndef YYTOKENTYPE
# define YYTOKENTYPE
  enum yytokentype
  {
    YYEMPTY = -2,
    YYEOF = 0,                     /* "end of file"  */
    YYerror = 256,                 /* error  */
    YYUNDEF = 257,                 /* "invalid token"  */
    NUMBER = 258,                  /* NUMBER  */
    VAR = 259,                     /* VAR  */
    FUNC = 260,                    /* FUNC  */
    DISPFN = 261,                  /* DISPFN  */
    ANS = 262,                     /* ANS  */
    MEMR = 263,                    /* MEMR  */
    DEG = 264,                     /* DEG  */
    RAD = 265,                     /* RAD  */
    HELP = 266,                    /* HELP  */
    VARS = 267,                    /* VARS  */
    CLEAR = 268,                   /* CLEAR  */
    QUIT = 269,                    /* QUIT  */
    MC = 270,                      /* MC  */
    MPLUS = 271,                   /* MPLUS  */
    MMINUS = 272,                  /* MMINUS  */
    INVALID = 273,                 /* INVALID  */
    LE = 274,                      /* LE  */
    GE = 275,                      /* GE  */
    EQ = 276,                      /* EQ  */
    NE = 277,                      /* NE  */
    UMINUS = 278                   /* UMINUS  */
  };
  typedef enum yytokentype yytoken_kind_t;
#endif
/* Token kinds.  */
#define YYEMPTY -2
#define YYEOF 0
#define YYerror 256
#define YYUNDEF 257
#define NUMBER 258
#define VAR 259
#define FUNC 260
#define DISPFN 261
#define ANS 262
#define MEMR 263
#define DEG 264
#define RAD 265
#define HELP 266
#define VARS 267
#define CLEAR 268
#define QUIT 269
#define MC 270
#define MPLUS 271
#define MMINUS 272
#define INVALID 273
#define LE 274
#define GE 275
#define EQ 276
#define NE 277
#define UMINUS 278

/* Value type.  */
#if ! defined YYSTYPE && ! defined YYSTYPE_IS_DECLARED
union YYSTYPE
{
#line 1169 "calc.y"

    double dval;
    char  *sval;
    struct Node     *node;
    struct NodeList *list;
    struct MatB     *mat;

#line 1346 "y.tab.c"

};
typedef union YYSTYPE YYSTYPE;
# define YYSTYPE_IS_TRIVIAL 1
# define YYSTYPE_IS_DECLARED 1
#endif


extern YYSTYPE yylval;


int yyparse (void);


#endif /* !YY_YY_Y_TAB_H_INCLUDED  */
/* Symbol kind.  */
enum yysymbol_kind_t
{
  YYSYMBOL_YYEMPTY = -2,
  YYSYMBOL_YYEOF = 0,                      /* "end of file"  */
  YYSYMBOL_YYerror = 1,                    /* error  */
  YYSYMBOL_YYUNDEF = 2,                    /* "invalid token"  */
  YYSYMBOL_NUMBER = 3,                     /* NUMBER  */
  YYSYMBOL_VAR = 4,                        /* VAR  */
  YYSYMBOL_FUNC = 5,                       /* FUNC  */
  YYSYMBOL_DISPFN = 6,                     /* DISPFN  */
  YYSYMBOL_ANS = 7,                        /* ANS  */
  YYSYMBOL_MEMR = 8,                       /* MEMR  */
  YYSYMBOL_DEG = 9,                        /* DEG  */
  YYSYMBOL_RAD = 10,                       /* RAD  */
  YYSYMBOL_HELP = 11,                      /* HELP  */
  YYSYMBOL_VARS = 12,                      /* VARS  */
  YYSYMBOL_CLEAR = 13,                     /* CLEAR  */
  YYSYMBOL_QUIT = 14,                      /* QUIT  */
  YYSYMBOL_MC = 15,                        /* MC  */
  YYSYMBOL_MPLUS = 16,                     /* MPLUS  */
  YYSYMBOL_MMINUS = 17,                    /* MMINUS  */
  YYSYMBOL_INVALID = 18,                   /* INVALID  */
  YYSYMBOL_LE = 19,                        /* LE  */
  YYSYMBOL_GE = 20,                        /* GE  */
  YYSYMBOL_EQ = 21,                        /* EQ  */
  YYSYMBOL_NE = 22,                        /* NE  */
  YYSYMBOL_23_ = 23,                       /* '<'  */
  YYSYMBOL_24_ = 24,                       /* '>'  */
  YYSYMBOL_25_ = 25,                       /* '+'  */
  YYSYMBOL_26_ = 26,                       /* '-'  */
  YYSYMBOL_27_ = 27,                       /* '*'  */
  YYSYMBOL_28_ = 28,                       /* '/'  */
  YYSYMBOL_29_ = 29,                       /* '%'  */
  YYSYMBOL_UMINUS = 30,                    /* UMINUS  */
  YYSYMBOL_31_ = 31,                       /* '^'  */
  YYSYMBOL_32_ = 32,                       /* '!'  */
  YYSYMBOL_33_n_ = 33,                     /* '\n'  */
  YYSYMBOL_34_ = 34,                       /* '='  */
  YYSYMBOL_35_ = 35,                       /* '('  */
  YYSYMBOL_36_ = 36,                       /* ')'  */
  YYSYMBOL_37_ = 37,                       /* '['  */
  YYSYMBOL_38_ = 38,                       /* ']'  */
  YYSYMBOL_39_ = 39,                       /* ','  */
  YYSYMBOL_40_ = 40,                       /* ';'  */
  YYSYMBOL_YYACCEPT = 41,                  /* $accept  */
  YYSYMBOL_input = 42,                     /* input  */
  YYSYMBOL_line = 43,                      /* line  */
  YYSYMBOL_expr = 44,                      /* expr  */
  YYSYMBOL_arglist = 45,                   /* arglist  */
  YYSYMBOL_mrow = 46,                      /* mrow  */
  YYSYMBOL_mrows = 47                      /* mrows  */
};
typedef enum yysymbol_kind_t yysymbol_kind_t;




#ifdef short
# undef short
#endif

/* On compilers that do not define __PTRDIFF_MAX__ etc., make sure
   <limits.h> and (if available) <stdint.h> are included
   so that the code can choose integer types of a good width.  */

#ifndef __PTRDIFF_MAX__
# include <limits.h> /* INFRINGES ON USER NAME SPACE */
# if defined __STDC_VERSION__ && 199901 <= __STDC_VERSION__
#  include <stdint.h> /* INFRINGES ON USER NAME SPACE */
#  define YY_STDINT_H
# endif
#endif

/* Narrow types that promote to a signed type and that can represent a
   signed or unsigned integer of at least N bits.  In tables they can
   save space and decrease cache pressure.  Promoting to a signed type
   helps avoid bugs in integer arithmetic.  */

#ifdef __INT_LEAST8_MAX__
typedef __INT_LEAST8_TYPE__ yytype_int8;
#elif defined YY_STDINT_H
typedef int_least8_t yytype_int8;
#else
typedef signed char yytype_int8;
#endif

#ifdef __INT_LEAST16_MAX__
typedef __INT_LEAST16_TYPE__ yytype_int16;
#elif defined YY_STDINT_H
typedef int_least16_t yytype_int16;
#else
typedef short yytype_int16;
#endif

/* Work around bug in HP-UX 11.23, which defines these macros
   incorrectly for preprocessor constants.  This workaround can likely
   be removed in 2023, as HPE has promised support for HP-UX 11.23
   (aka HP-UX 11i v2) only through the end of 2022; see Table 2 of
   <https://h20195.www2.hpe.com/V2/getpdf.aspx/4AA4-7673ENW.pdf>.  */
#ifdef __hpux
# undef UINT_LEAST8_MAX
# undef UINT_LEAST16_MAX
# define UINT_LEAST8_MAX 255
# define UINT_LEAST16_MAX 65535
#endif

#if defined __UINT_LEAST8_MAX__ && __UINT_LEAST8_MAX__ <= __INT_MAX__
typedef __UINT_LEAST8_TYPE__ yytype_uint8;
#elif (!defined __UINT_LEAST8_MAX__ && defined YY_STDINT_H \
       && UINT_LEAST8_MAX <= INT_MAX)
typedef uint_least8_t yytype_uint8;
#elif !defined __UINT_LEAST8_MAX__ && UCHAR_MAX <= INT_MAX
typedef unsigned char yytype_uint8;
#else
typedef short yytype_uint8;
#endif

#if defined __UINT_LEAST16_MAX__ && __UINT_LEAST16_MAX__ <= __INT_MAX__
typedef __UINT_LEAST16_TYPE__ yytype_uint16;
#elif (!defined __UINT_LEAST16_MAX__ && defined YY_STDINT_H \
       && UINT_LEAST16_MAX <= INT_MAX)
typedef uint_least16_t yytype_uint16;
#elif !defined __UINT_LEAST16_MAX__ && USHRT_MAX <= INT_MAX
typedef unsigned short yytype_uint16;
#else
typedef int yytype_uint16;
#endif

#ifndef YYPTRDIFF_T
# if defined __PTRDIFF_TYPE__ && defined __PTRDIFF_MAX__
#  define YYPTRDIFF_T __PTRDIFF_TYPE__
#  define YYPTRDIFF_MAXIMUM __PTRDIFF_MAX__
# elif defined PTRDIFF_MAX
#  ifndef ptrdiff_t
#   include <stddef.h> /* INFRINGES ON USER NAME SPACE */
#  endif
#  define YYPTRDIFF_T ptrdiff_t
#  define YYPTRDIFF_MAXIMUM PTRDIFF_MAX
# else
#  define YYPTRDIFF_T long
#  define YYPTRDIFF_MAXIMUM LONG_MAX
# endif
#endif

#ifndef YYSIZE_T
# ifdef __SIZE_TYPE__
#  define YYSIZE_T __SIZE_TYPE__
# elif defined size_t
#  define YYSIZE_T size_t
# elif defined __STDC_VERSION__ && 199901 <= __STDC_VERSION__
#  include <stddef.h> /* INFRINGES ON USER NAME SPACE */
#  define YYSIZE_T size_t
# else
#  define YYSIZE_T unsigned
# endif
#endif

#define YYSIZE_MAXIMUM                                  \
  YY_CAST (YYPTRDIFF_T,                                 \
           (YYPTRDIFF_MAXIMUM < YY_CAST (YYSIZE_T, -1)  \
            ? YYPTRDIFF_MAXIMUM                         \
            : YY_CAST (YYSIZE_T, -1)))

#define YYSIZEOF(X) YY_CAST (YYPTRDIFF_T, sizeof (X))


/* Stored state numbers (used for stacks). */
typedef yytype_int8 yy_state_t;

/* State numbers in computations.  */
typedef int yy_state_fast_t;

#ifndef YY_
# if defined YYENABLE_NLS && YYENABLE_NLS
#  if ENABLE_NLS
#   include <libintl.h> /* INFRINGES ON USER NAME SPACE */
#   define YY_(Msgid) dgettext ("bison-runtime", Msgid)
#  endif
# endif
# ifndef YY_
#  define YY_(Msgid) Msgid
# endif
#endif


#ifndef YY_ATTRIBUTE_PURE
# if defined __GNUC__ && 2 < __GNUC__ + (96 <= __GNUC_MINOR__)
#  define YY_ATTRIBUTE_PURE __attribute__ ((__pure__))
# else
#  define YY_ATTRIBUTE_PURE
# endif
#endif

#ifndef YY_ATTRIBUTE_UNUSED
# if defined __GNUC__ && 2 < __GNUC__ + (7 <= __GNUC_MINOR__)
#  define YY_ATTRIBUTE_UNUSED __attribute__ ((__unused__))
# else
#  define YY_ATTRIBUTE_UNUSED
# endif
#endif

/* Suppress unused-variable warnings by "using" E.  */
#if ! defined lint || defined __GNUC__
# define YY_USE(E) ((void) (E))
#else
# define YY_USE(E) /* empty */
#endif

/* Suppress an incorrect diagnostic about yylval being uninitialized.  */
#if defined __GNUC__ && ! defined __ICC && 406 <= __GNUC__ * 100 + __GNUC_MINOR__
# if __GNUC__ * 100 + __GNUC_MINOR__ < 407
#  define YY_IGNORE_MAYBE_UNINITIALIZED_BEGIN                           \
    _Pragma ("GCC diagnostic push")                                     \
    _Pragma ("GCC diagnostic ignored \"-Wuninitialized\"")
# else
#  define YY_IGNORE_MAYBE_UNINITIALIZED_BEGIN                           \
    _Pragma ("GCC diagnostic push")                                     \
    _Pragma ("GCC diagnostic ignored \"-Wuninitialized\"")              \
    _Pragma ("GCC diagnostic ignored \"-Wmaybe-uninitialized\"")
# endif
# define YY_IGNORE_MAYBE_UNINITIALIZED_END      \
    _Pragma ("GCC diagnostic pop")
#else
# define YY_INITIAL_VALUE(Value) Value
#endif
#ifndef YY_IGNORE_MAYBE_UNINITIALIZED_BEGIN
# define YY_IGNORE_MAYBE_UNINITIALIZED_BEGIN
# define YY_IGNORE_MAYBE_UNINITIALIZED_END
#endif
#ifndef YY_INITIAL_VALUE
# define YY_INITIAL_VALUE(Value) /* Nothing. */
#endif

#if defined __cplusplus && defined __GNUC__ && ! defined __ICC && 6 <= __GNUC__
# define YY_IGNORE_USELESS_CAST_BEGIN                          \
    _Pragma ("GCC diagnostic push")                            \
    _Pragma ("GCC diagnostic ignored \"-Wuseless-cast\"")
# define YY_IGNORE_USELESS_CAST_END            \
    _Pragma ("GCC diagnostic pop")
#endif
#ifndef YY_IGNORE_USELESS_CAST_BEGIN
# define YY_IGNORE_USELESS_CAST_BEGIN
# define YY_IGNORE_USELESS_CAST_END
#endif


#define YY_ASSERT(E) ((void) (0 && (E)))

#if !defined yyoverflow

/* The parser invokes alloca or malloc; define the necessary symbols.  */

# ifdef YYSTACK_USE_ALLOCA
#  if YYSTACK_USE_ALLOCA
#   ifdef __GNUC__
#    define YYSTACK_ALLOC __builtin_alloca
#   elif defined __BUILTIN_VA_ARG_INCR
#    include <alloca.h> /* INFRINGES ON USER NAME SPACE */
#   elif defined _AIX
#    define YYSTACK_ALLOC __alloca
#   elif defined _MSC_VER
#    include <malloc.h> /* INFRINGES ON USER NAME SPACE */
#    define alloca _alloca
#   else
#    define YYSTACK_ALLOC alloca
#    if ! defined _ALLOCA_H && ! defined EXIT_SUCCESS
#     include <stdlib.h> /* INFRINGES ON USER NAME SPACE */
      /* Use EXIT_SUCCESS as a witness for stdlib.h.  */
#     ifndef EXIT_SUCCESS
#      define EXIT_SUCCESS 0
#     endif
#    endif
#   endif
#  endif
# endif

# ifdef YYSTACK_ALLOC
   /* Pacify GCC's 'empty if-body' warning.  */
#  define YYSTACK_FREE(Ptr) do { /* empty */; } while (0)
#  ifndef YYSTACK_ALLOC_MAXIMUM
    /* The OS might guarantee only one guard page at the bottom of the stack,
       and a page size can be as small as 4096 bytes.  So we cannot safely
       invoke alloca (N) if N exceeds 4096.  Use a slightly smaller number
       to allow for a few compiler-allocated temporary stack slots.  */
#   define YYSTACK_ALLOC_MAXIMUM 4032 /* reasonable circa 2006 */
#  endif
# else
#  define YYSTACK_ALLOC YYMALLOC
#  define YYSTACK_FREE YYFREE
#  ifndef YYSTACK_ALLOC_MAXIMUM
#   define YYSTACK_ALLOC_MAXIMUM YYSIZE_MAXIMUM
#  endif
#  if (defined __cplusplus && ! defined EXIT_SUCCESS \
       && ! ((defined YYMALLOC || defined malloc) \
             && (defined YYFREE || defined free)))
#   include <stdlib.h> /* INFRINGES ON USER NAME SPACE */
#   ifndef EXIT_SUCCESS
#    define EXIT_SUCCESS 0
#   endif
#  endif
#  ifndef YYMALLOC
#   define YYMALLOC malloc
#   if ! defined malloc && ! defined EXIT_SUCCESS
void *malloc (YYSIZE_T); /* INFRINGES ON USER NAME SPACE */
#   endif
#  endif
#  ifndef YYFREE
#   define YYFREE free
#   if ! defined free && ! defined EXIT_SUCCESS
void free (void *); /* INFRINGES ON USER NAME SPACE */
#   endif
#  endif
# endif
#endif /* !defined yyoverflow */

#if (! defined yyoverflow \
     && (! defined __cplusplus \
         || (defined YYSTYPE_IS_TRIVIAL && YYSTYPE_IS_TRIVIAL)))

/* A type that is properly aligned for any stack member.  */
union yyalloc
{
  yy_state_t yyss_alloc;
  YYSTYPE yyvs_alloc;
};

/* The size of the maximum gap between one aligned stack and the next.  */
# define YYSTACK_GAP_MAXIMUM (YYSIZEOF (union yyalloc) - 1)

/* The size of an array large to enough to hold all stacks, each with
   N elements.  */
# define YYSTACK_BYTES(N) \
     ((N) * (YYSIZEOF (yy_state_t) + YYSIZEOF (YYSTYPE)) \
      + YYSTACK_GAP_MAXIMUM)

# define YYCOPY_NEEDED 1

/* Relocate STACK from its old location to the new one.  The
   local variables YYSIZE and YYSTACKSIZE give the old and new number of
   elements in the stack, and YYPTR gives the new location of the
   stack.  Advance YYPTR to a properly aligned location for the next
   stack.  */
# define YYSTACK_RELOCATE(Stack_alloc, Stack)                           \
    do                                                                  \
      {                                                                 \
        YYPTRDIFF_T yynewbytes;                                         \
        YYCOPY (&yyptr->Stack_alloc, Stack, yysize);                    \
        Stack = &yyptr->Stack_alloc;                                    \
        yynewbytes = yystacksize * YYSIZEOF (*Stack) + YYSTACK_GAP_MAXIMUM; \
        yyptr += yynewbytes / YYSIZEOF (*yyptr);                        \
      }                                                                 \
    while (0)

#endif

#if defined YYCOPY_NEEDED && YYCOPY_NEEDED
/* Copy COUNT objects from SRC to DST.  The source and destination do
   not overlap.  */
# ifndef YYCOPY
#  if defined __GNUC__ && 1 < __GNUC__
#   define YYCOPY(Dst, Src, Count) \
      __builtin_memcpy (Dst, Src, YY_CAST (YYSIZE_T, (Count)) * sizeof (*(Src)))
#  else
#   define YYCOPY(Dst, Src, Count)              \
      do                                        \
        {                                       \
          YYPTRDIFF_T yyi;                      \
          for (yyi = 0; yyi < (Count); yyi++)   \
            (Dst)[yyi] = (Src)[yyi];            \
        }                                       \
      while (0)
#  endif
# endif
#endif /* !YYCOPY_NEEDED */

/* YYFINAL -- State number of the termination state.  */
#define YYFINAL  2
/* YYLAST -- Last index in YYTABLE.  */
#define YYLAST   268

/* YYNTOKENS -- Number of terminals.  */
#define YYNTOKENS  41
/* YYNNTS -- Number of nonterminals.  */
#define YYNNTS  7
/* YYNRULES -- Number of rules.  */
#define YYNRULES  49
/* YYNSTATES -- Number of states.  */
#define YYNSTATES  101

/* YYMAXUTOK -- Last valid token kind.  */
#define YYMAXUTOK   278


/* YYTRANSLATE(TOKEN-NUM) -- Symbol number corresponding to TOKEN-NUM
   as returned by yylex, with out-of-bounds checking.  */
#define YYTRANSLATE(YYX)                                \
  (0 <= (YYX) && (YYX) <= YYMAXUTOK                     \
   ? YY_CAST (yysymbol_kind_t, yytranslate[YYX])        \
   : YYSYMBOL_YYUNDEF)

/* YYTRANSLATE[TOKEN-NUM] -- Symbol number corresponding to TOKEN-NUM
   as returned by yylex.  */
static const yytype_int8 yytranslate[] =
{
       0,     2,     2,     2,     2,     2,     2,     2,     2,     2,
      33,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,    32,     2,     2,     2,    29,     2,     2,
      35,    36,    27,    25,    39,    26,     2,    28,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,    40,
      23,    34,    24,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,    37,     2,    38,    31,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     2,     2,     2,     2,
       2,     2,     2,     2,     2,     2,     1,     2,     3,     4,
       5,     6,     7,     8,     9,    10,    11,    12,    13,    14,
      15,    16,    17,    18,    19,    20,    21,    22,    30
};

#if YYDEBUG
/* YYRLINE[YYN] -- Source line where rule number YYN was defined.  */
static const yytype_int16 yyrline[] =
{
       0,  1194,  1194,  1195,  1199,  1200,  1201,  1202,  1203,  1204,
    1205,  1206,  1207,  1208,  1209,  1210,  1211,  1212,  1213,  1214,
    1215,  1219,  1220,  1221,  1222,  1223,  1224,  1225,  1226,  1227,
    1228,  1229,  1230,  1231,  1232,  1233,  1234,  1235,  1236,  1237,
    1238,  1239,  1240,  1241,  1245,  1246,  1250,  1251,  1255,  1260
};
#endif

/** Accessing symbol of state STATE.  */
#define YY_ACCESSING_SYMBOL(State) YY_CAST (yysymbol_kind_t, yystos[State])

#if YYDEBUG || 0
/* The user-facing name of the symbol whose (internal) number is
   YYSYMBOL.  No bounds checking.  */
static const char *yysymbol_name (yysymbol_kind_t yysymbol) YY_ATTRIBUTE_UNUSED;

/* YYTNAME[SYMBOL-NUM] -- String name of the symbol SYMBOL-NUM.
   First, the terminals, then, starting at YYNTOKENS, nonterminals.  */
static const char *const yytname[] =
{
  "\"end of file\"", "error", "\"invalid token\"", "NUMBER", "VAR",
  "FUNC", "DISPFN", "ANS", "MEMR", "DEG", "RAD", "HELP", "VARS", "CLEAR",
  "QUIT", "MC", "MPLUS", "MMINUS", "INVALID", "LE", "GE", "EQ", "NE",
  "'<'", "'>'", "'+'", "'-'", "'*'", "'/'", "'%'", "UMINUS", "'^'", "'!'",
  "'\\n'", "'='", "'('", "')'", "'['", "']'", "','", "';'", "$accept",
  "input", "line", "expr", "arglist", "mrow", "mrows", YY_NULLPTR
};

static const char *
yysymbol_name (yysymbol_kind_t yysymbol)
{
  return yytname[yysymbol];
}
#endif

#define YYPACT_NINF (-37)

#define yypact_value_is_default(Yyn) \
  ((Yyn) == YYPACT_NINF)

#define YYTABLE_NINF (-1)

#define yytable_value_is_error(Yyn) \
  ((Yyn) == YYTABLE_NINF)

/* YYPACT[STATE-NUM] -- Index in YYTABLE of the portion describing
   STATE-NUM.  */
static const yytype_int16 yypact[] =
{
     -37,    92,   -37,   -30,   -37,   -10,   -27,   -22,   -37,   -37,
      -3,     1,     3,     5,     8,    12,    27,     2,    39,   107,
     107,   -37,   107,   107,   -37,    58,   -37,   107,   107,   107,
     107,   -37,   -37,   -37,   -37,   -37,   -37,   -37,    -2,   -37,
     162,   -37,   177,     0,     0,   126,   222,    22,   -36,   107,
     107,   107,   107,   107,   107,   107,   107,   107,   107,   107,
     107,   -37,   -37,   192,   222,   -25,   -24,   144,   107,   -37,
     -37,   -37,   107,   -37,   107,   236,   236,   236,   236,   236,
     236,   108,   108,     0,     0,     0,     0,   -37,    28,   107,
     -37,    30,   -16,   222,    22,   107,   222,   -37,   -37,   207,
     -37
};

/* YYDEFACT[STATE-NUM] -- Default reduction number in state STATE-NUM.
   Performed when YYTABLE does not specify something else to do.  Zero
   means the default is an error.  */
static const yytype_int8 yydefact[] =
{
       2,     0,     1,     0,    21,    24,     0,     0,    22,    23,
       0,     0,     0,     0,     0,     0,     0,     0,     0,     0,
       0,     4,     0,     0,     3,     0,    20,     0,     0,     0,
       0,     9,    10,    11,    12,    13,    19,    14,    24,    15,
       0,    17,     0,    39,    38,     0,    46,    48,     0,     0,
       0,     0,     0,     0,     0,     0,     0,     0,     0,     0,
       0,    37,     5,     0,    44,     0,     0,     0,     0,    16,
      18,    40,     0,    43,     0,    33,    34,    35,    36,    31,
      32,    25,    26,    27,    28,    29,    30,     6,    42,     0,
      41,     0,     0,    47,    49,     0,    45,     8,    42,     0,
       7
};

/* YYPGOTO[NTERM-NUM].  */
static const yytype_int8 yypgoto[] =
{
     -37,   -37,   -37,    -1,   -28,    -8,   -37
};

/* YYDEFGOTO[NTERM-NUM].  */
static const yytype_int8 yydefgoto[] =
{
       0,     1,    24,    64,    65,    47,    48
};

/* YYTABLE[YYPACT[STATE-NUM]] -- What to do in state STATE-NUM.  If
   positive, shift that token.  If negative, reduce the rule whose
   number is the opposite.  If YYTABLE_NINF, syntax error.  */
static const yytype_int8 yytable[] =
{
      25,    66,    73,    26,    74,     4,    38,     6,    29,     8,
       9,    88,    90,    30,    89,    89,    40,    42,    43,    44,
      98,    45,    46,    89,    27,    28,    63,    19,    20,    67,
      31,    60,    61,    68,    32,    39,    33,    22,    34,    23,
      92,    35,     4,    38,     6,    36,     8,     9,    75,    76,
      77,    78,    79,    80,    81,    82,    83,    84,    85,    86,
      37,    72,    95,    97,    19,    20,    94,     0,     0,     0,
       0,    93,    41,    46,    22,     0,    23,    49,    50,    51,
      52,    53,    54,    55,    56,    57,    58,    59,    96,    60,
      61,    62,     2,     3,    99,     4,     5,     6,     7,     8,
       9,    10,    11,    12,    13,    14,    15,    16,    17,    18,
       4,    38,     6,     0,     8,     9,     0,    19,    20,     0,
       0,     0,     0,     0,     0,    21,     0,    22,     0,    23,
       0,     0,    19,    20,     0,    57,    58,    59,     0,    60,
      61,     0,    22,     0,    23,    49,    50,    51,    52,    53,
      54,    55,    56,    57,    58,    59,     0,    60,    61,     0,
       0,     0,    71,    49,    50,    51,    52,    53,    54,    55,
      56,    57,    58,    59,     0,    60,    61,     0,     0,     0,
      91,    49,    50,    51,    52,    53,    54,    55,    56,    57,
      58,    59,     0,    60,    61,    69,    49,    50,    51,    52,
      53,    54,    55,    56,    57,    58,    59,     0,    60,    61,
      70,    49,    50,    51,    52,    53,    54,    55,    56,    57,
      58,    59,     0,    60,    61,    87,    49,    50,    51,    52,
      53,    54,    55,    56,    57,    58,    59,     0,    60,    61,
     100,    49,    50,    51,    52,    53,    54,    55,    56,    57,
      58,    59,     0,    60,    61,    -1,    -1,    -1,    -1,    -1,
      -1,    55,    56,    57,    58,    59,     0,    60,    61
};

static const yytype_int8 yycheck[] =
{
       1,    29,    38,    33,    40,     3,     4,     5,    35,     7,
       8,    36,    36,    35,    39,    39,    17,    18,    19,    20,
      36,    22,    23,    39,    34,    35,    27,    25,    26,    30,
      33,    31,    32,    35,    33,    33,    33,    35,    33,    37,
      68,    33,     3,     4,     5,    33,     7,     8,    49,    50,
      51,    52,    53,    54,    55,    56,    57,    58,    59,    60,
      33,    39,    34,    33,    25,    26,    74,    -1,    -1,    -1,
      -1,    72,    33,    74,    35,    -1,    37,    19,    20,    21,
      22,    23,    24,    25,    26,    27,    28,    29,    89,    31,
      32,    33,     0,     1,    95,     3,     4,     5,     6,     7,
       8,     9,    10,    11,    12,    13,    14,    15,    16,    17,
       3,     4,     5,    -1,     7,     8,    -1,    25,    26,    -1,
      -1,    -1,    -1,    -1,    -1,    33,    -1,    35,    -1,    37,
      -1,    -1,    25,    26,    -1,    27,    28,    29,    -1,    31,
      32,    -1,    35,    -1,    37,    19,    20,    21,    22,    23,
      24,    25,    26,    27,    28,    29,    -1,    31,    32,    -1,
      -1,    -1,    36,    19,    20,    21,    22,    23,    24,    25,
      26,    27,    28,    29,    -1,    31,    32,    -1,    -1,    -1,
      36,    19,    20,    21,    22,    23,    24,    25,    26,    27,
      28,    29,    -1,    31,    32,    33,    19,    20,    21,    22,
      23,    24,    25,    26,    27,    28,    29,    -1,    31,    32,
      33,    19,    20,    21,    22,    23,    24,    25,    26,    27,
      28,    29,    -1,    31,    32,    33,    19,    20,    21,    22,
      23,    24,    25,    26,    27,    28,    29,    -1,    31,    32,
      33,    19,    20,    21,    22,    23,    24,    25,    26,    27,
      28,    29,    -1,    31,    32,    19,    20,    21,    22,    23,
      24,    25,    26,    27,    28,    29,    -1,    31,    32
};

/* YYSTOS[STATE-NUM] -- The symbol kind of the accessing symbol of
   state STATE-NUM.  */
static const yytype_int8 yystos[] =
{
       0,    42,     0,     1,     3,     4,     5,     6,     7,     8,
       9,    10,    11,    12,    13,    14,    15,    16,    17,    25,
      26,    33,    35,    37,    43,    44,    33,    34,    35,    35,
      35,    33,    33,    33,    33,    33,    33,    33,     4,    33,
      44,    33,    44,    44,    44,    44,    44,    46,    47,    19,
      20,    21,    22,    23,    24,    25,    26,    27,    28,    29,
      31,    32,    33,    44,    44,    45,    45,    44,    35,    33,
      33,    36,    39,    38,    40,    44,    44,    44,    44,    44,
      44,    44,    44,    44,    44,    44,    44,    33,    36,    39,
      36,    36,    45,    44,    46,    34,    44,    33,    36,    44,
      33
};

/* YYR1[RULE-NUM] -- Symbol kind of the left-hand side of rule RULE-NUM.  */
static const yytype_int8 yyr1[] =
{
       0,    41,    42,    42,    43,    43,    43,    43,    43,    43,
      43,    43,    43,    43,    43,    43,    43,    43,    43,    43,
      43,    44,    44,    44,    44,    44,    44,    44,    44,    44,
      44,    44,    44,    44,    44,    44,    44,    44,    44,    44,
      44,    44,    44,    44,    45,    45,    46,    46,    47,    47
};

/* YYR2[RULE-NUM] -- Number of symbols on the right-hand side of rule RULE-NUM.  */
static const yytype_int8 yyr2[] =
{
       0,     2,     0,     2,     1,     2,     4,     7,     5,     2,
       2,     2,     2,     2,     2,     2,     3,     2,     3,     2,
       2,     1,     1,     1,     1,     3,     3,     3,     3,     3,
       3,     3,     3,     3,     3,     3,     3,     2,     2,     2,
       3,     4,     4,     3,     1,     3,     1,     3,     1,     3
};


enum { YYENOMEM = -2 };

#define yyerrok         (yyerrstatus = 0)
#define yyclearin       (yychar = YYEMPTY)

#define YYACCEPT        goto yyacceptlab
#define YYABORT         goto yyabortlab
#define YYERROR         goto yyerrorlab
#define YYNOMEM         goto yyexhaustedlab


#define YYRECOVERING()  (!!yyerrstatus)

#define YYBACKUP(Token, Value)                                    \
  do                                                              \
    if (yychar == YYEMPTY)                                        \
      {                                                           \
        yychar = (Token);                                         \
        yylval = (Value);                                         \
        YYPOPSTACK (yylen);                                       \
        yystate = *yyssp;                                         \
        goto yybackup;                                            \
      }                                                           \
    else                                                          \
      {                                                           \
        yyerror (YY_("syntax error: cannot back up")); \
        YYERROR;                                                  \
      }                                                           \
  while (0)

/* Backward compatibility with an undocumented macro.
   Use YYerror or YYUNDEF. */
#define YYERRCODE YYUNDEF


/* Enable debugging if requested.  */
#if YYDEBUG

# ifndef YYFPRINTF
#  include <stdio.h> /* INFRINGES ON USER NAME SPACE */
#  define YYFPRINTF fprintf
# endif

# define YYDPRINTF(Args)                        \
do {                                            \
  if (yydebug)                                  \
    YYFPRINTF Args;                             \
} while (0)




# define YY_SYMBOL_PRINT(Title, Kind, Value, Location)                    \
do {                                                                      \
  if (yydebug)                                                            \
    {                                                                     \
      YYFPRINTF (stderr, "%s ", Title);                                   \
      yy_symbol_print (stderr,                                            \
                  Kind, Value); \
      YYFPRINTF (stderr, "\n");                                           \
    }                                                                     \
} while (0)


/*-----------------------------------.
| Print this symbol's value on YYO.  |
`-----------------------------------*/

static void
yy_symbol_value_print (FILE *yyo,
                       yysymbol_kind_t yykind, YYSTYPE const * const yyvaluep)
{
  FILE *yyoutput = yyo;
  YY_USE (yyoutput);
  if (!yyvaluep)
    return;
  YY_IGNORE_MAYBE_UNINITIALIZED_BEGIN
  YY_USE (yykind);
  YY_IGNORE_MAYBE_UNINITIALIZED_END
}


/*---------------------------.
| Print this symbol on YYO.  |
`---------------------------*/

static void
yy_symbol_print (FILE *yyo,
                 yysymbol_kind_t yykind, YYSTYPE const * const yyvaluep)
{
  YYFPRINTF (yyo, "%s %s (",
             yykind < YYNTOKENS ? "token" : "nterm", yysymbol_name (yykind));

  yy_symbol_value_print (yyo, yykind, yyvaluep);
  YYFPRINTF (yyo, ")");
}

/*------------------------------------------------------------------.
| yy_stack_print -- Print the state stack from its BOTTOM up to its |
| TOP (included).                                                   |
`------------------------------------------------------------------*/

static void
yy_stack_print (yy_state_t *yybottom, yy_state_t *yytop)
{
  YYFPRINTF (stderr, "Stack now");
  for (; yybottom <= yytop; yybottom++)
    {
      int yybot = *yybottom;
      YYFPRINTF (stderr, " %d", yybot);
    }
  YYFPRINTF (stderr, "\n");
}

# define YY_STACK_PRINT(Bottom, Top)                            \
do {                                                            \
  if (yydebug)                                                  \
    yy_stack_print ((Bottom), (Top));                           \
} while (0)


/*------------------------------------------------.
| Report that the YYRULE is going to be reduced.  |
`------------------------------------------------*/

static void
yy_reduce_print (yy_state_t *yyssp, YYSTYPE *yyvsp,
                 int yyrule)
{
  int yylno = yyrline[yyrule];
  int yynrhs = yyr2[yyrule];
  int yyi;
  YYFPRINTF (stderr, "Reducing stack by rule %d (line %d):\n",
             yyrule - 1, yylno);
  /* The symbols being reduced.  */
  for (yyi = 0; yyi < yynrhs; yyi++)
    {
      YYFPRINTF (stderr, "   $%d = ", yyi + 1);
      yy_symbol_print (stderr,
                       YY_ACCESSING_SYMBOL (+yyssp[yyi + 1 - yynrhs]),
                       &yyvsp[(yyi + 1) - (yynrhs)]);
      YYFPRINTF (stderr, "\n");
    }
}

# define YY_REDUCE_PRINT(Rule)          \
do {                                    \
  if (yydebug)                          \
    yy_reduce_print (yyssp, yyvsp, Rule); \
} while (0)

/* Nonzero means print parse trace.  It is left uninitialized so that
   multiple parsers can coexist.  */
int yydebug;
#else /* !YYDEBUG */
# define YYDPRINTF(Args) ((void) 0)
# define YY_SYMBOL_PRINT(Title, Kind, Value, Location)
# define YY_STACK_PRINT(Bottom, Top)
# define YY_REDUCE_PRINT(Rule)
#endif /* !YYDEBUG */


/* YYINITDEPTH -- initial size of the parser's stacks.  */
#ifndef YYINITDEPTH
# define YYINITDEPTH 200
#endif

/* YYMAXDEPTH -- maximum size the stacks can grow to (effective only
   if the built-in stack extension method is used).

   Do not make this value too large; the results are undefined if
   YYSTACK_ALLOC_MAXIMUM < YYSTACK_BYTES (YYMAXDEPTH)
   evaluated with infinite-precision integer arithmetic.  */

#ifndef YYMAXDEPTH
# define YYMAXDEPTH 10000
#endif






/*-----------------------------------------------.
| Release the memory associated to this symbol.  |
`-----------------------------------------------*/

static void
yydestruct (const char *yymsg,
            yysymbol_kind_t yykind, YYSTYPE *yyvaluep)
{
  YY_USE (yyvaluep);
  if (!yymsg)
    yymsg = "Deleting";
  YY_SYMBOL_PRINT (yymsg, yykind, yyvaluep, yylocationp);

  YY_IGNORE_MAYBE_UNINITIALIZED_BEGIN
  YY_USE (yykind);
  YY_IGNORE_MAYBE_UNINITIALIZED_END
}


/* Lookahead token kind.  */
int yychar;

/* The semantic value of the lookahead symbol.  */
YYSTYPE yylval;
/* Number of syntax errors so far.  */
int yynerrs;




/*----------.
| yyparse.  |
`----------*/

int
yyparse (void)
{
    yy_state_fast_t yystate = 0;
    /* Number of tokens to shift before error messages enabled.  */
    int yyerrstatus = 0;

    /* Refer to the stacks through separate pointers, to allow yyoverflow
       to reallocate them elsewhere.  */

    /* Their size.  */
    YYPTRDIFF_T yystacksize = YYINITDEPTH;

    /* The state stack: array, bottom, top.  */
    yy_state_t yyssa[YYINITDEPTH];
    yy_state_t *yyss = yyssa;
    yy_state_t *yyssp = yyss;

    /* The semantic value stack: array, bottom, top.  */
    YYSTYPE yyvsa[YYINITDEPTH];
    YYSTYPE *yyvs = yyvsa;
    YYSTYPE *yyvsp = yyvs;

  int yyn;
  /* The return value of yyparse.  */
  int yyresult;
  /* Lookahead symbol kind.  */
  yysymbol_kind_t yytoken = YYSYMBOL_YYEMPTY;
  /* The variables used to return semantic value and location from the
     action routines.  */
  YYSTYPE yyval;



#define YYPOPSTACK(N)   (yyvsp -= (N), yyssp -= (N))

  /* The number of symbols on the RHS of the reduced rule.
     Keep to zero when no symbol should be popped.  */
  int yylen = 0;

  YYDPRINTF ((stderr, "Starting parse\n"));

  yychar = YYEMPTY; /* Cause a token to be read.  */

  goto yysetstate;


/*------------------------------------------------------------.
| yynewstate -- push a new state, which is found in yystate.  |
`------------------------------------------------------------*/
yynewstate:
  /* In all cases, when you get here, the value and location stacks
     have just been pushed.  So pushing a state here evens the stacks.  */
  yyssp++;


/*--------------------------------------------------------------------.
| yysetstate -- set current state (the top of the stack) to yystate.  |
`--------------------------------------------------------------------*/
yysetstate:
  YYDPRINTF ((stderr, "Entering state %d\n", yystate));
  YY_ASSERT (0 <= yystate && yystate < YYNSTATES);
  YY_IGNORE_USELESS_CAST_BEGIN
  *yyssp = YY_CAST (yy_state_t, yystate);
  YY_IGNORE_USELESS_CAST_END
  YY_STACK_PRINT (yyss, yyssp);

  if (yyss + yystacksize - 1 <= yyssp)
#if !defined yyoverflow && !defined YYSTACK_RELOCATE
    YYNOMEM;
#else
    {
      /* Get the current used size of the three stacks, in elements.  */
      YYPTRDIFF_T yysize = yyssp - yyss + 1;

# if defined yyoverflow
      {
        /* Give user a chance to reallocate the stack.  Use copies of
           these so that the &'s don't force the real ones into
           memory.  */
        yy_state_t *yyss1 = yyss;
        YYSTYPE *yyvs1 = yyvs;

        /* Each stack pointer address is followed by the size of the
           data in use in that stack, in bytes.  This used to be a
           conditional around just the two extra args, but that might
           be undefined if yyoverflow is a macro.  */
        yyoverflow (YY_("memory exhausted"),
                    &yyss1, yysize * YYSIZEOF (*yyssp),
                    &yyvs1, yysize * YYSIZEOF (*yyvsp),
                    &yystacksize);
        yyss = yyss1;
        yyvs = yyvs1;
      }
# else /* defined YYSTACK_RELOCATE */
      /* Extend the stack our own way.  */
      if (YYMAXDEPTH <= yystacksize)
        YYNOMEM;
      yystacksize *= 2;
      if (YYMAXDEPTH < yystacksize)
        yystacksize = YYMAXDEPTH;

      {
        yy_state_t *yyss1 = yyss;
        union yyalloc *yyptr =
          YY_CAST (union yyalloc *,
                   YYSTACK_ALLOC (YY_CAST (YYSIZE_T, YYSTACK_BYTES (yystacksize))));
        if (! yyptr)
          YYNOMEM;
        YYSTACK_RELOCATE (yyss_alloc, yyss);
        YYSTACK_RELOCATE (yyvs_alloc, yyvs);
#  undef YYSTACK_RELOCATE
        if (yyss1 != yyssa)
          YYSTACK_FREE (yyss1);
      }
# endif

      yyssp = yyss + yysize - 1;
      yyvsp = yyvs + yysize - 1;

      YY_IGNORE_USELESS_CAST_BEGIN
      YYDPRINTF ((stderr, "Stack size increased to %ld\n",
                  YY_CAST (long, yystacksize)));
      YY_IGNORE_USELESS_CAST_END

      if (yyss + yystacksize - 1 <= yyssp)
        YYABORT;
    }
#endif /* !defined yyoverflow && !defined YYSTACK_RELOCATE */


  if (yystate == YYFINAL)
    YYACCEPT;

  goto yybackup;


/*-----------.
| yybackup.  |
`-----------*/
yybackup:
  /* Do appropriate processing given the current state.  Read a
     lookahead token if we need one and don't already have one.  */

  /* First try to decide what to do without reference to lookahead token.  */
  yyn = yypact[yystate];
  if (yypact_value_is_default (yyn))
    goto yydefault;

  /* Not known => get a lookahead token if don't already have one.  */

  /* YYCHAR is either empty, or end-of-input, or a valid lookahead.  */
  if (yychar == YYEMPTY)
    {
      YYDPRINTF ((stderr, "Reading a token\n"));
      yychar = yylex ();
    }

  if (yychar <= YYEOF)
    {
      yychar = YYEOF;
      yytoken = YYSYMBOL_YYEOF;
      YYDPRINTF ((stderr, "Now at end of input.\n"));
    }
  else if (yychar == YYerror)
    {
      /* The scanner already issued an error message, process directly
         to error recovery.  But do not keep the error token as
         lookahead, it is too special and may lead us to an endless
         loop in error recovery. */
      yychar = YYUNDEF;
      yytoken = YYSYMBOL_YYerror;
      goto yyerrlab1;
    }
  else
    {
      yytoken = YYTRANSLATE (yychar);
      YY_SYMBOL_PRINT ("Next token is", yytoken, &yylval, &yylloc);
    }

  /* If the proper action on seeing token YYTOKEN is to reduce or to
     detect an error, take that action.  */
  yyn += yytoken;
  if (yyn < 0 || YYLAST < yyn || yycheck[yyn] != yytoken)
    goto yydefault;
  yyn = yytable[yyn];
  if (yyn <= 0)
    {
      if (yytable_value_is_error (yyn))
        goto yyerrlab;
      yyn = -yyn;
      goto yyreduce;
    }

  /* Count tokens shifted since error; after three, turn off error
     status.  */
  if (yyerrstatus)
    yyerrstatus--;

  /* Shift the lookahead token.  */
  YY_SYMBOL_PRINT ("Shifting", yytoken, &yylval, &yylloc);
  yystate = yyn;
  YY_IGNORE_MAYBE_UNINITIALIZED_BEGIN
  *++yyvsp = yylval;
  YY_IGNORE_MAYBE_UNINITIALIZED_END

  /* Discard the shifted token.  */
  yychar = YYEMPTY;
  goto yynewstate;


/*-----------------------------------------------------------.
| yydefault -- do the default action for the current state.  |
`-----------------------------------------------------------*/
yydefault:
  yyn = yydefact[yystate];
  if (yyn == 0)
    goto yyerrlab;
  goto yyreduce;


/*-----------------------------.
| yyreduce -- do a reduction.  |
`-----------------------------*/
yyreduce:
  /* yyn is the number of a rule to reduce with.  */
  yylen = yyr2[yyn];

  /* If YYLEN is nonzero, implement the default value of the action:
     '$$ = $1'.

     Otherwise, the following line sets YYVAL to garbage.
     This behavior is undocumented and Bison
     users should not rely upon it.  Assigning to YYVAL
     unconditionally makes the parser a bit smaller, and it avoids a
     GCC warning that YYVAL may be used uninitialized.  */
  yyval = yyvsp[1-yylen];


  YY_REDUCE_PRINT (yyn);
  switch (yyn)
    {
  case 3: /* input: input line  */
#line 1195 "calc.y"
                            { err_reported = 0; prompt(); }
#line 2458 "y.tab.c"
    break;

  case 5: /* line: expr '\n'  */
#line 1200 "calc.y"
                                         { exec_expr((yyvsp[-1].node)); }
#line 2464 "y.tab.c"
    break;

  case 6: /* line: VAR '=' expr '\n'  */
#line 1201 "calc.y"
                                         { exec_assign((yyvsp[-3].sval), (yyvsp[-1].node)); }
#line 2470 "y.tab.c"
    break;

  case 7: /* line: VAR '(' arglist ')' '=' expr '\n'  */
#line 1202 "calc.y"
                                         { exec_defun((yyvsp[-6].sval), (yyvsp[-4].list), (yyvsp[-1].node)); }
#line 2476 "y.tab.c"
    break;

  case 8: /* line: DISPFN '(' expr ')' '\n'  */
#line 1203 "calc.y"
                                         { exec_disp((yyvsp[-4].sval), (yyvsp[-2].node)); }
#line 2482 "y.tab.c"
    break;

  case 9: /* line: DEG '\n'  */
#line 1204 "calc.y"
                            { deg_mode = 1; puts("Angle mode: degrees"); }
#line 2488 "y.tab.c"
    break;

  case 10: /* line: RAD '\n'  */
#line 1205 "calc.y"
                            { deg_mode = 0; puts("Angle mode: radians"); }
#line 2494 "y.tab.c"
    break;

  case 11: /* line: HELP '\n'  */
#line 1206 "calc.y"
                            { print_help(); }
#line 2500 "y.tab.c"
    break;

  case 12: /* line: VARS '\n'  */
#line 1207 "calc.y"
                            { print_vars(); }
#line 2506 "y.tab.c"
    break;

  case 13: /* line: CLEAR '\n'  */
#line 1208 "calc.y"
                            { nvars = 0; nuf = 0; puts("Variables cleared"); }
#line 2512 "y.tab.c"
    break;

  case 14: /* line: MC '\n'  */
#line 1209 "calc.y"
                            { memory = 0; puts("Memory cleared"); }
#line 2518 "y.tab.c"
    break;

  case 15: /* line: MPLUS '\n'  */
#line 1210 "calc.y"
                            { exec_mem(1, NULL); }
#line 2524 "y.tab.c"
    break;

  case 16: /* line: MPLUS expr '\n'  */
#line 1211 "calc.y"
                            { exec_mem(1, (yyvsp[-1].node)); }
#line 2530 "y.tab.c"
    break;

  case 17: /* line: MMINUS '\n'  */
#line 1212 "calc.y"
                            { exec_mem(-1, NULL); }
#line 2536 "y.tab.c"
    break;

  case 18: /* line: MMINUS expr '\n'  */
#line 1213 "calc.y"
                            { exec_mem(-1, (yyvsp[-1].node)); }
#line 2542 "y.tab.c"
    break;

  case 19: /* line: QUIT '\n'  */
#line 1214 "calc.y"
                            { if (interactive) puts("Goodbye!"); exit(0); }
#line 2548 "y.tab.c"
    break;

  case 20: /* line: error '\n'  */
#line 1215 "calc.y"
                            { yyerrok; }
#line 2554 "y.tab.c"
    break;

  case 21: /* expr: NUMBER  */
#line 1219 "calc.y"
                            { (yyval.node) = mk_num((yyvsp[0].dval)); }
#line 2560 "y.tab.c"
    break;

  case 22: /* expr: ANS  */
#line 1220 "calc.y"
                            { (yyval.node) = newnode(N_ANS); }
#line 2566 "y.tab.c"
    break;

  case 23: /* expr: MEMR  */
#line 1221 "calc.y"
                            { (yyval.node) = newnode(N_MEM); }
#line 2572 "y.tab.c"
    break;

  case 24: /* expr: VAR  */
#line 1222 "calc.y"
                            { (yyval.node) = mk_var((yyvsp[0].sval)); }
#line 2578 "y.tab.c"
    break;

  case 25: /* expr: expr '+' expr  */
#line 1223 "calc.y"
                            { (yyval.node) = mk_bin('+', (yyvsp[-2].node), (yyvsp[0].node)); }
#line 2584 "y.tab.c"
    break;

  case 26: /* expr: expr '-' expr  */
#line 1224 "calc.y"
                            { (yyval.node) = mk_bin('-', (yyvsp[-2].node), (yyvsp[0].node)); }
#line 2590 "y.tab.c"
    break;

  case 27: /* expr: expr '*' expr  */
#line 1225 "calc.y"
                            { (yyval.node) = mk_bin('*', (yyvsp[-2].node), (yyvsp[0].node)); }
#line 2596 "y.tab.c"
    break;

  case 28: /* expr: expr '/' expr  */
#line 1226 "calc.y"
                            { (yyval.node) = mk_bin('/', (yyvsp[-2].node), (yyvsp[0].node)); }
#line 2602 "y.tab.c"
    break;

  case 29: /* expr: expr '%' expr  */
#line 1227 "calc.y"
                            { (yyval.node) = mk_bin('%', (yyvsp[-2].node), (yyvsp[0].node)); }
#line 2608 "y.tab.c"
    break;

  case 30: /* expr: expr '^' expr  */
#line 1228 "calc.y"
                            { (yyval.node) = mk_bin('^', (yyvsp[-2].node), (yyvsp[0].node)); }
#line 2614 "y.tab.c"
    break;

  case 31: /* expr: expr '<' expr  */
#line 1229 "calc.y"
                            { (yyval.node) = mk_bin('<', (yyvsp[-2].node), (yyvsp[0].node)); }
#line 2620 "y.tab.c"
    break;

  case 32: /* expr: expr '>' expr  */
#line 1230 "calc.y"
                            { (yyval.node) = mk_bin('>', (yyvsp[-2].node), (yyvsp[0].node)); }
#line 2626 "y.tab.c"
    break;

  case 33: /* expr: expr LE expr  */
#line 1231 "calc.y"
                            { (yyval.node) = mk_bin(OP_LE, (yyvsp[-2].node), (yyvsp[0].node)); }
#line 2632 "y.tab.c"
    break;

  case 34: /* expr: expr GE expr  */
#line 1232 "calc.y"
                            { (yyval.node) = mk_bin(OP_GE, (yyvsp[-2].node), (yyvsp[0].node)); }
#line 2638 "y.tab.c"
    break;

  case 35: /* expr: expr EQ expr  */
#line 1233 "calc.y"
                            { (yyval.node) = mk_bin(OP_EQ, (yyvsp[-2].node), (yyvsp[0].node)); }
#line 2644 "y.tab.c"
    break;

  case 36: /* expr: expr NE expr  */
#line 1234 "calc.y"
                            { (yyval.node) = mk_bin(OP_NE, (yyvsp[-2].node), (yyvsp[0].node)); }
#line 2650 "y.tab.c"
    break;

  case 37: /* expr: expr '!'  */
#line 1235 "calc.y"
                            { (yyval.node) = mk_un(N_FACT, (yyvsp[-1].node)); }
#line 2656 "y.tab.c"
    break;

  case 38: /* expr: '-' expr  */
#line 1236 "calc.y"
                            { (yyval.node) = mk_un(N_NEG, (yyvsp[0].node)); }
#line 2662 "y.tab.c"
    break;

  case 39: /* expr: '+' expr  */
#line 1237 "calc.y"
                            { (yyval.node) = (yyvsp[0].node); }
#line 2668 "y.tab.c"
    break;

  case 40: /* expr: '(' expr ')'  */
#line 1238 "calc.y"
                            { (yyval.node) = (yyvsp[-1].node); }
#line 2674 "y.tab.c"
    break;

  case 41: /* expr: FUNC '(' arglist ')'  */
#line 1239 "calc.y"
                            { (yyval.node) = mk_call(N_CALL, (yyvsp[-3].sval), (yyvsp[-1].list)); }
#line 2680 "y.tab.c"
    break;

  case 42: /* expr: VAR '(' arglist ')'  */
#line 1240 "calc.y"
                            { (yyval.node) = mk_call(N_UCALL, (yyvsp[-3].sval), (yyvsp[-1].list)); }
#line 2686 "y.tab.c"
    break;

  case 43: /* expr: '[' mrows ']'  */
#line 1241 "calc.y"
                            { (yyval.node) = mk_matrix((yyvsp[-1].mat)); }
#line 2692 "y.tab.c"
    break;

  case 44: /* arglist: expr  */
#line 1245 "calc.y"
                            { (yyval.list) = nl_new((yyvsp[0].node)); }
#line 2698 "y.tab.c"
    break;

  case 45: /* arglist: arglist ',' expr  */
#line 1246 "calc.y"
                            { (yyval.list) = nl_add((yyvsp[-2].list), (yyvsp[0].node)); }
#line 2704 "y.tab.c"
    break;

  case 46: /* mrow: expr  */
#line 1250 "calc.y"
                            { (yyval.list) = nl_new((yyvsp[0].node)); }
#line 2710 "y.tab.c"
    break;

  case 47: /* mrow: mrow ',' expr  */
#line 1251 "calc.y"
                            { (yyval.list) = nl_add((yyvsp[-2].list), (yyvsp[0].node)); }
#line 2716 "y.tab.c"
    break;

  case 48: /* mrows: mrow  */
#line 1255 "calc.y"
                            {
                              (yyval.mat) = malloc(sizeof(MatB));
                              (yyval.mat)->el = (yyvsp[0].list); (yyval.mat)->rows = 1; (yyval.mat)->cols = (yyvsp[0].list)->n;
                              if ((yyval.mat)->cols > MAXDIM) { yyerror("matrix too large (max 20 x 20)"); YYERROR; }
                            }
#line 2726 "y.tab.c"
    break;

  case 49: /* mrows: mrows ';' mrow  */
#line 1260 "calc.y"
                            {
                              if ((yyvsp[0].list)->n != (yyvsp[-2].mat)->cols) { yyerror("matrix rows must have the same length"); YYERROR; }
                              for (int i = 0; i < (yyvsp[0].list)->n; i++) nl_add((yyvsp[-2].mat)->el, (yyvsp[0].list)->v[i]);
                              (yyvsp[-2].mat)->rows++;
                              if ((yyvsp[-2].mat)->rows > MAXDIM) { yyerror("matrix too large (max 20 x 20)"); YYERROR; }
                              (yyval.mat) = (yyvsp[-2].mat);
                            }
#line 2738 "y.tab.c"
    break;


#line 2742 "y.tab.c"

      default: break;
    }
  /* User semantic actions sometimes alter yychar, and that requires
     that yytoken be updated with the new translation.  We take the
     approach of translating immediately before every use of yytoken.
     One alternative is translating here after every semantic action,
     but that translation would be missed if the semantic action invokes
     YYABORT, YYACCEPT, or YYERROR immediately after altering yychar or
     if it invokes YYBACKUP.  In the case of YYABORT or YYACCEPT, an
     incorrect destructor might then be invoked immediately.  In the
     case of YYERROR or YYBACKUP, subsequent parser actions might lead
     to an incorrect destructor call or verbose syntax error message
     before the lookahead is translated.  */
  YY_SYMBOL_PRINT ("-> $$ =", YY_CAST (yysymbol_kind_t, yyr1[yyn]), &yyval, &yyloc);

  YYPOPSTACK (yylen);
  yylen = 0;

  *++yyvsp = yyval;

  /* Now 'shift' the result of the reduction.  Determine what state
     that goes to, based on the state we popped back to and the rule
     number reduced by.  */
  {
    const int yylhs = yyr1[yyn] - YYNTOKENS;
    const int yyi = yypgoto[yylhs] + *yyssp;
    yystate = (0 <= yyi && yyi <= YYLAST && yycheck[yyi] == *yyssp
               ? yytable[yyi]
               : yydefgoto[yylhs]);
  }

  goto yynewstate;


/*--------------------------------------.
| yyerrlab -- here on detecting error.  |
`--------------------------------------*/
yyerrlab:
  /* Make sure we have latest lookahead translation.  See comments at
     user semantic actions for why this is necessary.  */
  yytoken = yychar == YYEMPTY ? YYSYMBOL_YYEMPTY : YYTRANSLATE (yychar);
  /* If not already recovering from an error, report this error.  */
  if (!yyerrstatus)
    {
      ++yynerrs;
      yyerror (YY_("syntax error"));
    }

  if (yyerrstatus == 3)
    {
      /* If just tried and failed to reuse lookahead token after an
         error, discard it.  */

      if (yychar <= YYEOF)
        {
          /* Return failure if at end of input.  */
          if (yychar == YYEOF)
            YYABORT;
        }
      else
        {
          yydestruct ("Error: discarding",
                      yytoken, &yylval);
          yychar = YYEMPTY;
        }
    }

  /* Else will try to reuse lookahead token after shifting the error
     token.  */
  goto yyerrlab1;


/*---------------------------------------------------.
| yyerrorlab -- error raised explicitly by YYERROR.  |
`---------------------------------------------------*/
yyerrorlab:
  /* Pacify compilers when the user code never invokes YYERROR and the
     label yyerrorlab therefore never appears in user code.  */
  if (0)
    YYERROR;
  ++yynerrs;

  /* Do not reclaim the symbols of the rule whose action triggered
     this YYERROR.  */
  YYPOPSTACK (yylen);
  yylen = 0;
  YY_STACK_PRINT (yyss, yyssp);
  yystate = *yyssp;
  goto yyerrlab1;


/*-------------------------------------------------------------.
| yyerrlab1 -- common code for both syntax error and YYERROR.  |
`-------------------------------------------------------------*/
yyerrlab1:
  yyerrstatus = 3;      /* Each real token shifted decrements this.  */

  /* Pop stack until we find a state that shifts the error token.  */
  for (;;)
    {
      yyn = yypact[yystate];
      if (!yypact_value_is_default (yyn))
        {
          yyn += YYSYMBOL_YYerror;
          if (0 <= yyn && yyn <= YYLAST && yycheck[yyn] == YYSYMBOL_YYerror)
            {
              yyn = yytable[yyn];
              if (0 < yyn)
                break;
            }
        }

      /* Pop the current state because it cannot handle the error token.  */
      if (yyssp == yyss)
        YYABORT;


      yydestruct ("Error: popping",
                  YY_ACCESSING_SYMBOL (yystate), yyvsp);
      YYPOPSTACK (1);
      yystate = *yyssp;
      YY_STACK_PRINT (yyss, yyssp);
    }

  YY_IGNORE_MAYBE_UNINITIALIZED_BEGIN
  *++yyvsp = yylval;
  YY_IGNORE_MAYBE_UNINITIALIZED_END


  /* Shift the error token.  */
  YY_SYMBOL_PRINT ("Shifting", YY_ACCESSING_SYMBOL (yyn), yyvsp, yylsp);

  yystate = yyn;
  goto yynewstate;


/*-------------------------------------.
| yyacceptlab -- YYACCEPT comes here.  |
`-------------------------------------*/
yyacceptlab:
  yyresult = 0;
  goto yyreturnlab;


/*-----------------------------------.
| yyabortlab -- YYABORT comes here.  |
`-----------------------------------*/
yyabortlab:
  yyresult = 1;
  goto yyreturnlab;


/*-----------------------------------------------------------.
| yyexhaustedlab -- YYNOMEM (memory exhaustion) comes here.  |
`-----------------------------------------------------------*/
yyexhaustedlab:
  yyerror (YY_("memory exhausted"));
  yyresult = 2;
  goto yyreturnlab;


/*----------------------------------------------------------.
| yyreturnlab -- parsing is finished, clean up and return.  |
`----------------------------------------------------------*/
yyreturnlab:
  if (yychar != YYEMPTY)
    {
      /* Make sure we have latest lookahead translation.  See comments at
         user semantic actions for why this is necessary.  */
      yytoken = YYTRANSLATE (yychar);
      yydestruct ("Cleanup: discarding lookahead",
                  yytoken, &yylval);
    }
  /* Do not reclaim the symbols of the rule whose action triggered
     this YYABORT or YYACCEPT.  */
  YYPOPSTACK (yylen);
  YY_STACK_PRINT (yyss, yyssp);
  while (yyssp != yyss)
    {
      yydestruct ("Cleanup: popping",
                  YY_ACCESSING_SYMBOL (+*yyssp), yyvsp);
      YYPOPSTACK (1);
    }
#ifndef yyoverflow
  if (yyss != yyssa)
    YYSTACK_FREE (yyss);
#endif

  return yyresult;
}

#line 1269 "calc.y"


void yyerror(const char *msg) { report(msg); }

int main(void) {
    interactive = isatty(fileno(stdin));
    srand((unsigned)time(NULL));
    last_ans = sv(0);
    if (interactive) {
        puts("Scientific Calculator using Lex and Yacc");
        puts("Type 'help' for features, 'quit' to exit.");
    }
    prompt();
    yyparse();
    if (interactive) putchar('\n');
    return 0;
}
