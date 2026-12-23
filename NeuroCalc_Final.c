/*
 * ============================================================================
 *  NEUROCALC-C : Function-Based Scientific Calculator & Recursive Math Engine
 *  Course      : 26GE005 Problem Solving Using C - Mini Project (Topic 11)
 *  Concepts    : Functions, Direct and Indirect Recursion, <math.h>,
 *                Structures, Pointers, Error Handling
 *  Compile     : gcc -std=c11 -Wall -Wextra -Wpedantic -O2 NeuroCalc_Final.c -o calc -lm
 * ============================================================================
 */

#include <ctype.h>
#include <errno.h>
#include <float.h>
#include <fenv.h>
#include <limits.h>
#include <inttypes.h>
#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* Portable mathematical constants */
#define CALC_PI       3.14159265358979323846
#define CALC_E        2.71828182845904523536
#define MAX_EXPR_LEN  256
#define MAX_HISTORY   20
#define PLOT_WIDTH    64
#define PLOT_HEIGHT   21
#define MAX_REC_DEPTH 64
#define MAX_FACTORIAL 20
#define MAX_COMBINATION 30
#define MAX_FIB_INDEX 35
/* A double interval can span over 2000 binary orders of magnitude.
 * Use blocks of steps to keep the recursive stack small. */
#define MAX_BISECTION_STEPS 2176
#define BISECTION_BLOCK 32
#define SAFE_INTEGER 9007199254740991ULL

/* ============================================================================
 *  DATA STRUCTURES
 * ============================================================================
 */

typedef struct {
    char expression[MAX_EXPR_LEN + 16];
    double result;
    int degrees;
} HistoryEntry;

typedef struct {
    int angleInDegrees;   /* 1 = DEG, 0 = RAD */
    int traceRecursion;   /* 1 = Print live recursion tree, 0 = Silent */
    double ans;           /* Previous result (ANS) */
    double varX;          /* User variable x */
    double varY;          /* User variable y */
    double varZ;          /* User variable z */
    HistoryEntry history[MAX_HISTORY];
    int historyNext;      /* Slot for the next successful calculation */
    int historyCount;
} CalcState;

typedef struct {
    const char *start;    /* Start of expression, for error columns */
    const char *src;      /* Pointer to current character in expression */
    int depth;            /* Current recursion depth for Brain View trace */
    int error;            /* Non-zero if syntax or math domain error occurs */
    char errorMsg[128];   /* Human-readable error explanation */
    const CalcState *state;
    int useOverrideX;     /* 1 when plotting/solving for temporary x value */
    double overrideX;
} Parser;

typedef enum {
    LINE_END,
    LINE_OK,
    LINE_INVALID
} LineStatus;

/* ============================================================================
 *  UTILITY & INPUT HELPERS
 * ============================================================================
 */

static LineStatus readLine(char *buf, size_t size) {
    size_t len = 0;
    int tooLong = 0;
    int containsNull = 0;
    int ch;

    fflush(stdout);
    while ((ch = getchar()) != '\n' && ch != EOF) {
        if (ch == '\r') {
            int next = getchar();
            if (next == '\n' || next == EOF) {
                ch = next;
                break;
            }
            ungetc(next, stdin);
        }

        if (ch == '\0') {
            containsNull = 1;
        }
        if (len < size - 1) {
            buf[len++] = (char)ch;
        } else {
            tooLong = 1;
        }
    }

    buf[len] = '\0';
    if (ch == EOF && (ferror(stdin) || len == 0)) {
        return LINE_END;
    }
    if (tooLong || containsNull) {
        puts(tooLong ? "  [Error] Input line is too long." : "  [Error] Invalid character in input.");
        return LINE_INVALID;
    }
    return LINE_OK;
}

static int readInt(const char *prompt, int *out) {
    char buf[128];
    char *endptr = NULL;
    printf("%s", prompt);
    if (readLine(buf, sizeof(buf)) != LINE_OK) {
        return 0;
    }
    errno = 0;
    long val = strtol(buf, &endptr, 10);
    if (endptr == buf || errno == ERANGE || val < INT_MIN || val > INT_MAX) {
        return 0;
    }
    while (isspace((unsigned char)*endptr)) {
        endptr++;
    }
    if (*endptr != '\0') {
        return 0;
    }
    *out = (int)val;
    return 1;
}

/* Read integer digits directly so the lab can distinguish 2^53 from 2^53+1. */
static int readInt64(const char *prompt, int64_t *out) {
    char buf[128], *end;
    printf("%s", prompt);
    if (readLine(buf, sizeof(buf)) != LINE_OK) return 0;
    errno = 0;
    intmax_t n = strtoimax(buf, &end, 10);
    if (end == buf || errno == ERANGE || n < INT64_MIN || n > INT64_MAX) return 0;
    while (isspace((unsigned char)*end)) end++;
    if (*end) return 0;
    *out = (int64_t)n;
    return 1;
}

static int literalInRange(double value) {
    /* Some libraries set ERANGE even for a representable subnormal. */
    return isfinite(value) && !(errno == ERANGE && (value == 0.0 || fabs(value) >= DBL_MAX));
}

static int readDouble(const char *prompt, double *out) {
    char buf[128];
    char *endptr = NULL;
    printf("%s", prompt);
    if (readLine(buf, sizeof(buf)) != LINE_OK) {
        return 0;
    }
    errno = 0;
    double val = strtod(buf, &endptr);
    if (endptr == buf || !literalInRange(val)) {
        return 0;
    }
    while (isspace((unsigned char)*endptr)) {
        endptr++;
    }
    if (*endptr != '\0') {
        return 0;
    }
    *out = val;
    return 1;
}

static void recordHistory(CalcState *st, const char *expr, double val) {
    HistoryEntry *entry = &st->history[st->historyNext];
    snprintf(entry->expression, sizeof(entry->expression), "%s", expr);
    entry->result = val;
    entry->degrees = st->angleInDegrees;
    st->historyNext = (st->historyNext + 1) % MAX_HISTORY;
    if (st->historyCount < MAX_HISTORY) {
        st->historyCount++;
    }
    st->ans = val;
}

static void showHistory(const CalcState *st) {
    printf("\n================ CALCULATION HISTORY ================\n");
    if (st->historyCount == 0) {
        printf("  (No calculations recorded yet)\n");
    } else {
        int oldest = (st->historyNext + MAX_HISTORY - st->historyCount) % MAX_HISTORY;
        for (int i = 0; i < st->historyCount; i++) {
            const HistoryEntry *entry = &st->history[(oldest + i) % MAX_HISTORY];
            printf("  %2d) [%s] %-30s = %.17g\n",
                   i + 1, entry->degrees ? "DEG" : "RAD", entry->expression, entry->result);
        }
    }
    printf("=====================================================\n");
}

/* Keep exact special angles consistent across the expression engine and
 * the math explorer. Do not round arbitrary angles to nearby integers. */
static double inverseTrig(double a, const CalcState *st, char op) {
    if (st->angleInDegrees) {
        if (op == 's' && fabs(a) == 0.5) return copysign(30.0, a);
        if (op == 'c' && fabs(a) == 0.5) return a > 0 ? 60.0 : 120.0;
        if (op == 's' && fabs(a) == sqrt(0.5)) return copysign(45.0, a);
        if (op == 'c' && fabs(a) == sqrt(0.5)) return a > 0 ? 45.0 : 135.0;
        if (op == 't' && fabs(a) == 1.0) return copysign(45.0, a);
    }
    double v = op == 's' ? asin(a) : op == 'c' ? acos(a) : atan(a);
    return st->angleInDegrees ? v * (180.0 / CALC_PI) : v;
}

static double calculatorAtan2(double y, double x, const CalcState *st) {
    /* For extremely small y/x use atan(t) = t to double precision.
     * Scale before dividing so the radian intermediate cannot erase a
     * representable degree answer. */
    double angle;
    if (st->angleInDegrees && x > 0.0 && fabs(y) < x * 1e-150) {
        int ey, ex;
        double my = frexp(y, &ey), mx = frexp(x, &ex);
        angle = ldexp((my / mx) * (180.0 / CALC_PI), ey - ex);
    } else {
        angle = atan2(y, x);
        if (st->angleInDegrees) angle *= 180.0 / CALC_PI;
    }
    return (angle == 0.0 && y != 0.0) ? NAN : angle;
}

/* In DEG, reduce around the nearest multiple of 90 before conversion.
 * In RAD, recognize only exact double matches to small k*pi/2 constants.
 * Do not round a whole neighborhood of a pole to the pole itself. */
static int quarterTurn(double a, const CalcState *st, double *offset) {
    if (st->angleInDegrees) {
        double angle = remainder(a, 360.0);
        int q = (int)round(angle / 90.0);
        *offset = angle - q * 90.0;
        return (q + 4) % 4;
    }
    if (fabs(a) <= 1024.0 * (CALC_PI / 2.0)) {
        int q = (int)round(a / (CALC_PI / 2.0));
        if (a == q * (CALC_PI / 2.0)) {
            *offset = 0.0;
            return (q % 4 + 4) % 4;
        }
    }
    *offset = a;
    return -1; /* libm handles arbitrary radians, including huge arguments */
}

static double calculatorTrig(double a, const CalcState *st, char fn) {
    double offset;
    int q = quarterTurn(a, st, &offset);
    if (q < 0) {
        /* Match standard radian expressions such as pi/6 and 3*pi/4.
         * Keep the equality strict so a nearby input stays distinct. */
        if (fabs(a) <= 2.0 * CALC_PI) {
            int k = (int)round(a / (CALC_PI / 12.0));
            if (k != 0 && (k % 2 == 0 || k % 3 == 0) && k % 6 != 0 &&
                a == k * CALC_PI / 12.0) {
                static const CalcState deg = {.angleInDegrees = 1};
                return calculatorTrig(15.0 * k, &deg, fn);
            }
        }
        return fn == 's' ? sin(a) : fn == 'c' ? cos(a) : tan(a);
    }
    if (offset == 0.0) {
        static const double sine[] = {0, 1, 0, -1};
        if (fn == 't') return (q % 2) ? NAN : copysign(0.0, a);
        if (fn == 's' && !(q % 2)) return copysign(0.0, a);
        return sine[(q + (fn == 'c')) % 4];
    }
    double r = offset * (CALC_PI / 180.0);
    if (r == 0.0 && (fn == 's' || fn == 't')) return NAN;
    if (fn == 't') {
        double t = fabs(offset) == 45.0 ? copysign(1.0, offset) : tan(r);
        return (q % 2) ? -1.0 / t : t;
    }
    if (fn == 'c') q = (q + 1) % 4;
    double v;
    if (fabs(offset) == 45.0) {
        v = (q % 2) ? sqrt(0.5) : copysign(sqrt(0.5), offset);
    } else if (q % 2) {
        v = cos(r);
    } else {
        v = fabs(offset) == 30.0 ? copysign(0.5, offset) : sin(r);
    }
    return q >= 2 ? -v : v;
}

static double calculatorTan(double angle, const CalcState *st) {
    return calculatorTrig(angle, st, 't');
}

static void printBanner(const CalcState *st) {
    printf("\n+================================================================+\n");
    printf("|    NEUROCALC-C : Recursive Scientific Calculator & Math Lab    |\n");
    printf("+================================================================+\n");
    printf("  Mode: %-3s | Trace: %-3s | ANS: %.17g\n",
           st->angleInDegrees ? "DEG" : "RAD",
           st->traceRecursion ? "ON" : "OFF",
           st->ans);
    printf("  x=%.17g  y=%.17g  z=%.17g\n", st->varX, st->varY, st->varZ);
    printf("+================================================================+\n");
}

static void printMainMenu(const CalcState *st) {
    printBanner(st);
    printf("  1. Natural Expression Engine (Recursive Parser)\n");
    printf("  2. Math Library Explorer    (Trig, Hyp, Log, Power, Gamma, Erf)\n");
    printf("  3. Recursion Math Lab         (Factorial, nCr, FastPow, GCD, Fib, Base)\n");
    printf("  4. Taylor Series vs <math.h>  (Recursive Accuracy Duel)\n");
    printf("  5. ASCII Function Plotter     (Terminal Grapher for f(x))\n");
    printf("  6. Recursive Root Solver      (Bisection Method for f(x) = 0)\n");
    printf("  7. Variables, Modes & History (DEG/RAD, Trace, x/y/z, ANS)\n");
    printf("  8. Exit\n");
    printf("------------------------------------------------------------------\n");
}

/* ============================================================================
 *  DIRECT RECURSION ALGORITHMS
 * ============================================================================
 */

static unsigned long long recFactorial(int n) {
    if (n <= 1) {
        return 1ULL;
    }
    return (unsigned long long)n * recFactorial(n - 1);
}

static unsigned long long recCombination(int n, int r) {
    if (r == 0 || r == n) {
        return 1ULL;
    }
    if (r > n - r) {
        r = n - r;
    }
    /* C(n,r) = n * C(n-1,r-1) / r. The product fits for n <= 30. */
    return (unsigned long long)n * recCombination(n - 1, r - 1) / (unsigned long long)r;
}

static int multiplyUnsigned(unsigned long long a, unsigned long long b, unsigned long long *out) {
    if (a != 0 && b > ULLONG_MAX / a) {
        return 0;
    }
    *out = a * b;
    return 1;
}

static int recPermutation(int n, int r, unsigned long long *out) {
    if (r == 0) {
        *out = 1;
        return 1;
    }
    unsigned long long partial;
    return recPermutation(n - 1, r - 1, &partial) &&
           multiplyUnsigned((unsigned long long)n, partial, out);
}

static double recFastPow(double base, unsigned int exp) {
    if (exp == 0) {
        return 1.0;
    }
    double half = recFastPow(base, exp / 2);
    if (exp % 2 == 0) {
        return half * half;
    }
    return base * half * half;
}

static unsigned long long magnitude(int64_t value) {
    if (value < 0) {
        return (unsigned long long)(-(value + 1)) + 1;
    }
    return (unsigned long long)value;
}

static unsigned long long recGCD(unsigned long long a, unsigned long long b) {
    if (b == 0) {
        return a;
    }
    return recGCD(b, a % b);
}

static void recFibonacci(unsigned long long values[], int count) {
    if (count <= 2) {
        values[0] = 0;
        if (count == 2) {
            values[1] = 1;
        }
        return;
    }
    recFibonacci(values, count - 1);
    values[count - 1] = values[count - 2] + values[count - 3];
}

static void recPrintBase(unsigned long long n, int base) {
    const char digits[] = "0123456789ABCDEF";
    if (n >= (unsigned long long)base) {
        recPrintBase(n / (unsigned long long)base, base);
    }
    putchar(digits[n % (unsigned long long)base]);
}

static double recTaylorSin(double rad, int term, int maxTerms, double currentTerm) {
    if (term >= maxTerms) {
        return currentTerm;
    }
    double nextTerm = -currentTerm * rad * rad / ((2.0 * term) * (2.0 * term + 1.0));
    return currentTerm + recTaylorSin(rad, term + 1, maxTerms, nextTerm);
}

static double recTaylorCos(double rad, int term, int maxTerms, double currentTerm) {
    if (term >= maxTerms) {
        return currentTerm;
    }
    double nextTerm = -currentTerm * rad * rad / ((2.0 * term - 1.0) * (2.0 * term));
    return currentTerm + recTaylorCos(rad, term + 1, maxTerms, nextTerm);
}

static double recTaylorExp(double x, int term, int maxTerms, double currentTerm) {
    if (term >= maxTerms) {
        return currentTerm;
    }
    double nextTerm = currentTerm * x / (double)term;
    return currentTerm + recTaylorExp(x, term + 1, maxTerms, nextTerm);
}

/* ============================================================================
 *  RECURSIVE DESCENT EXPRESSION PARSER (MUTUAL RECURSION)
 *  Grammar:
 *    Expression -> Term ( ('+' | '-') Term )*
 *    Term       -> Unary ( ('*' | '/' | '%') Unary )*
 *    Unary      -> ('+' | '-') Unary | Power
 *    Power      -> Postfix ('^' Unary)?        [Right-associative]
 *    Postfix    -> Primary ('!')*
 *    Primary    -> Number | '(' Expression ')' | Identifier [ '(' Args ')' ]
 * ============================================================================
 */

static double parseExpression(Parser *p);
static double parseUnary(Parser *p);
static double parsePrimary(Parser *p);

static void skipSpaces(Parser *p) {
    while (*(p->src) && isspace((unsigned char)*(p->src))) {
        p->src++;
    }
}

static void setParserError(Parser *p, const char *msg) {
    if (!p->error) {
        p->error = 1;
        size_t column = (size_t)(p->src - p->start) + 1;
        snprintf(p->errorMsg, sizeof(p->errorMsg), "%s (column %zu)", msg, column);
    }
}

static int enterRecursion(Parser *p) {
    if (p->depth >= MAX_REC_DEPTH) {
        setParserError(p, "Recursion depth limit exceeded.");
        return 0;
    }
    p->depth++;
    return 1;
}

static void traceStep(const Parser *p, const char *rule, double val) {
    if (p->state->traceRecursion && !p->useOverrideX && !p->error) {
        for (int i = 0; i < p->depth; i++) {
            printf("  |");
        }
        printf("-> %-16s => %.10g\n", rule, val);
    }
}

static double parseTerm(Parser *p) {
    double left = parseUnary(p);
    while (!p->error) {
        skipSpaces(p);
        char op = *(p->src);
        if (op != '*' && op != '/' && op != '%') {
            break;
        }
        p->src++;
        double right = parseUnary(p);
        if (p->error) {
            return 0.0;
        }
        if (op != '*' && right == 0.0) {
            setParserError(p, "Division or modulo by zero.");
            return 0.0;
        }
        const char *rule;
        if (op == '*') {
            double before = left;
            left *= right;
            if (left == 0.0 && before != 0.0 && right != 0.0) {
                setParserError(p, "Product underflowed to zero.");
            }
            rule = "mul(*)";
        } else if (op == '/') {
            double before = left;
            left /= right;
            if (left == 0.0 && before != 0.0) {
                setParserError(p, "Quotient underflowed to zero.");
            }
            rule = "div(/)";
        } else {
            left = fmod(left, right);
            rule = "fmod(%)";
        }
        if (!isfinite(left)) {
            setParserError(p, "Numeric overflow in product or quotient.");
            return 0.0;
        }
        traceStep(p, rule, left);
    }
    return left;
}

static double parseExpression(Parser *p) {
    if (!enterRecursion(p)) {
        return 0.0;
    }
    double left = parseTerm(p);
    while (!p->error) {
        skipSpaces(p);
        char op = *(p->src);
        if (op != '+' && op != '-') {
            break;
        }
        p->src++;
        double right = parseTerm(p);
        if (p->error) {
            break;
        }
        left = (op == '+') ? (left + right) : (left - right);
        if (!isfinite(left)) {
            setParserError(p, "Numeric overflow in sum or difference.");
        }
        traceStep(p, (op == '+') ? "add(+)" : "sub(-)", left);
    }
    p->depth--;
    return left;
}

static double parsePostfix(Parser *p) {
    double val = parsePrimary(p);
    while (!p->error) {
        skipSpaces(p);
        if (*(p->src) == '!') {
            p->src++;
            if (val < 0.0 || val > MAX_FACTORIAL || trunc(val) != val) {
                setParserError(p, "Factorial (!) requires integer in range 0..20.");
                return 0.0;
            }
            val = (double)recFactorial((int)val);
            traceStep(p, "recFactorial(!)", val);
        } else {
            break;
        }
    }
    return val;
}

static double parsePower(Parser *p) {
    double base = parsePostfix(p);
    skipSpaces(p);
    if (p->error || *(p->src) != '^') {
        return base;
    }
    p->src++;
    if (!enterRecursion(p)) {
        return 0.0;
    }
    double exponent = parseUnary(p);
    p->depth--;
    if (p->error) {
        return 0.0;
    }
    double result = pow(base, exponent);
    if (result == 0.0 && base != 0.0) {
        setParserError(p, "Power underflowed to zero.");
        return 0.0;
    }
    if (!isfinite(result)) {
        setParserError(p, "Domain/overflow error in power operation.");
        return 0.0;
    }
    traceStep(p, "pow(^)", result);
    return result;
}

static double parseUnary(Parser *p) {
    skipSpaces(p);
    char sign = *(p->src);
    if (sign != '+' && sign != '-') {
        return parsePower(p);
    }
    p->src++;
    if (!enterRecursion(p)) {
        return 0.0;
    }
    double value = parseUnary(p);
    p->depth--;
    if (sign == '-') {
        value = -value;
        traceStep(p, "neg(-)", value);
    }
    return value;
}

static int doubleToInt64(double value, int64_t *out) {
    /* The strict upper bound is 2^63, which is exactly representable. */
    if (!isfinite(value) || value < -0x1p63 || value >= 0x1p63 || trunc(value) != value) {
        return 0;
    }
    *out = (int64_t)value;
    return 1;
}

static int doubleToInt(double value, int *out) {
    int64_t integer;
    if (!doubleToInt64(value, &integer) || integer < INT_MIN || integer > INT_MAX) {
        return 0;
    }
    *out = (int)integer;
    return 1;
}

/* Break products into mantissas and powers of two. For example,
 * L*C can overflow even when 1/(2*pi*sqrt(L*C)) is representable. */
static double filterHz(double a, double b, char kind) {
    int ea, eb;
    double ma = frexp(a, &ea), mb = frexp(b, &eb);
    if (kind == 'r') return ldexp(ma / (2.0 * CALC_PI * mb), ea - eb);
    int scale = ea + eb;
    double product = ma * mb;
    if (kind == 'l') {
        if (scale % 2 != 0) {
            product *= 2.0;
            scale--;
        }
        scale /= 2;
        product = sqrt(product);
    }
    return ldexp(1.0 / (2.0 * CALC_PI * product), -scale);
}

/* Some libm cube roots fall a single ulp away from an integer. Only snap
 * after verifying the integer power exactly in the safe integer range. */
static double realRoot(double a, int n) {
    if (n == 1 || a == 0.0) return a;
    if (n == 2) return sqrt(a);
    double r = n == 3 ? cbrt(a) : copysign(pow(fabs(a), 1.0 / n), a);
    if (n <= 53 && trunc(a) == a && fabs(a) <= (double)SAFE_INTEGER) {
        double k = round(r);
        if (recFastPow(k, (unsigned int)n) == a) return k;
    }
    return r;
}

/* A fused product and sum can cancel exactly. Distinguish cancellation
 * from a nonzero result too small to represent on IEEE-754 systems. */
static double checkedFma(double a, double b, double c) {
#ifdef FE_UNDERFLOW
    feclearexcept(FE_UNDERFLOW);
#endif
    double result = fma(a, b, c);
    if (result == 0.0) {
        if (c == 0.0 && a != 0.0 && b != 0.0) return NAN;
#ifdef FE_UNDERFLOW
        if (fetestexcept(FE_UNDERFLOW)) return NAN;
#endif
    }
    return result;
}

static double parseFunctionCall(Parser *p, const char *name) {
    double args[3] = {0.0, 0.0, 0.0};
    int argc = 0;

    skipSpaces(p);
    if (*(p->src) != ')') {
        while (!p->error) {
            if (argc >= 3) {
                setParserError(p, "Too many arguments to function.");
                return 0.0;
            }
            args[argc++] = parseExpression(p);
            skipSpaces(p);
            if (*(p->src) == ',') {
                p->src++;
            } else {
                break;
            }
        }
    }

    if (*(p->src) != ')') {
        setParserError(p, "Missing closing ')' in function call.");
        return 0.0;
    }
    p->src++; /* consume ')' */

    if (p->error) {
        return 0.0;
    }

    errno = 0;
    double res = 0.0;
    /* --- 1-argument <math.h> functions --- */
    if (argc == 1) {
        double a = args[0];
        if (strcmp(name, "sin") == 0)        res = calculatorTrig(a, p->state, 's');
        else if (strcmp(name, "cos") == 0)   res = calculatorTrig(a, p->state, 'c');
        else if (strcmp(name, "tan") == 0)   res = calculatorTan(a, p->state);
        else if (strcmp(name, "asin") == 0)  res = inverseTrig(a, p->state, 's');
        else if (strcmp(name, "acos") == 0)  res = inverseTrig(a, p->state, 'c');
        else if (strcmp(name, "atan") == 0)  res = inverseTrig(a, p->state, 't');
        else if (strcmp(name, "sinh") == 0)  res = sinh(a);
        else if (strcmp(name, "cosh") == 0)  res = cosh(a);
        else if (strcmp(name, "tanh") == 0)  res = tanh(a);
        else if (strcmp(name, "asinh") == 0) res = asinh(a);
        else if (strcmp(name, "acosh") == 0) res = acosh(a);
        else if (strcmp(name, "atanh") == 0) res = atanh(a);
        else if (strcmp(name, "sqrt") == 0)  res = sqrt(a);
        else if (strcmp(name, "cbrt") == 0)  res = realRoot(a, 3);
        else if (strcmp(name, "exp") == 0)   res = exp(a);
        else if (strcmp(name, "exp2") == 0)  res = exp2(a);
        else if (strcmp(name, "expm1") == 0) res = expm1(a);
        else if (strcmp(name, "ln") == 0 || strcmp(name, "log") == 0) res = log(a);
        else if (strcmp(name, "log10") == 0) res = log10(a);
        else if (strcmp(name, "log2") == 0)  res = log2(a);
        else if (strcmp(name, "log1p") == 0) res = log1p(a);
        else if (strcmp(name, "fabs") == 0 || strcmp(name, "abs") == 0) res = fabs(a);
        else if (strcmp(name, "ceil") == 0)  res = ceil(a);
        else if (strcmp(name, "floor") == 0) res = floor(a);
        else if (strcmp(name, "round") == 0) res = round(a);
        else if (strcmp(name, "trunc") == 0) res = trunc(a);
        else if (strcmp(name, "tgamma") == 0) res = tgamma(a);
        else if (strcmp(name, "lgamma") == 0) res = lgamma(a);
        else if (strcmp(name, "erf") == 0)   res = erf(a);
        else if (strcmp(name, "erfc") == 0)  res = erfc(a);
        else if (!strcmp(name, "db")) {
            if (a <= 0.0) {
                setParserError(p, "db requires a positive amplitude ratio.");
                return 0.0;
            }
            res = 20.0 * log10(a);
        } else if (!strcmp(name, "gain")) {
            res = pow(10.0, a / 20.0);
            if (res == 0.0) setParserError(p, "Amplitude ratio underflowed.");
        } else if (strcmp(name, "fact") == 0) {
            if (a < 0 || a > MAX_FACTORIAL || trunc(a) != a) {
                setParserError(p, "fact(n) requires integer 0..20.");
                return 0.0;
            }
            res = (double)recFactorial((int)a);
        } else if (strcmp(name, "fib") == 0) {
            if (a < 0 || a > MAX_FIB_INDEX || trunc(a) != a) {
                setParserError(p, "fib(n) requires integer 0..35.");
                return 0.0;
            }
            unsigned long long values[MAX_FIB_INDEX + 1];
            int index = (int)a;
            recFibonacci(values, index + 1);
            res = (double)values[index];
        } else {
            setParserError(p, "Unknown 1-argument function.");
            return 0.0;
        }
    }
    /* --- 2-argument <math.h> & recursive functions --- */
    else if (argc == 2) {
        double a = args[0], b = args[1];
        if (strcmp(name, "pow") == 0)            res = pow(a, b);
        else if (strcmp(name, "atan2") == 0)     res = calculatorAtan2(a, b, p->state);
        else if (strcmp(name, "hypot") == 0)     res = hypot(a, b);
        else if (strcmp(name, "fmod") == 0)      res = fmod(a, b);
        else if (strcmp(name, "remainder") == 0) res = remainder(a, b);
        else if (strcmp(name, "fmax") == 0)      res = fmax(a, b);
        else if (strcmp(name, "fmin") == 0)      res = fmin(a, b);
        else if (strcmp(name, "fdim") == 0)      res = fdim(a, b);
        else if (strcmp(name, "copysign") == 0)  res = copysign(a, b);
        else if (!strcmp(name, "logbase")) {
            if (a <= 0.0 || b <= 0.0 || b == 1.0) {
                setParserError(p, "logbase(value,base) needs value > 0 and base > 0, base != 1.");
                return 0.0;
            }
            res = log(a) / log(b);
            /* log(1000)/log(10) can be one ulp below 3. Accept the
             * integer only when raising the integer base reproduces a. */
            double candidate = round(res);
            if (candidate >= 1.0 && candidate <= 53.0 &&
                a == trunc(a) && a <= (double)SAFE_INTEGER &&
                b == trunc(b) && b <= (double)SAFE_INTEGER &&
                recFastPow(b, (unsigned int)candidate) == a) {
                res = candidate;
            }
        } else if (!strcmp(name, "root")) {
            int n;
            if (!doubleToInt(b, &n) || n <= 0 || (a < 0.0 && n % 2 == 0)) {
                setParserError(p, "root(value,n) needs positive integer n, odd for a negative value.");
                return 0.0;
            }
            res = realRoot(a, n);
        } else if (!strcmp(name, "parallel") || !strcmp(name, "rcfc") ||
                   !strcmp(name, "rlfc") || !strcmp(name, "resonance")) {
            if (a <= 0.0 || b <= 0.0) {
                setParserError(p, "Enter positive component values in ohms, farads or henries.");
                return 0.0;
            }
            if (!strcmp(name, "parallel")) {
                double small = fmin(a, b), large = fmax(a, b);
                res = small / (1.0 + small / large);
            } else {
                char kind = !strcmp(name, "rcfc") ? 'c' : !strcmp(name, "rlfc") ? 'r' : 'l';
                res = filterHz(a, b, kind);
            }
            if (res == 0.0) setParserError(p, "Component calculation underflowed.");
        } else if (strcmp(name, "ldexp") == 0) {
            int exponent;
            if (!doubleToInt(b, &exponent)) {
                setParserError(p, "ldexp requires an integer exponent in the int range.");
                return 0.0;
            }
            res = ldexp(a, exponent);
        } else if (!strcmp(name, "gcd") || !strcmp(name, "lcm")) {
            int64_t first, second;
            if (fabs(a) > (double)SAFE_INTEGER || fabs(b) > (double)SAFE_INTEGER ||
                !doubleToInt64(a, &first) || !doubleToInt64(b, &second)) {
                setParserError(p, "Use integers within +/-(2^53-1). For larger inputs use Lab 3 > 4.");
                return 0.0;
            }
            unsigned long long u = magnitude(first), v = magnitude(second);
            unsigned long long g = recGCD(u, v), result = g;
            if (!strcmp(name, "lcm") && g != 0 &&
                (!multiplyUnsigned(u / g, v, &result) || result > SAFE_INTEGER)) {
                setParserError(p, "LCM exceeds the safe expression range. Use Lab 3 > 4.");
                return 0.0;
            }
            res = (double)result;
        } else if (strcmp(name, "ncr") == 0 || strcmp(name, "npr") == 0) {
            if (a < 0.0 || a > MAX_COMBINATION || b < 0.0 || b > a ||
                trunc(a) != a || trunc(b) != b) {
                setParserError(p, "ncr and npr require integers 0 <= r <= n <= 30.");
                return 0.0;
            }
            int n = (int)a;
            int r = (int)b;
            if (strcmp(name, "ncr") == 0) {
                res = (double)recCombination(n, r);
            } else {
                unsigned long long permutation;
                if (!recPermutation(n, r, &permutation)) {
                    setParserError(p, "Permutation exceeds the unsigned integer range.");
                    return 0.0;
                }
                res = (double)permutation;
            }
        } else {
            setParserError(p, "Unknown 2-argument function.");
            return 0.0;
        }
    }
    /* --- 3-argument <math.h> function: fma(x, y, z) --- */
    else if (argc == 3 && strcmp(name, "fma") == 0) {
        res = checkedFma(args[0], args[1], args[2]);
    } else {
        setParserError(p, "Invalid function name or argument count.");
        return 0.0;
    }

    /* Some libm implementations do not set errno for every underflow. */
    if (res == 0.0 && (errno == ERANGE ||
        !strcmp(name, "exp") || !strcmp(name, "exp2") ||
        !strcmp(name, "erfc") || !strcmp(name, "tgamma") ||
        ((!strcmp(name, "pow") || !strcmp(name, "ldexp")) && args[0] != 0.0))) {
        setParserError(p, "Function result underflowed to zero.");
        return 0.0;
    }
    if (!isfinite(res)) {
        char details[80];
        snprintf(details, sizeof(details), "Domain or numeric range error in %s().", name);
        setParserError(p, details);
        return 0.0;
    }

    traceStep(p, name, res);
    return res;
}

static double parsePrimary(Parser *p) {
    skipSpaces(p);

    if (*(p->src) == '(') {
        p->src++;
        double val = parseExpression(p);
        skipSpaces(p);
        if (*(p->src) != ')') {
            setParserError(p, "Unmatched '(' - missing ')'.");
            return 0.0;
        }
        p->src++;
        traceStep(p, "(group)", val);
        return val;
    }

    if (isdigit((unsigned char)*(p->src)) || *(p->src) == '.') {
        char *endptr = NULL;
        errno = 0;
        double val = strtod(p->src, &endptr);
        if (endptr == p->src) {
            setParserError(p, "Invalid numeric literal.");
            return 0.0;
        }
        p->src = endptr;
        if (!literalInRange(val)) {
            setParserError(p, "Numeric literal is outside the supported range.");
            return 0.0;
        }
        return val;
    }

    if (isalpha((unsigned char)*(p->src))) {
        char ident[32];
        int len = 0;
        while ((isalnum((unsigned char)*(p->src)) || *(p->src) == '_') && len < 31) {
            ident[len++] = (char)tolower((unsigned char)*(p->src));
            p->src++;
        }
        if (isalnum((unsigned char)*(p->src)) || *(p->src) == '_') {
            setParserError(p, "Identifier is too long.");
            return 0.0;
        }
        ident[len] = '\0';

        skipSpaces(p);
        if (*(p->src) == '(') {
            p->src++; /* consume '(' */
            return parseFunctionCall(p, ident);
        }

        if (strcmp(ident, "pi") == 0)  return CALC_PI;
        if (strcmp(ident, "e") == 0)   return CALC_E;
        if (strcmp(ident, "ans") == 0) return p->state->ans;
        if (strcmp(ident, "x") == 0)   return p->useOverrideX ? p->overrideX : p->state->varX;
        if (strcmp(ident, "y") == 0)   return p->state->varY;
        if (strcmp(ident, "z") == 0)   return p->state->varZ;

        setParserError(p, "Unknown identifier or constant.");
        return 0.0;
    }

    setParserError(p, "Unexpected token in expression.");
    return 0.0;
}

static int evaluateExpression(const char *line, const char *expr, const CalcState *st,
                              int useOverrideX, double overrideX,
                              double *outResult, char *errBuf, size_t errBufSize) {
    Parser p = {
        .start = line,
        .src = expr,
        .state = st,
        .useOverrideX = useOverrideX,
        .overrideX = overrideX
    };

    double val = parseExpression(&p);
    skipSpaces(&p);
    if (!p.error && *(p.src) != '\0') {
        setParserError(&p, "Unexpected trailing characters.");
    }
    if (!p.error && !isfinite(val)) {
        setParserError(&p, "Result is undefined (NaN or Infinity).");
    }

    if (p.error) {
        snprintf(errBuf, errBufSize, "%s", p.errorMsg);
        return 0;
    }
    *outResult = val;
    return 1;
}

/* ============================================================================
 *  INTERACTIVE FEATURE MODULES
 * ============================================================================
 */

static void printExpressionHelp(void) {
    puts("  Operators: + - * / % ^ !  |  Use '*' for multiplication.");
    puts("  Use parentheses to group. Powers precede signs: -2^2 = -4, (-2)^2 = 4.");
    puts("  Repeated ! applies factorial again. Use log10(x) for base 10 and ln(x) for base e.");
    puts("  Constants: pi, e, ans  |  Variables: x, y, z");
    puts("  Examples: sin(30), sqrt(16), log10(100), fact(5), fib(10), gcd(48,18), ncr(8,2), npr(8,2).");
    puts("  Integer inputs: factorial 0..20, fib 0..35, ncr/npr 0 <= r <= n <= 30.");
    puts("  ldexp uses an int exponent. Expressions accept up to 255 bytes per line.");
    puts("  Expressions and ANS use double precision. The Recursion Lab prints exact integer results.");
    puts("  root(-32,5), logbase(81,3), lcm(12,18). For large integers use Lab 3 > 4.");
    puts("  ECE (ohms, farads, henries): parallel(R1,R2), rcfc(R,C), rlfc(R,L), resonance(L,C).");
    puts("  Frequency in Hz. db(ratio) = 20*log10(ratio), gain(dB) is its inverse.");
    puts("  Try x=parallel(1000,2200) then rcfc(x,100e-9). Use explicit multiplication.");
    puts("  Commands: help, deg, rad, trace, history, clear (history only), back");
}

/* Assignment and history are committed together only after successful parsing.
 * The plotter and solver call evaluateExpression directly and cannot assign. */
static int calculateLine(CalcState *st, const char *line, double *value, char *err, size_t size) {
    const char *expr = line;
    double *target = NULL;
    int name = tolower((unsigned char)*line);
    if (name == 'x' || name == 'y' || name == 'z') {
        const char *next = line + 1;
        while (isspace((unsigned char)*next)) next++;
        if (*next == '=') {
            target = name == 'x' ? &st->varX : name == 'y' ? &st->varY : &st->varZ;
            expr = next + 1;
        }
    }
    if (!evaluateExpression(line, expr, st, 0, 0.0, value, err, size)) return 0;
    if (target) *target = *value;
    recordHistory(st, line, *value);
    return 1;
}

static void modeExpressionEngine(CalcState *st) {
    char expr[MAX_EXPR_LEN];
    char err[128];

    printf("\n--- NATURAL EXPRESSION ENGINE (Type 'help' for syntax or 'back' to return) ---\n");
    printf("Examples: 2*sin(30) + 5!/sqrt(16) - 3^2  |  hypot(3,4) + cbrt(27)\n");
    puts("ECE: x=parallel(1000,2200) then rcfc(x,100e-9) | history | clear");
    printf("          fma(2,3,4) + tgamma(5)  |  ans * 2  |  trace (toggle)\n");

    while (1) {
        printf("\n[%s|Trace:%s] calc> ",
               st->angleInDegrees ? "DEG" : "RAD",
               st->traceRecursion ? "ON" : "OFF");
        LineStatus status = readLine(expr, sizeof(expr));
        if (status == LINE_END) {
            return;
        }
        if (status != LINE_OK) {
            continue;
        }

        char *input = expr;
        while (isspace((unsigned char)*input)) {
            input++;
        }
        size_t length = strlen(input);
        while (length > 0 && isspace((unsigned char)input[length - 1])) {
            input[--length] = '\0';
        }

        if (length == 0) continue;
        if (strcmp(input, "back") == 0 || strcmp(input, "exit") == 0) break;
        if (strcmp(input, "help") == 0) {
            printExpressionHelp();
            continue;
        }
        if (strcmp(input, "trace") == 0) {
            st->traceRecursion = !st->traceRecursion;
            printf("  Recursion Trace Mode is now %s.\n",
                   st->traceRecursion ? "ON" : "OFF");
            continue;
        }
        if (strcmp(input, "deg") == 0) {
            st->angleInDegrees = 1;
            printf("  Angle mode set to DEGREES.\n");
            continue;
        }
        if (strcmp(input, "rad") == 0) {
            st->angleInDegrees = 0;
            printf("  Angle mode set to RADIANS.\n");
            continue;
        }

        if (!strcmp(input, "history")) {
            showHistory(st);
            continue;
        }
        if (!strcmp(input, "clear")) {
            st->historyCount = st->historyNext = 0;
            puts("  History cleared. ANS and variables retained.");
            continue;
        }
        double result = 0.0;
        if (calculateLine(st, input, &result, err, sizeof(err))) {
            printf("  = %.17g\n", result);
        } else {
            printf("  [Error] %s\n", err);
        }
    }
}

static void printMathValue(const char *label, double value) {
    if (isfinite(value)) {
        printf("  %s = %.12g\n", label, value);
    } else {
        printf("  %s is undefined or outside the numeric range.\n", label);
    }
}

static void printNonzero(const char *label, double result) {
    printMathValue(label, result == 0.0 ? NAN : result);
}

static void modeMathLibraryExplorer(const CalcState *st) {
    int cat;
    puts("\n=========== <math.h> LIBRARY EXPLORER ===========");
    puts("  1. Trigonometric     (sin, cos, tan, asin, acos, atan, atan2)");
    puts("  2. Hyperbolic        (sinh, cosh, tanh, asinh, acosh, atanh)");
    puts("  3. Exp & Logarithmic (exp, exp2, expm1, log, log10, log2, log1p, frexp, modf)");
    puts("  4. Power & Roots     (pow, sqrt, cbrt, hypot, ldexp)");
    puts("  5. Rounding & Numeric (ceil, floor, round, trunc, fabs, fmod, remainder, fma)");
    puts("  6. Special Functions  (tgamma, lgamma, erf, erfc, copysign, fmax, fmin, fdim)");
    puts("  0. Back");

    if (!readInt("Select category: ", &cat) || cat == 0) {
        return;
    }

    double a, b, c;
    switch (cat) {
        case 1: {
            if (!readDouble("Enter angle x: ", &a)) {
                puts("Invalid input.");
                return;
            }

            printf("  Angle unit is %s.\n", st->angleInDegrees ? "degrees" : "radians");
            printMathValue("sin(x)", calculatorTrig(a, st, 's'));
            printMathValue("cos(x)", calculatorTrig(a, st, 'c'));
            printMathValue("tan(x)", calculatorTan(a, st));
            printMathValue("asin(x)", inverseTrig(a, st, 's'));
            printMathValue("acos(x)", inverseTrig(a, st, 'c'));
            printMathValue("atan(x)", inverseTrig(a, st, 't'));
            if (readDouble("Enter y for atan2(y, x): ", &b)) {
                printMathValue("atan2(y, x)", calculatorAtan2(b, a, st));
            }
            break;
        }

        case 2:
            if (!readDouble("Enter value x: ", &a)) {
                puts("Invalid input.");
                return;
            }
            printMathValue("sinh(x)", sinh(a));
            printMathValue("cosh(x)", cosh(a));
            printMathValue("tanh(x)", tanh(a));
            printMathValue("asinh(x)", asinh(a));
            printMathValue("acosh(x)", acosh(a));
            printMathValue("atanh(x)", atanh(a));
            break;

        case 3: {
            if (!readDouble("Enter value x: ", &a)) {
                puts("Invalid input.");
                return;
            }
            int exponent;
            double integer;
            double fraction = modf(a, &integer);
            double mantissa = frexp(a, &exponent);
            printNonzero("exp(x)", exp(a));
            printNonzero("exp2(x)", exp2(a));
            printMathValue("expm1(x)", expm1(a));
            printMathValue("log(x)", log(a));
            printMathValue("log10(x)", log10(a));
            printMathValue("log2(x)", log2(a));
            printMathValue("log1p(x)", log1p(a));
            printf("  frexp(x) = %.12g * 2^%d\n  modf(x) = integer %.12g, fraction %.12g\n",
                   mantissa, exponent, integer, fraction);
            break;
        }

        case 4: {
            if (!readDouble("Enter a: ", &a) || !readDouble("Enter b: ", &b)) {
                puts("Invalid input.");
                return;
            }
            if (a == 0.0) printMathValue("pow(a, b)", pow(a, b));
            else printNonzero("pow(a, b)", pow(a, b));
            printMathValue("sqrt(a)", sqrt(a));
            printMathValue("cbrt(a)", realRoot(a, 3));
            printMathValue("hypot(a, b)", hypot(a, b));
            int exponent;
            if (doubleToInt(b, &exponent)) {
                if (a == 0.0) printMathValue("ldexp(a, b)", ldexp(a, exponent));
                else printNonzero("ldexp(a, b)", ldexp(a, exponent));
            } else {
                puts("  ldexp(a, b) requires an integer exponent in the int range.");
            }
            break;
        }

        case 5:
            if (!readDouble("Enter a: ", &a) || !readDouble("Enter b: ", &b) ||
                !readDouble("Enter c (for fma): ", &c)) {
                puts("Invalid input.");
                return;
            }
            printMathValue("ceil(a)", ceil(a));
            printMathValue("floor(a)", floor(a));
            printMathValue("round(a)", round(a));
            printMathValue("trunc(a)", trunc(a));
            printMathValue("fabs(a)", fabs(a));
            printMathValue("fmod(a, b)", fmod(a, b));
            printMathValue("remainder(a, b)", remainder(a, b));
            printMathValue("fma(a, b, c)", checkedFma(a, b, c));
            break;

        case 6:
            if (!readDouble("Enter a: ", &a) || !readDouble("Enter b: ", &b)) {
                puts("Invalid input.");
                return;
            }
            printNonzero("tgamma(a)", tgamma(a));
            printMathValue("lgamma(a)", lgamma(a));
            printMathValue("erf(a)", erf(a));
            printNonzero("erfc(a)", erfc(a));
            printMathValue("copysign(a, b)", copysign(a, b));
            printMathValue("fdim(a, b)", fdim(a, b));
            printMathValue("fmax(a, b)", fmax(a, b));
            printMathValue("fmin(a, b)", fmin(a, b));
            break;

        default:
            puts("Invalid category.");
    }
}

static void modeRecursionLab(CalcState *st) {
    int ch = 0;
    printf("\n============== RECURSION MATH LAB ==============\n");
    printf("  1. Recursive Factorial (n!)\n");
    printf("  2. Recursive Combinations & Permutations (nCr, nPr)\n");
    printf("  3. Recursive Fast Power (Exponentiation by Squaring)\n");
    printf("  4. Recursive Euclidean GCD & LCM\n");
    printf("  5. Recursive Fibonacci Sequence\n");
    printf("  6. Recursive Base Converter (Binary / Octal / Hex)\n");
    printf("  0. Back\n");

    if (!readInt("Choose tool: ", &ch) || ch == 0) return;

    int n = 0, r = 0, targetBase = 2;
    double x = 0.0;
    char computation[96];
    switch (ch) {
        case 1: {
            if (!readInt("Enter n (0..20): ", &n) || n < 0 || n > MAX_FACTORIAL) {
                printf("  Invalid input. Must be integer 0..20.\n"); return;
            }
            unsigned long long f = recFactorial(n);
            printf("  recFactorial(%d) = %llu\n", n, f);
            snprintf(computation, sizeof(computation), "fact(%d)", n);
            recordHistory(st, computation, (double)f);
            break;
        }

        case 2: {
            if (!readInt("Enter n (0..30): ", &n) || !readInt("Enter r (0..n): ", &r) ||
                n < 0 || r < 0 || r > n || n > MAX_COMBINATION) {
                printf("  Invalid range.\n"); return;
            }
            unsigned long long comb = recCombination(n, r);
            printf("  C(%d, %d) = %llu\n", n, r, comb);
            unsigned long long permutation;
            if (recPermutation(n, r, &permutation)) {
                printf("  P(%d, %d) = %llu\n", n, r, permutation);
            } else {
                printf("  P(%d, %d) exceeds the unsigned integer range.\n", n, r);
            }
            snprintf(computation, sizeof(computation), "ncr(%d, %d)", n, r);
            recordHistory(st, computation, (double)comb);
            break;
        }

        case 3: {
            if (!readDouble("Enter base: ", &x) || !readInt("Enter integer exponent: ", &n)) {
                printf("  Invalid input.\n"); return;
            }
            if (x == 0.0 && n < 0) {
                puts("  Error: zero cannot be raised to a negative exponent.");
                return;
            }
            /* Unsigned subtraction also handles the magnitude of INT_MIN. */
            unsigned int exponent = (unsigned int)n;
            double base = x;
            if (n < 0) {
                exponent = 0U - exponent;
                base = 1.0 / x;
            }
            double p = recFastPow(base, exponent);
            if (p == 0.0 && x != 0.0) {
                puts("  Error: power underflowed to zero.");
                return;
            }
            if (!isfinite(p)) {
                puts("  Error: power exceeds the numeric range.");
                return;
            }
            printf("  recFastPow(%.6g, %d) = %.12g  (O(log n) recursion)\n", x, n, p);
            snprintf(computation, sizeof(computation), "(%.17g)^(%d)", x, n);
            recordHistory(st, computation, p);
            break;
        }

        case 4: {
            int64_t a, b;
            if (!readInt64("Enter first integer: ", &a) || !readInt64("Enter second integer: ", &b)) {
                puts("  Enter two signed 64-bit integers.");
                return;
            }
            unsigned long long first = magnitude(a), second = magnitude(b);
            unsigned long long g = recGCD(first, second), lcm = 0;
            printf("  GCD(%" PRId64 ", %" PRId64 ") = %llu  |  ", a, b, g);
            if (g == 0 || multiplyUnsigned(first / g, second, &lcm)) {
                printf("LCM(%" PRId64 ", %" PRId64 ") = %llu\n", a, b, lcm);
            } else {
                puts("LCM exceeds the unsigned integer range.");
            }
            if (g <= SAFE_INTEGER) {
                snprintf(computation, sizeof(computation), "gcd(%" PRId64 ", %" PRId64 ")", a, b);
                recordHistory(st, computation, (double)g);
            } else {
                puts("  Large integer shown exactly. ANS and history unchanged.");
            }
            break;
        }

        case 5: {
            if (!readInt("Enter number of terms (1..30): ", &n) || n < 1 || n > 30) {
                printf("  Invalid range (1..30).\n"); return;
            }
            unsigned long long sequence[MAX_FIB_INDEX + 1];
            recFibonacci(sequence, n);
            printf("  Fibonacci: ");
            for (int i = 0; i < n; i++) {
                printf("%llu%s", sequence[i], (i + 1 < n) ? ", " : "\n");
            }
            break;
        }

        case 6:
            if (!readInt("Enter non-negative integer: ", &n) || n < 0) {
                printf("  Must be non-negative.\n"); return;
            }
            if (!readInt("Enter target base (2, 8, or 16): ", &targetBase) ||
                (targetBase != 2 && targetBase != 8 && targetBase != 16)) {
                printf("  Base must be 2, 8, or 16.\n"); return;
            }
            printf("  %d in base %d = ", n, targetBase);
            recPrintBase((unsigned long long)n, targetBase);
            printf("\n");
            break;

        default:
            printf("  Invalid option.\n");
    }
}

static void modeTaylorDuel(const CalcState *st) {
    int ch = 0, terms = 8;
    double x = 0.0;

    printf("\n====== RECURSIVE TAYLOR SERIES vs <math.h> DUEL ======\n");
    puts("exp uses x = k*ln(2) + r and a Taylor series for exp(r).");
    puts("Trig series use the nearest quarter turn and a small offset.");
    puts("For RAD inputs above 2^20 in magnitude, use the expression engine.");
    printf("  1. sin(x)\n  2. cos(x)\n  3. exp(x)\n");
    if (!readInt("Select function: ", &ch) || ch < 1 || ch > 3) return;
    if (!readDouble("Enter x: ", &x)) return;
    if (!readInt("Number of recursive terms (1..15): ", &terms) || terms < 1 || terms > 15) {
        printf("  Terms must be between 1 and 15.\n");
        return;
    }

    double approx = 0.0, exact = 0.0;
    if (ch <= 2) {
        double r;
        int q = quarterTurn(x, st, &r);
        if (q >= 0) {
            r *= CALC_PI / 180.0;
        } else {
            /* Reduce by the high and low parts of pi/2 separately. A
             * single rounded divisor loses the phase of large angles. */
            if (fabs(x) > 0x1p20) {
                puts("  Angle outside Taylor reduction range. Use menu 1.");
                return;
            }
            double k = round(x / (CALC_PI / 2.0));
            r = fma(-k, CALC_PI / 2.0, x);
            r = fma(-k, 6.123233995736766e-17, r);
            q = ((int)fmod(k, 4.0) + 4) % 4;
        }
        if (ch == 2) q = (q + 1) % 4;
        approx = q % 2 ? recTaylorCos(r, 1, terms, 1.0)
                       : recTaylorSin(r, 1, terms, r);
        if (q >= 2) approx = -approx;
        if (approx == 0.0) approx = 0.0;
        exact = calculatorTrig(x, st, ch == 1 ? 's' : 'c');
    } else {
        exact = exp(x);
        if (exact == 0.0 || !isfinite(exact)) {
            puts("  Error: exp is outside the numeric range.");
            return;
        }
        /* The finite, nonzero reference bounds k well inside int range. */
        int k = (int)round(x / log(2.0));
        double r = fma(-(double)k, 0.6931471805599453, x);
        r -= k * 2.3190468138462996e-17; /* low part of ln(2) */
        approx = ldexp(recTaylorExp(r, 1, terms, 1.0), k);
    }

    if (!isfinite(exact) || !isfinite(approx) || (ch == 3 && approx == 0.0)) {
        puts("  Error: the function or approximation exceeds the numeric range.");
        return;
    }
    double absErr = fabs(exact - approx);
    printf("\n  Recursive Taylor (%2d terms) = %.12g\n", terms, approx);
    printf("  Calculator reference         = %.12g\n", exact);
    printMathValue("Absolute error", absErr);
}

static double interpolate(double low, double high, double fraction) {
    if (fraction == 0.0) {
        return low;
    }
    if (fraction == 1.0) {
        return high;
    }
    /* Across zero, avoid forming high - low, which could overflow. */
    if (low < 0.0 && high > 0.0) {
        return (1.0 - fraction) * low + fraction * high;
    }
    double span = high - low;
    return fraction <= 0.5 ? low + fraction * span : high - (1.0 - fraction) * span;
}

static double positionInRange(double low, double high, double value) {
    if (low == high) {
        return 0.5;
    }
    if (low < 0.0 && high > DBL_MAX + low) {
        low *= 0.5;
        high *= 0.5;
        value *= 0.5;
    }
    return (value - low) / (high - low);
}

static void modeAsciiPlotter(const CalcState *st) {
    char expr[MAX_EXPR_LEN];
    char err[128];
    double xMin = -10.0, xMax = 10.0;

    printf("\n============= ASCII FUNCTION PLOTTER =============\n");
    printf("Enter f(x) (e.g., sin(x), x^2 - 4, exp(-0.2*x)*cos(x)): ");
    if (readLine(expr, sizeof(expr)) != LINE_OK || expr[0] == '\0') return;

    if (!readDouble("Enter x_min (e.g., -10): ", &xMin) ||
        !readDouble("Enter x_max (e.g.,  10): ", &xMax) || xMin >= xMax) {
        printf("  Invalid x range.\n");
        return;
    }

    double ys[PLOT_WIDTH];
    int valid[PLOT_WIDTH];
    double yMin = DBL_MAX, yMax = -DBL_MAX;
    int validCount = 0;

    for (int col = 0; col < PLOT_WIDTH; col++) {
        double xVal = interpolate(xMin, xMax, (double)col / (PLOT_WIDTH - 1));
        double yVal = 0.0;
        if (evaluateExpression(expr, expr, st, 1, xVal, &yVal, err, sizeof(err))) {
            ys[col] = yVal;
            valid[col] = 1;
            if (yVal < yMin) yMin = yVal;
            if (yVal > yMax) yMax = yVal;
            validCount++;
        } else {
            valid[col] = 0;
            ys[col] = 0.0;
        }
    }

    if (validCount == 0) {
        printf("  Could not plot expression: %s\n", err);
        return;
    }
    char grid[PLOT_HEIGHT][PLOT_WIDTH + 1];
    for (int r = 0; r < PLOT_HEIGHT; r++) {
        for (int c = 0; c < PLOT_WIDTH; c++) {
            grid[r][c] = ' ';
        }
        grid[r][PLOT_WIDTH] = '\0';
    }

    int xAxisRow = -1, yAxisCol = -1;
    if (yMin <= 0.0 && yMax >= 0.0) {
        xAxisRow = (int)round((1.0 - positionInRange(yMin, yMax, 0.0)) * (PLOT_HEIGHT - 1));
    }
    if (xMin <= 0.0 && xMax >= 0.0) {
        yAxisCol = (int)round(positionInRange(xMin, xMax, 0.0) * (PLOT_WIDTH - 1));
    }

    if (xAxisRow >= 0 && xAxisRow < PLOT_HEIGHT) {
        for (int c = 0; c < PLOT_WIDTH; c++) grid[xAxisRow][c] = '-';
    }
    if (yAxisCol >= 0 && yAxisCol < PLOT_WIDTH) {
        for (int r = 0; r < PLOT_HEIGHT; r++) grid[r][yAxisCol] = '|';
    }
    if (xAxisRow >= 0 && xAxisRow < PLOT_HEIGHT && yAxisCol >= 0 && yAxisCol < PLOT_WIDTH) {
        grid[xAxisRow][yAxisCol] = '+';
    }

    for (int c = 0; c < PLOT_WIDTH; c++) {
        if (!valid[c]) continue;
        double fraction = positionInRange(yMin, yMax, ys[c]);
        int r = (int)round((1.0 - fraction) * (PLOT_HEIGHT - 1));
        if (r >= 0 && r < PLOT_HEIGHT) {
            grid[r][c] = '*';
        }
    }

    printf("\nPlot of f(x) = %s   |  x in [%.3g, %.3g], y in [%.3g, %.3g]\n",
           expr, xMin, xMax, yMin, yMax);
    for (int r = 0; r < PLOT_HEIGHT; r++) {
        if (r == 0 && yMin != yMax)
            printf("%8.2g |%s|\n", yMax, grid[r]);
        else if (r == PLOT_HEIGHT / 2)
            printf("%8.2g |%s|\n", interpolate(yMin, yMax, 0.5), grid[r]);
        else if (r == PLOT_HEIGHT - 1 && yMin != yMax)
            printf("%8.2g |%s|\n", yMin, grid[r]);
        else
            printf("         |%s|\n", grid[r]);
    }
    printf("         +%-32.3g%32.3g+\n", xMin, xMax);
}

typedef struct {
    double x;
    double y;
} Sample;

typedef struct {
    const char *expression;
    const CalcState *state;
    double initialResidual;
    int noInteriorPoint;
    char error[128];
} RootProblem;

typedef enum {
    ROOT_CONVERGED,
    ROOT_UNVERIFIED,
    ROOT_STEP_LIMIT,
    ROOT_EVALUATION_ERROR
} RootStatus;

static int sampleRoot(RootProblem *problem, Sample *sample) {
    return evaluateExpression(problem->expression, problem->expression,
                              problem->state, 1, sample->x,
                              &sample->y, problem->error, sizeof(problem->error));
}

static RootStatus recBisection(RootProblem *problem, Sample low, Sample high,
                              int step, Sample *best) {
    for (int i = 0; i < BISECTION_BLOCK; ++i, ++step) {
        Sample mid = {.x = interpolate(low.x, high.x, 0.5)};
        *best = fabs(low.y) <= fabs(high.y) ? low : high;
        if (mid.x == low.x || mid.x == high.x) {
            problem->noInteriorPoint = step == 1;
            return fabs(best->y) / problem->initialResidual <= 1e-6 ?
                   ROOT_CONVERGED : ROOT_UNVERIFIED;
        }

        if (!sampleRoot(problem, &mid)) {
            return ROOT_EVALUATION_ERROR;
        }
        if (step <= 12 || step % 50 == 0 || problem->state->traceRecursion) {
            printf("  Step %2d  [%.17g, %.17g]  mid=%.17g  f(mid)=%.6g\n",
                   step, low.x, high.x, mid.x, mid.y);
        }
        if (fabs(mid.y) < fabs(best->y)) {
            *best = mid;
        }
        if (mid.y == 0.0) {
            return ROOT_CONVERGED;
        }

        /* Continue to an exact zero or adjacent floating-point endpoints.
         * Stopping a few ulps early can spoil a subsequent integer operation.
         * A sign change by itself is insufficient at a jump discontinuity. */
        if (step >= MAX_BISECTION_STEPS) return ROOT_STEP_LIMIT;

        /* Carry the endpoint evaluations into the next step. */
        if (signbit(low.y) != signbit(mid.y)) {
            high = mid;
        } else {
            low = mid;
        }
    }
    return recBisection(problem, low, high, step, best);
}

static void saveRoot(CalcState *st, const char *expr, double root) {
    char label[MAX_EXPR_LEN + 16];
    snprintf(label, sizeof(label), "solve(%s = 0)", expr);
    recordHistory(st, label, root);
}

static void modeBisectionSolver(CalcState *st) {
    char expr[MAX_EXPR_LEN];
    Sample low, high;
    RootProblem problem = {.expression = expr, .state = st};

    printf("\n======== RECURSIVE BISECTION ROOT SOLVER (f(x) = 0) ========\n");
    puts("Use a continuous function. Enable trace for all steps. Verified results update ANS.");
    printf("Enter f(x) (e.g., x^3 - x - 2): ");
    if (readLine(expr, sizeof(expr)) != LINE_OK || expr[0] == '\0') return;

    if (!readDouble("Enter interval start a: ", &low.x) ||
        !readDouble("Enter interval end   b: ", &high.x) || low.x >= high.x) {
        printf("  Invalid interval (require a < b).\n");
        return;
    }

    if (!sampleRoot(&problem, &low) || !sampleRoot(&problem, &high)) {
        printf("  Expression error at an endpoint. %s\n", problem.error);
        return;
    }

    if (low.y == 0.0 || high.y == 0.0) {
        Sample endpoint = low.y == 0.0 ? low : high;
        saveRoot(st, expr, endpoint.x);
        printf("  Endpoint root  x = %.17g  f(x) = %.6g\n", endpoint.x, endpoint.y);
        return;
    }
    if (signbit(low.y) == signbit(high.y)) {
        printf("  No sign change on [%.4g, %.4g]: f(a)=%.6g, f(b)=%.6g.\n",
               low.x, high.x, low.y, high.y);
        printf("  Pick an interval where f(a) and f(b) have opposite signs.\n");
        return;
    }

    problem.initialResidual = fmin(fabs(low.y), fabs(high.y));
    Sample best;
    RootStatus status = recBisection(&problem, low, high, 1, &best);
    switch (status) {
        case ROOT_CONVERGED:
            saveRoot(st, expr, best.x);
            printf("\n  Approximate root  x = %.17g  f(x) = %.6g\n", best.x, best.y);
            break;
        case ROOT_UNVERIFIED:
            if (problem.noInteriorPoint) {
                puts("  The endpoints are adjacent in double precision. Try a wider interval.");
            } else {
                printf("  Could not verify a root near %.17g. Check for a discontinuity.\n", best.x);
            }
            break;
        case ROOT_STEP_LIMIT:
            printf("  Reached the iteration limit with x = %.12g and f(x) = %.6g.\n",
                   best.x, best.y);
            break;
        case ROOT_EVALUATION_ERROR:
            printf("  Solver could not evaluate inside the interval. %s\n", problem.error);
            break;
    }
}

static void modeVariablesAndSettings(CalcState *st) {
    int ch = 0;
    printf("\n========== VARIABLES, MODES & HISTORY ==========\n");
    printf("  1. Toggle Angle Mode (Current: %s)\n", st->angleInDegrees ? "DEG" : "RAD");
    printf("  2. Toggle Recursion Trace Mode (Current: %s)\n", st->traceRecursion ? "ON" : "OFF");
    printf("  3. Set Variables x, y, z\n");
    printf("  4. View Calculation History\n");
    printf("  0. Back\n");

    if (!readInt("Select option: ", &ch)) return;
    switch (ch) {
        case 1:
            st->angleInDegrees = !st->angleInDegrees;
            printf("  Angle mode switched to %s.\n", st->angleInDegrees ? "DEG" : "RAD");
            break;
        case 2:
            st->traceRecursion = !st->traceRecursion;
            printf("  Recursion Trace Mode is now %s.\n", st->traceRecursion ? "ON" : "OFF");
            break;
        case 3: {
            double x, y, z;
            printf("  Enter finite numbers for x, y and z.\n");
            if (!readDouble("  Enter x: ", &x) || !readDouble("  Enter y: ", &y) ||
                !readDouble("  Enter z: ", &z)) {
                puts("  Invalid input. Retry the variable update.");
                return;
            }
            st->varX = x;
            st->varY = y;
            st->varZ = z;
            printf("  Variables updated: x=%.6g, y=%.6g, z=%.6g\n",
                   st->varX, st->varY, st->varZ);
            break;
        }
        case 4:
            showHistory(st);
            break;
        default:
            break;
    }
}

/* ============================================================================
 *  MAIN ENTRY POINT
 * ============================================================================
 */

/* One expression per line. Keep processing after errors so a whole worksheet
 * can be checked in one run. Exit nonzero if any input failed. */
static int batchMode(CalcState *st) {
    char line[MAX_EXPR_LEN], error[128];
    int status = EXIT_SUCCESS;
    for (;;) {
        LineStatus code = readLine(line, sizeof(line));
        if (code == LINE_END) break;
        if (code == LINE_INVALID) {
            status = EXIT_FAILURE;
            continue;
        }
        char *expr = line;
        while (isspace((unsigned char)*expr)) ++expr;
        if (!*expr) continue;
        double result;
        if (calculateLine(st, expr, &result, error, sizeof(error))) {
            printf("%.17g\n", result);
        } else {
            printf("[Error] %s\n", error);
            status = EXIT_FAILURE;
        }
    }
    return ferror(stdin) || ferror(stdout) ? EXIT_FAILURE : status;
}

int main(int argc, char **argv) {
    CalcState state = {.angleInDegrees = 1};
    if (argc > 1) {
        if (!strcmp(argv[1], "--batch") &&
            (argc == 2 || (argc == 3 && !strcmp(argv[2], "--rad")))) {
            state.angleInDegrees = argc == 2;
            return batchMode(&state);
        }
        puts("Usage: calc [--batch [--rad]]\nDefault: interactive menu, degrees.");
        return argc == 2 && !strcmp(argv[1], "--help") ? EXIT_SUCCESS : EXIT_FAILURE;
    }
    while (!feof(stdin) && !ferror(stdin)) {
        int choice;
        printMainMenu(&state);
        if (!readInt("Enter choice (1-8): ", &choice)) {
            if (!feof(stdin) && !ferror(stdin)) {
                printf("  [Error] Please enter a valid number between 1 and 8.\n");
            }
            continue;
        }

        switch (choice) {
            case 1: modeExpressionEngine(&state);     break;
            case 2: modeMathLibraryExplorer(&state);  break;
            case 3: modeRecursionLab(&state);         break;
            case 4: modeTaylorDuel(&state);           break;
            case 5: modeAsciiPlotter(&state);         break;
            case 6: modeBisectionSolver(&state);      break;
            case 7: modeVariablesAndSettings(&state); break;
            case 8:
                printf("\nExiting NeuroCalc-C. Goodbye!\n");
                return EXIT_SUCCESS;
            default:
                printf("  [Error] Invalid choice. Please choose 1 to 8.\n");
        }
    }

    if (ferror(stdin)) {
        fputs("\nInput could not be read.\n", stderr);
        return EXIT_FAILURE;
    }
    printf("\nExiting NeuroCalc-C. Goodbye!\n");
    return EXIT_SUCCESS;
}
