/*
 *  R : A Computer Language for Statistical Data Analysis
 *  Copyright (C) 2026  The R Core Team
 *
 *  This program is free software; you can redistribute it and/or modify
 *  it under the terms of the GNU General Public License as published by
 *  the Free Software Foundation; either version 2 of the License, or
 *  (at your option) any later version.
 *
 *  This program is distributed in the hope that it will be useful,
 *  but WITHOUT ANY WARRANTY; without even the implied warranty of
 *  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 *  GNU General Public License for more details.
 *
 *  You should have received a copy of the GNU General Public License
 *  along with this program; if not,  a copy is available at
 *  https://www.R-project.org/Licenses/
 */

/* Usage: mkhide file.i file.hide

   Writes the names which a preprocessed C file declares as hidden, one
   per line in the format of the output of $(NM) | $(SED) $(SYMPAT).  A
   name can be written more than once.  It is used by the '%.hide' rule
   in MkRules.rules: see 'Rdll.hide' in Makefile.

   The file is preprocessed with HAVE_VISIBILITY_ATTRIBUTE defined, so
   attribute_hidden expands to the visibility attribute.  A declaration
   is the text from there to the next ';' or '{':

       __attribute__ ((visibility ("hidden"))) SEXP do_foo(SEXP call, SEXP op)
       __attribute__ ((visibility ("hidden"))) int R_Foo = 0, R_Bar;
*/

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static void fail(const char *path)
{
    perror(path);
    exit(1);
}

static int isSpace(char c)
{
    return c == ' ' || c == '\t' || c == '\n' || c == '\r';
}

static int isIdentStart(char c)
{
    return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c == '_';
}

static int isIdentChar(char c)
{
    return isIdentStart(c) || (c >= '0' && c <= '9');
}

static int startsWith(const char *s, const char *prefix)
{
    return strncmp(s, prefix, strlen(prefix)) == 0;
}

static char *skipSpace(char *s)
{
    while (isSpace(*s))
	s++;
    return s;
}

static char *skipIdent(char *s)
{
    while (isIdentChar(*s))
	s++;
    return s;
}

/* The contents of a file, as a string. */
static char *readFile(const char *path)
{
    /* binary: Ctrl-Z ends a file read as text on Windows */
    FILE *in = fopen(path, "rb");
    if (in == NULL || fseek(in, 0, SEEK_END) != 0)
	fail(path);

    long size = ftell(in);
    if (size < 0)
	fail(path);
    rewind(in);

    char *text = malloc((size_t) size + 1);
    if (text == NULL || fread(text, 1, (size_t) size, in) != (size_t) size)
	fail(path);
    text[size] = '\0';

    fclose(in);
    return text;
}

/* Blanks the line markers and pragmas which the preprocessor leaves. */
static void blankDirectives(char *text)
{
    char *line = text;
    while (*line != '\0') {
	size_t length = strcspn(line, "\n");
	if (line[strspn(line, " \t")] == '#')
	    memset(line, ' ', length);

	line += length;
	if (*line == '\n')
	    line++;
    }
}

/* The text after the visibility attribute which starts at 's', or NULL
   if there is none. */
static char *afterMark(char *s)
{
    static const char *const tokens[] = {
	"__attribute__", "(", "(", "visibility", "(", "\"hidden\"", ")", ")", ")"
    };
    size_t ntokens = sizeof tokens / sizeof tokens[0];

    for (size_t i = 0; i < ntokens; i++) {
	if (!startsWith(s, tokens[i]))
	    return NULL;
	s = skipSpace(s + strlen(tokens[i]));
    }
    return s;
}

/* The text after the next visibility attribute in 's', or NULL. */
static char *nextHidden(char *s)
{
    for (; *s != '\0'; s++) {
	char *decl = afterMark(s);
	if (decl != NULL)
	    return decl;
    }
    return NULL;
}

/* Blanks the text from 'from' to the bracket which closes the one at
   'open'.  Does nothing if that bracket is not closed. */
static void blankBracketed(char *from, char *open)
{
    char left = *open;
    char right = left == '[' ? ']' : ')';

    int depth = 0;
    for (char *s = open; *s != '\0'; s++) {
	if (*s == left)
	    depth++;
	else if (*s == right)
	    depth--;

	if (depth == 0) {
	    memset(from, ' ', (size_t) (s + 1 - from));
	    return;
	}
    }
}

/* Blanks what is not part of a declarator: array bounds, which come
   between a name and the '=' or ',' after it, and other attributes, in
   both the '[[...]]' and the '__attribute__ ((...))' form. */
static void blankBoundsAndAttributes(char *decl)
{
    for (char *s = decl; *s != '\0'; s++) {
	if (*s == '[') {
	    blankBracketed(s, s);
	} else if (startsWith(s, "__attribute__")) {
	    char *open = skipSpace(s + strlen("__attribute__"));
	    if (*open == '(')
		blankBracketed(s, open);
	}
    }
}

/* Writes the identifier which the text from 'start' to 'end' ends with,
   if any: 'name' for 'const char *name '. */
static void writeLastIdent(const char *start, const char *end, FILE *out)
{
    while (end > start && isSpace(end[-1]))
	end--;

    const char *name = end;
    while (name > start && isIdentChar(name[-1]))
	name--;

    /* an identifier does not start with a digit */
    while (name < end && !isIdentStart(*name))
	name++;

    if (name < end)
	fprintf(out, " %.*s\n", (int) (end - name), name);
}

/* 'int a = 0, b' declares the name before each ',' or '='. */
static void writeVariables(char *decl, FILE *out)
{
    char *var = strtok(decl, ",");
    while (var != NULL) {
	char *end = var + strcspn(var, "=");
	writeLastIdent(var, end, out);
	var = strtok(NULL, ",");
    }
}

/* 'SEXP do_foo(SEXP call)' declares the name before the first '(', at
   'paren'.  In 'int (name)(SEXP x)' and 'SEXP (*name)(SEXP)' the name
   is inside it. */
static void writeFunction(char *decl, char *paren, FILE *out)
{
    char *name = paren + 1;
    while (isSpace(*name) || *name == '*')
	name++;
    char *end = skipIdent(name);
    char *close = skipSpace(end);

    int parenthesized =
	isIdentStart(*name) && *close == ')' && *skipSpace(close + 1) == '(';
    if (parenthesized)
	writeLastIdent(name, end, out);
    else
	writeLastIdent(decl, paren, out);
}

/* Writes the names which a declaration declares. */
static void writeDeclared(char *decl, FILE *out)
{
    blankBoundsAndAttributes(decl);

    /* a function has its '(' before any '=' or ',' */
    char *first = strpbrk(decl, "(=,");
    if (first != NULL && *first == '(')
	writeFunction(decl, first, out);
    else
	writeVariables(decl, out);
}

int main(int argc, char **argv)
{
    if (argc != 3) {
	fprintf(stderr, "usage: mkhide file.i file.hide\n");
	return 2;
    }

    char *text = readFile(argv[1]);
    blankDirectives(text);

    /* binary: the names are compared with the output of nm, without CR */
    FILE *out = fopen(argv[2], "wb");
    if (out == NULL)
	fail(argv[2]);

    char *decl = nextHidden(text);
    while (decl != NULL) {
	char *end = decl + strcspn(decl, ";{");
	if (*end == '\0')
	    break;

	*end = '\0';
	writeDeclared(decl, out);
	decl = nextHidden(end + 1);
    }

    if (ferror(out) || fclose(out) != 0)
	fail(argv[2]);
    return 0;
}
