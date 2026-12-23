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

/* Usage: mkhide file.i file.nm file.hide

   Writes the names which a C file hides, one per line in the format of
   the output of $(NM) | $(SED) $(SYMPAT).  A name can be written more
   than once.  It is used by the '%.hide' rule in MkRules.rules: see
   'Rdll.hide' in Makefile.

   file.i is the preprocessed file.  It is made with
   HAVE_VISIBILITY_ATTRIBUTE defined, so attribute_hidden and
   attribute_visible expand to the visibility attribute.  A declaration
   is the text from there to the next ';' or '{':

       __attribute__ ((visibility ("hidden"))) SEXP do_foo(SEXP call, SEXP op)
       __attribute__ ((visibility ("hidden"))) int R_Foo = 0, R_Bar;

   A file hides the names it declares as hidden.  A file which has

       #pragma GCC visibility push(hidden)

   before its definitions, and no matching pop, is hidden by default:
   it hides all that its object defines (the names in file.nm), apart
   from the names it declares as visible.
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

/* The text after a sequence of tokens which starts at 's', with any
   space between them, or NULL if it does not start there. */
static char *afterTokens(char *s, const char *const *tokens, size_t ntokens)
{
    for (size_t i = 0; i < ntokens; i++) {
	if (!startsWith(s, tokens[i]))
	    return NULL;
	s = skipSpace(s + strlen(tokens[i]));
    }
    return s;
}

typedef struct {
    char **items;
    size_t count, capacity;
} Names;

static void addName(Names *names, const char *name, size_t length)
{
    if (names->count == names->capacity) {
	names->capacity = 2 * names->capacity + 16;
	names->items = realloc(names->items, names->capacity * sizeof(char *));
    }

    char *copy = malloc(length + 1);
    if (names->items == NULL || copy == NULL)
	fail("mkhide");
    memcpy(copy, name, length);
    copy[length] = '\0';
    names->items[names->count++] = copy;
}

static int hasName(const Names *names, const char *name)
{
    for (size_t i = 0; i < names->count; i++) {
	if (strcmp(names->items[i], name) == 0)
	    return 1;
    }
    return 0;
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

/* The line after the one at 'line', or the end of the text. */
static char *nextLine(char *line)
{
    line += strcspn(line, "\n");
    if (*line == '\n')
	line++;
    return line;
}

/* Whether the text ends inside '#pragma GCC visibility push(hidden)'. */
static int endsHiddenByDefault(char *text)
{
    static const char *const pragma[] = {"#", "pragma", "GCC", "visibility"};
    static const char *const pushHidden[] = {"push", "(", "hidden", ")"};
    enum { MAX_DEPTH = 64 };

    /* hidden[depth] is what the innermost push in effect asks for */
    int hidden[MAX_DEPTH + 1] = {0};
    int depth = 0;

    for (char *line = text; *line != '\0'; line = nextLine(line)) {
	char *action = afterTokens(line + strspn(line, " \t"), pragma, 4);
	if (action == NULL)
	    continue;

	if (startsWith(action, "pop") && depth > 0)
	    depth--;
	else if (startsWith(action, "push") && depth < MAX_DEPTH)
	    hidden[++depth] = afterTokens(action, pushHidden, 4) != NULL;
    }
    return hidden[depth];
}

/* Blanks the line markers and pragmas which the preprocessor leaves. */
static void blankDirectives(char *text)
{
    for (char *line = text; *line != '\0'; line = nextLine(line)) {
	if (line[strspn(line, " \t")] == '#')
	    memset(line, ' ', strcspn(line, "\n"));
    }
}

/* The text after the next attribute for 'visibility' ("hidden" or
   "default", with its quotes) in 's', or NULL if there is none. */
static char *nextMarked(char *s, const char *visibility)
{
    const char *const tokens[] = {
	"__attribute__", "(", "(", "visibility", "(", visibility, ")", ")", ")"
    };

    for (; *s != '\0'; s++) {
	char *decl = afterTokens(s, tokens, 9);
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

/* Adds the identifier which the text from 'start' to 'end' ends with,
   if any: 'name' for 'const char *name '. */
static void addLastIdent(const char *start, const char *end, Names *names)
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
	addName(names, name, (size_t) (end - name));
}

/* 'int a = 0, b' declares the name before each ',' or '='. */
static void addVariables(char *decl, Names *names)
{
    char *var = strtok(decl, ",");
    while (var != NULL) {
	char *end = var + strcspn(var, "=");
	addLastIdent(var, end, names);
	var = strtok(NULL, ",");
    }
}

/* 'SEXP do_foo(SEXP call)' declares the name before the first '(', at
   'paren'.  In 'int (name)(SEXP x)' and 'SEXP (*name)(SEXP)' the name
   is inside it. */
static void addFunction(char *decl, char *paren, Names *names)
{
    char *name = paren + 1;
    while (isSpace(*name) || *name == '*')
	name++;
    char *end = skipIdent(name);
    char *close = skipSpace(end);

    int parenthesized =
	isIdentStart(*name) && *close == ')' && *skipSpace(close + 1) == '(';
    if (parenthesized)
	addLastIdent(name, end, names);
    else
	addLastIdent(decl, paren, names);
}

/* Adds the names which a declaration declares. */
static void addDeclared(char *decl, Names *names)
{
    blankBoundsAndAttributes(decl);

    /* a function has its '(' before any '=' or ',' */
    char *first = strpbrk(decl, "(=,");
    if (first != NULL && *first == '(')
	addFunction(decl, first, names);
    else
	addVariables(decl, names);
}

/* The names which the text declares with an attribute for 'visibility'. */
static Names declaredWith(char *text, const char *visibility)
{
    Names names = {0};

    char *decl = nextMarked(text, visibility);
    while (decl != NULL) {
	char *end = decl + strcspn(decl, ";{");
	if (*end == '\0')
	    break;

	*end = '\0';
	addDeclared(decl, &names);
	decl = nextMarked(end + 1, visibility);
    }
    return names;
}

int main(int argc, char **argv)
{
    if (argc != 4) {
	fprintf(stderr, "usage: mkhide file.i file.nm file.hide\n");
	return 2;
    }

    char *text = readFile(argv[1]);
    int hiddenByDefault = endsHiddenByDefault(text);
    blankDirectives(text);

    /* binary: the names are compared with the output of nm, without CR */
    FILE *out = fopen(argv[3], "wb");
    if (out == NULL)
	fail(argv[3]);

    if (hiddenByDefault) {
	Names visible = declaredWith(text, "\"default\"");
	char *defined = readFile(argv[2]);

	char *name = strtok(defined, " \t\r\n");
	while (name != NULL) {
	    if (!hasName(&visible, name))
		fprintf(out, " %s\n", name);
	    name = strtok(NULL, " \t\r\n");
	}
    } else {
	Names hidden = declaredWith(text, "\"hidden\"");
	for (size_t i = 0; i < hidden.count; i++)
	    fprintf(out, " %s\n", hidden.items[i]);
    }

    if (ferror(out) || fclose(out) != 0)
	fail(argv[3]);
    return 0;
}
