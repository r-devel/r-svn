## Usage: $(CC) -E -DHAVE_VISIBILITY_ATTRIBUTE ... file.c | awk -f mkhide.awk
##
## Prints the names which a preprocessed C file declares as hidden, in the
## format of the output of $(NM) | $(SED) $(SYMPAT).  It is used by the
## '.c.hide' rule in MkRules.rules: see 'Rdll.hide' in Makefile.
##
## With HAVE_VISIBILITY_ATTRIBUTE defined, attribute_hidden expands to the
## visibility attribute.  A declaration is the text from there to the next
## ';' or '{':
##
##     __attribute__ ((visibility ("hidden"))) SEXP do_foo(SEXP call, SEXP op)
##     __attribute__ ((visibility ("hidden"))) int R_Foo = 0, R_Bar;

BEGIN {
    ident = "[A-Za-z_][A-Za-z0-9_]*"
    mark_re = "__attribute__ *\\(\\( *visibility *\\( *\"hidden\" *\\) *\\)\\)"
    parenthesized_re = "^[ \t*]*" ident "[ \t]*\\)[ \t]*\\("
    in_decl = 0
}

## line markers and pragmas
/^[ \t]*#/ { next }

{
    line = $0
    while (line != "") {
	if (!in_decl) {
	    if (!match(line, mark_re))
		break
	    line = substr(line, RSTART + RLENGTH)
	    in_decl = 1
	    decl = ""
	}

	if (!match(line, /[;{]/)) {
	    decl = decl line " "
	    break
	}
	decl = decl substr(line, 1, RSTART - 1)
	line = substr(line, RSTART + 1)
	in_decl = 0
	declared(decl)
    }
}

END {
    for (name in hidden)
	print " " name
}

## 's' without the attributes among its declaration specifiers
function unattributed(s,    start, i, depth, c)
{
    gsub(/\[\[[^]]*\]\]/, " ", s)
    while (match(s, /__attribute__[ \t]*\(/)) {
	start = RSTART
	depth = 0
	for (i = RSTART + RLENGTH - 1; i <= length(s); i++) {
	    c = substr(s, i, 1)
	    if (c == "(")
		depth++
	    else if (c == ")" && --depth == 0)
		break
	}
	s = substr(s, 1, start - 1) " " substr(s, i + 1)
    }
    return s
}

## records the names which 'decl' declares
function declared(decl,    paren, other, n, i, before, after, parts)
{
    decl = unattributed(decl)
    gsub(/\[[^]]*\]/, "", decl)

    paren = index(decl, "(")
    other = match(decl, /[=,]/)
    if (!paren || (other && other < paren)) {
	## variables: 'int a = 0, b'
	n = split(decl, parts, ",")
	for (i = 1; i <= n; i++) {
	    sub(/=.*$/, "", parts[i])
	    sub(/[ \t]+$/, "", parts[i])
	    if (match(parts[i], ident "$"))
		hidden[substr(parts[i], RSTART)] = 1
	}
	return
    }

    before = substr(decl, 1, paren - 1)
    after = substr(decl, paren + 1)
    sub(/[ \t]+$/, "", before)

    if (after ~ parenthesized_re) {
	## 'int (name)(SEXP x)' and 'SEXP (*name)(SEXP)'
	match(after, ident)
	hidden[substr(after, RSTART, RLENGTH)] = 1
    } else if (match(before, ident "$")) {
	hidden[substr(before, RSTART)] = 1
    }
}
