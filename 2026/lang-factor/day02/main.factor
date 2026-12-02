USING: assocs command-line io io.encodings.utf8 io.files
math math.parser namespaces sequences sorting kernel
namespaces prettyprint ;
IN: day01

: color-indicies ( -- map )
    H{ { CHAR: r 0 } { CHAR: o 1 } { CHAR: y 2 } { CHAR: g 3 } { CHAR: b 4 } { CHAR: v 5 } } ;

: color-delta ( prev next -- n )
     [ color-indicies at ] bi@ 2dup < [ swap - ] [ - 6 swap - ] if ;

: step ( total prev next -- total' )
    2dup = [ 2drop 6 ] [ color-delta ] if + ;

: distance ( instructions -- n )
    [ CHAR: r prefix but-last ] keep
    0 [ step ] 2reduce ;

: solve1 ( instructions -- n )
    distance ;

: color-sort ( ...  a -- ... b )
    dup CHAR: r = [ drop 0 ] [ color-indicies at 6 swap - ] if ;

: solve2 ( instructions -- n )
    [ color-sort ] sort-by distance ;

: main ( -- )
    0 command-line get ?nth
    [ utf8 file-contents dup
       "Part 1:" print solve1 number>string print
       "Part 2:" print solve2 number>string print
    ]
    [ "Expected a path to input text, e.g.:\n\t`factor ./day01/main.factor ../inputs/day01.txt`" print ] if* ;

MAIN: main
