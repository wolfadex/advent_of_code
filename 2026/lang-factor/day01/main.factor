USING: assocs command-line io io.encodings.utf8 io.files
math.parser namespaces sequences sorting kernel namespaces ;
IN: day01

: gather-nums ( path -- table )
    [let H{ } clone :> nums
        utf8 [ [ nums inc-at ] each-line ] with-file-reader
        nums sort-values ] ;

: solve1 ( table -- n )
    3 index-or-length tail-slice*
    [ first string>number ] map product ;

: solve2 ( table -- n )
    3 index-or-length head-slice
    [ first string>number ] map product ;

: main ( -- )
    0 command-line get ?nth
    [ gather-nums dup
      "Part 1:" print solve1 number>string print
      "Part 2:" print solve2 number>string print ]
    [ "Expected a path to input text, e.g.:\n\t`factor ./day01/main.factor ../inputs/day01.txt`" print ] if* ;

MAIN: main
