find . -iname '*.clj' | entr sh -c "./scripts/format.sh ; ./scripts/test.sh"
