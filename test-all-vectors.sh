find vectors/eras/conway/impl/dump/ -name pparams-by-hash -prune -o -type f -exec cabal run nes-cddl-hs -- nes.cddl {} True False \;
