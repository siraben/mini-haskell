# Lynn's Classy only skips line comments. Save the four extra class
# declarations from the GHC prelude, then drop that entire block.
# Eq and its Int instance are already built in.
!prelude && /^class (Show|Functor|Applicative|Monad) / {
    classes = classes $0 "\n"
    count++
}
!prelude && /^-}$/ { prelude = 1; next }
!prelude { next }

# Keep the mini-haskell fixities. Lynn already supplies the five plain
# arithmetic operators, so replace their dotted aliases with the classes.
/^\(.\) = \(\..\.\);$/ {
    if (!aliases++) printf "%s", classes
    next
}
{ print }
END {
    if (count != 4 || aliases != 5) {
        print "Unexpected classy.hs prelude" > "/dev/stderr"
        exit 1
    }
}
