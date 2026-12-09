{-| Functions for working with a filemode (A.K.A., `CMode`), that is, the Word16
    passed around UFS & derivatives for the ugo±rw[xsStT] file permissions.

    POSIX refers to the stat.st_mode bits corresponding to the mask S_IFMT (see
    below) as the file type, the 12 bits corresponding to the mask 07777 as the
    file mode bits and the least significant 9 bits (0777) as the file
    permission bits.

    Note that these functions do not handle the file type (block, regular,
    socket, etc.)
-}

-- !!! XXX !!!
-- update fstat to use this

module BasePlus.FilePerms
  ( parseFilePerms, filePermsParser )
where

import Base0
import Prelude  ( error )

-- base --------------------------------

import Control.Applicative  ( optional )
import Control.Monad.Fail   ( MonadFail( fail ) )
import Data.Bits            ( complement, (.&.), (.|.), (.>>.) )
import Data.Char            ( isAlpha, isOctDigit, digitToInt, toLower )
import Data.Functor         ( void )
import Data.List            ( intersect, intersperse, isInfixOf, sort, unwords
                            , words )
import GHC.Real             ( Integral )

-- base-unicode-symbols ----------------

import Prelude.Unicode  ( (×), (∈), (≠) )

-- containers --------------------------

import Data.Containers.ListUtils  ( nubOrd )

-- more-unicode ------------------------

import Data.MoreUnicode.Applicative  ( (⋪), (⋫), (∤) )
import Data.MoreUnicode.Bool         ( pattern 𝓕, pattern 𝓣 )
import Data.MoreUnicode.Char         ( ℂ )
import Data.MoreUnicode.Either       ( pattern 𝓛, pattern 𝓡 )
import Data.MoreUnicode.Functor      ( (⊳) )
import Data.MoreUnicode.Monoid       ( ф, ю )
import Data.MoreUnicode.Semigroup    ( (◇) )
import Data.MoreUnicode.String       ( 𝕊 )
import Data.MoreUnicode.Text         ( 𝕋 )

-- natural -----------------------------

import Natural.Length  ( ỻ )

-- parsers -----------------------------

import Text.Parser.LookAhead  ( lookAhead )

-- tasty -------------------------------

import Test.Tasty  ( TestTree, defaultMain, testGroup )

-- tasty-hunit -------------------------

import Test.Tasty.HUnit  ( (@?=), assertBool, assertFailure, testCase )

-- text --------------------------------

import qualified  Data.Text  as  T

-- tfmt --------------------------------

import Text.Fmt  ( fmt )

-- trifecta ----------------------------

import Text.Trifecta  ( Parser, ErrInfo( _errDoc ), Result( Failure, Success )
                      , char, choice, eof, oneOf, option, parseString, satisfy
                      , sepBy1, spaces, try, unexpected
                      )

--------------------------------------------------------------------------------

-- testing helpers -----------------------------------------

{-| test that a parse is successful, and produced the expected result -}
checkSuccessfulParse ∷ (Eq α,Show α,Integral α) => (Parser α, 𝕊) → α → TestTree
checkSuccessfulParse (parser,input) expect = testCase (show input) $
  -- we need the eof here to check that the input string is fully consumed
  case parseString (parser ⋪ eof) ф input of
    Failure err → assertFailure $ show err
    Success result →
      assertBool ([fmt|0o%04o ≡ 0o%04o|] result expect) (result ≡ expect)

----------------------------------------

{-| check that a parse fails, and that `msg` is an infix of the resultant error
 -}
checkUnsuccessfulParse ∷ HasCallStack => (Parser α,𝕊) → 𝕊 → TestTree
checkUnsuccessfulParse (parser,str) msg =
  let msg' = [fmt|%w : %s|] str msg
  in  testCase msg' $
    -- we need the eof here to check that the input string is fully consumed
    let r = parseString (parser⋪eof) ф str
    in  case r of
      Success _ → assertFailure $ [fmt|parse of %s unexpectedly succeeded|] str
      Failure e → let eMsg = unwords ∘ words $ show (_errDoc e)
                  in  assertBool ([fmt|"%s" `isInfixOf` "%s"|] msg eMsg)
                                 (msg `isInfixOf` eMsg)

----------------------------------------

{-| check that a parse fails, do not check the error msg -}
checkFailedParse ∷ HasCallStack => (Parser α,𝕊) → 𝕊 → TestTree
checkFailedParse (parser,str) msg =
  let failed (Failure _) = 𝓣
      failed (Success _) = 𝓕
  -- we need the eof here to check that the input string is fully consumed
      msg' = [fmt|%w : %s|] str msg
  in  testCase msg' $ assertBool str (failed $ parseString (parser⋪eof) ф str)

----------------------------------------

{-| error message for trying to use, e.g., u-x without a prior u+a -}
priorSettingClause ∷ ℂ → 𝕊
priorSettingClause u =
  unwords [ "attempt to use '-' clause on user \""◇ [u] ◇ "\" without prior"
          , "setting clause for this user" ]

------------------------------------------------------------

-- | 0777 or 07777; the leading '0' is mandatory.
octalMode ∷ Parser Word16
octalMode = do
  _  ← char '0' ⋪ optional (char 'o')
  ds ← some (satisfy isOctDigit)
  let val = foldl' (\acc d → acc×8 + fromIntegral (digitToInt d)) (0∷Word16) ds
  if val > 0o7777
  then unexpected "octal perms larger than 07777"
  else return val

--------------------

octalModeTests ∷ TestTree
octalModeTests =
  let (≈) ∷ HasCallStack => 𝕊 → Word16 → TestTree
      input ≈ expect = checkSuccessfulParse (octalMode,input) expect
      (‼) ∷ HasCallStack => 𝕊 → 𝕊 → TestTree
      s ‼ m = checkUnsuccessfulParse (octalMode, s) m
      (¡) ∷ HasCallStack => 𝕊 → 𝕊 → TestTree
      perms ¡ m = checkFailedParse (filePermsParser, perms) m
  in  testGroup "octalMode" $
        [ "0777"    ≈ 0o777
        , "0o777"   ≈ 0o777
        , "07777"   ≈ 0o7777
        , "0o7777"  ≈ 0o7777

        , "0777x"   ¡ "cruft check"
        , "0778"    ¡ "octal chars only, please"
        , "077770"  ¡ "cruft check"
        , "777"     ¡ "octal without leading zero is rejected"
        , "o777"    ¡ "octal without leading zero is rejected"

        , "010000"  ‼ "unexpected octal perms larger than 07777"
        , "0o10000" ‼ "unexpected octal perms larger than 07777"
        ]

--------------------

{- | E.g., "rwsrwsrwt", "rwsr-Sr-t", "rwxrwxrwx"; as might be found in the
     output of 'ls' but there is no parsing of a leading file-type char.

     In each triplet the third slot may be:
       'x' → execute only
       '-' → neither
       's' (user/group slots) or 't' (other slot) → execute + special bit
       'S' (user/group slots) or 'T' (other slot) → special bit, no execute
-}

lsMode ∷ Parser Word16
lsMode = do
  let rw c v = (char c ⋫ pure v) ∤ (char '-' ⋫ pure 0)

      userTriplet = do
        r ← rw 'r' 0o400
        w ← rw 'w' 0o200
        x ← choice [ char 'x' ⋫ pure 0o100
                   , char 's' ⋫ pure (0o100 .|. 0o4000)
                   , char 'S' ⋫ pure 0o4000
                   , char '-' ⋫ pure 0
                   ]
        return (r .|. w .|. x)

      groupTriplet = do
        r ← rw 'r' 0o040
        w ← rw 'w' 0o020
        x ← choice [ char 'x' ⋫ pure 0o010
                   , char 's' ⋫ pure (0o010 .|. 0o2000)
                   , char 'S' ⋫ pure 0o2000
                   , char '-' ⋫ pure 0
                   ]
        return (r .|. w .|. x)

      otherTriplet = do
        r ← rw 'r' 0o004
        w ← rw 'w' 0o002
        x ← choice [ char 'x' ⋫ pure 0o001
                   , char 't' ⋫ pure (0o001 .|. 0o1000)
                   , char 'T' ⋫ pure 0o1000
                   , char '-' ⋫ pure 0
                   ]
        return (r .|. w .|. x)

  u ← userTriplet
  g ← groupTriplet
  o ← otherTriplet
  return (u .|. g .|. o)

--------------------

lsModeTests ∷ TestTree
lsModeTests =
  let (≈) ∷ HasCallStack => 𝕊 → Word16 → TestTree
      input ≈ expect = checkSuccessfulParse (lsMode ⋪ eof,input) expect
      (¡) ∷ HasCallStack => 𝕊 → 𝕊 → TestTree
      perms ¡ msg = checkFailedParse (filePermsParser, perms) msg

  in  testGroup "lsMode"
        [ "rwxr-xr--"  ≈ 0o754
        , "--------T"  ≈ 0o1000
        , "--------t"  ≈ 0o1001
        , "--S------"  ≈ 0o4000
        , "--s------"  ≈ 0o4100
        , "-----S---"  ≈ 0o2000
        , "-----s---"  ≈ 0o2010
        , "rwxr--r-x"  ≈ 0o0745
        , "rwsr-Sr-t"  ≈ (0o0745 .|. 0o4100 .|. 0o2000 .|. 0o1001)
        , "rwxr-xr-"   ¡ "too few characters"
        , "rwxr-xr---" ¡ "too many characters"
        , "rwxrgxr--"  ¡ "that g doesn't belong there"
        , "rxwr-xr--"  ¡ "x, w in the wrong positions"
        , "rwxr–xr--"  ¡ "that's an en-dash, not a hyphen"
        , "rwxr—xr--"  ¡ "that's an em-dash, not a hyphen"
        ]

----------------------------------------

{-| Parse the 'who' bit of a chmod spec - the u(ser)/g(roup)/o(ther) or a(ll)
    character(s).  We fail if:
    -) any character other than 'u','g','o' or 'a' is seen
    -) any character is duplicated
    -) 'a' is specified in addtion to any other character

    The return value is a mask of the relevant bits, e.g., 0o2070 for 'g', being
    the 'g' bits (0o0070) OR-d with the setuid bit (0o2000).
-}
whoParser ∷ Parser Word16
whoParser = do
  -- in the unlikely event that we add/change this, double-check the
  -- `unWho` function, which reverses this (for the sake of error
  -- messages) - but will error if it hits an unexpected value
  let whoBit 'u' = 0o4700
      whoBit 'g' = 0o2070
      whoBit 'o' = 0o1007
      whoBit 'a' = 0o7777
      whoBit c   = error $ [fmt|chmodMode whoBit op %w|] c

  ws ← some (oneOf "ugoa")
  let nub_ws = nubOrd ws
      intsct_ugo = intersect nub_ws "ugo"
  when (ỻ nub_ws ≠ ỻ ws) $
    fail ([fmt|duplicate who specifiers found in '%s'|] ws)
  when ('a' ∈ ws ∧ 0 ≠ ỻ intsct_ugo) $
    fail $ [fmt|'a' may not be combined with %s in %s|]
           (intersperse '/' $ sort intsct_ugo) ws
  return (foldr ((.|.) ∘ whoBit) 0 ws)

--------------------

{-| Reinterpret a bit mask to say who it applies to u(ser)/g(roup)/o(ther) or
    a(ll).  This is used for generating nicer error messages. -}
-- Clearly, if we miss a possibility here, we're in trouble.  By inspection, I
-- assert that we've covered all the possible values; being the sum "ORs" of the
-- values that `whoParser` may emit.
unWho ∷ Word16 → 𝕊
unWho 0o1007 = "o"
unWho 0o2070 = "g"
unWho 0o3077 = "go"
unWho 0o4700 = "u"
unWho 0o5707 = "uo"
unWho 0o6770 = "ug"
unWho 0o7777 = "a"
unWho x      = error $ [fmt|unknown unWho: 0o%04o|] x

----------------------------------------

{-| Parse a special bit specifier (one of [sStT]), return the applicable
    bitmask.  Other characters just return an empty bitmask, so a regular
    'r'/'w'/'x' doesn't cause an issue.  We could try to catch wacky characters
    here, but that should be done by refusing to parse them before we get here.
-}
specialBit ∷ ℂ → 𝕊 → Word16 → ℂ → Parser Word16
specialBit op ps who c =
  let w = unWho who
      emsg = [fmt|'%s' is not applicable to %s in %s%s%s|] [c] w w [op] ps
  in  case toLower c of
        -- 's'/'S': setuid for u, setgid for g
        's' | who .&. 0o0770 ≠ 0 → return $ 0o6000 .&. who
            | otherwise          → fail $ emsg
        -- 't'/'T': sticky (o or 'a')
        't' | who .&. 0o0007 ≠ 0 → return $ 0o1000 .&. who
            | otherwise          → fail $ emsg
        _   → return $ 0

----------------------------------------

{-| Parse out the perms from the last bit of a chmod clause, e.g., in "g+rwS",
    the "rwS" bit.  The `who` is used to check that [sStT] are only applied to
    appropriate users ([tT] to "other", for example).  The "op" value is used
    only for error messages.  For something like rwS, this should return
    0o0444 .|. 0o0222 .|. 0o06000 == 0o6666; which is later masked againt the
    user (g = 0o2070, see `whoParser`) to give 0o2060.  How that value is used
    depends on the op (the "+" in our example).
 -}
permsParser ∷ ℂ → Word16 → Parser Word16
permsParser op who = do
  -- Termination test: either the input ended, or next the char is not
  -- alphabetic. `lookAhead` consumes nothing in either case.
  let end_of_token ∷ Parser ()
      end_of_token = eof ∤ void (lookAhead (satisfy (not ∘ isAlpha)))

      -- Map from a perm char (one of [rwxastST]) to its bitmask; which is
      -- then masked against the 'who'; hence all the possible values of an
      -- (e.g.,) 'w' are represented here.  Clearly, if this is matched
      -- against an invalid character, there will be an error
      perm_bit ∷ ℂ → Word16
      perm_bit 'r' = 0o0444
      perm_bit 'w' = 0o0222
      perm_bit 'x' = 0o0111
      perm_bit 'a' = 0o0777
      perm_bit 's' = 0o0110          -- implies x on the affected classes
      perm_bit 't' = 0o0001          -- ditto, for the sticky variant
      perm_bit 'S' = 0              -- 'S' contributes no permission bits
      perm_bit 'T' = 0              -- 'T' contributes no permission bits
      perm_bit c   = error $ [fmt|chmodMode perm_bit %w|] c

  -- check the oneOf value here against the valid inputs to `perm_bit`
  ps ∷ 𝕊 ← choice [try (some (oneOf "rwxstSTa") ⋪ end_of_token)]
  let base     = foldr ((.|.) ∘ perm_bit) 0 ps
      nub_ps   = nubOrd ps
      intsct_rwx = intersect nub_ps "rwx"
      intsct_ST  = intersect nub_ps "ST"

  -- these tests seem a bit agricultural, I had originally had these kinds
  -- of things fail to parse: but this way, we get much clearer error
  -- messages
  specials ← foldM (\ b c → (b .|.) ⊳ specialBit op ps who c) 0 ps
  when (ỻ nub_ps ≠ ỻ ps) $
    fail ([fmt|duplicate permissions found in '%s'|] ps)
  when ('a' ∈ ps ∧ 0 ≠ ỻ intsct_rwx) $
    fail $ [fmt|'a' may not be combined with %s in %s|]
           (intersperse '/' $ sort intsct_rwx) ps
  when ('a' ∈ ps ∧ 0 ≠ ỻ intsct_ST) $
    fail $ [fmt|'a' contradicts %s in %s|] (intersperse ',' intsct_ST) ps
  when ('x' ∈ ps ∧ 0 ≠ ỻ intsct_ST) $
    fail $ [fmt|'x' contradicts %s in %s|] (intersperse ',' intsct_ST) ps
  return (base .|. specials)

----------------------------------------

{-| apply a clause from the right to some accumulator; so, given (e.g.,)
    "u=rwS,g=s,o=rT"; each of "u=rwS", "g=s", "o=rT" is a clause; this function
    applies them one-at-a-time to an accumulator (the input `(m,users_so_far)`).

    We take `(m,users_so_far)` where `m` is the accumulated mode; and apply
    "`perms` masked by `who`" to that `m` as appropriate to the `op`.  See
    `chmodMode` for the meanings of the various `op` values.  We keep a track
    of the users seen so far so that we can error if a clause tries to, e.g.,
    apply g-w without previously citing g+a or similar.  At this time, we don't
    check that the specific mode bits - the "-w" in "g+a,g-w" have been set, so
    "g+rx,g-w" would go unpunished.  Maybe we can fix that in the future.
 -}
applyClause ∷ MonadFail η =>
              (Word16,Word16) → (Word16,ℂ,Word16) → η (Word16,Word16)
applyClause (m,users_so_far) (who, op, perms) =
  let pp     = perms .&. who -- the perms; applied to specific user(s)
      ecl w  = [fmt|attempt to use '-' clause on user %w without prior %s|]
               (unWho w) "setting clause for this user"
      result = case op of
                 -- check these against the valid characters in `op_parser` in
                 -- `chmodMode`
                 '+' → 𝓡 $ m .|. pp
                 '/' → -- 0o0777 to mask out the special bits, which do not
                       -- partake
                       𝓡 $ m .|. (complement pp .&. who .&. 0o0777)
                 '=' → 𝓡 $ m .|. (who .&. pp)
                 '-' → if users_so_far .&. who ≡ 0
                       then 𝓛 $ ecl who
                       else 𝓡 $ m .&. (complement pp)
                 _   → 𝓛 $ [fmt|chmodMode applyClause op %w|] op
  in either fail (\ r → return (r,users_so_far .|. who)) result

----------------------------------------

{-| Parse a mode line as comma-separated sets of permissions on
    user/group/other, read from left-to-right, each of the form

      WhoOpBits

    Who may be

      u - user
      g - group
      o - others

      ug,gu,go,og,uo,ou - combine any two other "who"s.  "a" may not be combined
                          in this way

      a - each of u,g,o

      An absent Who preceding a valid op will be taken to mean "a"

    Op may be

      + - Add the bits to this user.
      / - Add the complement of the bits to the user.  The special bits [sStT]
          will not be complemented in or out.
      = - Set exactly these bits to the user.
      - - Remove the cited bits from the user.  Only valid for overriding, hence
          never as the first clause

    Bits may be:
      r - read bit
      w - write bit
      x - execute bit
    The bits below do will not be parsed in conjunction with the "/" Op.
      s - setuid bit, implies execute bit (applicable to u,g only)
      S - setuid bit, without execute bit (applicable to u,g only)
      t - sticky bit, implies execute bit (applicable to o only)
      T - sticky bit, without execute bit (applicable to o only)

    An explicit attempt to add, say, a setuid bit to an "o" Who will fail to
    parse.  However, something like (e.g.) "a+s" will result in the setuid bit &
    execute bits being set on the "u","g" who with /neither/ being set on "o".

    The list of clauses is read from l-r, with later clauses overriding earlier
    clauses.

    We attempt to catch contradictions (e.g., "u+aS", as the 'S' implies no 'x'
    on the 'u' which contradicts the 'a') but not redundancies/no-ops in
    applying operations left-to-right (e.g., "a+rx,g-w", where the "g-w" doesn't
    actually change anything).  **However** we do catch specifically attempts to
    '-' against users not previously cited, e.g., "u+w,g-r" as this surely
    suggests a typo.

    EXAMPLES:

    "u+rw,g/w,o-x"  -  rw-r-xrw-
    "u+s,+t,o=a"    -  --s---rwt
    "ug+wx"         -  -wx-wx---
    "a+rx"          -  r-xr-xr-x
    "a=rx"          -  r-xr-xr-x
    "a/w"           -  r-xr-xr-x
    "+rx"           -  r-xr-xr-x
    "=rx"           -  r-xr-xr-x
    "/w"            -  r-xr-xr-x
    "ga+rx" -- FAIL -  cannot mix "a" with other who
    "g+rxa" -- FAIL -  cannot mix "a" with other bit
    "u-w"   -- FAIL -  cannot use an "-" as the first clause

-}

-- | e.g. u+rw,g-w,o=a,u+s,+t,u=rS; empty who-list defaults to 'a' (all of ugo).
--
-- Permission letters:
--   's' → x on affected classes, plus setuid (u) / setgid (g)
--   'S' → setuid (u) / setgid (g) WITHOUT x   (non-standard extension)
--   't' → x on affected classes, plus sticky bit
--   'T' → sticky bit WITHOUT x                (non-standard extension)
chmodMode ∷ Parser Word16
chmodMode = do
  let -- check these against the valid uses in `applyClause`
      op_parser = oneOf "+-=/"

      chmodClause ∷ Parser (Word16,ℂ,Word16)
      chmodClause = do
        who ← option 0o7777 whoParser   -- empty lhs == 'a'
        op ← op_parser
        perms ← permsParser op who
        return (who, op, perms)

  clauses    ← chmodClause `sepBy1` char ','
  (result,_) ← foldM applyClause (0,0) clauses
  return $ result
  where


--------------------

chmodModeTests ∷ TestTree
chmodModeTests =
  let (≈) ∷ HasCallStack => 𝕊 → Word16 → TestTree
      input ≈ expect = checkSuccessfulParse (chmodMode ⋪ eof,input) expect

      (‼) ∷ HasCallStack => 𝕊 → 𝕊 → TestTree
      perms ‼ msg = checkUnsuccessfulParse (chmodMode, perms) msg

  in  testGroup "chmodMode"
        [ "u+r"   ≈ 0o400
        , "u+x"   ≈ 0o100
        , "u+xx"  ‼ "duplicate permissions found in 'xx'"
        , "u=w"   ≈ 0o200
        , "u/x"   ≈ 0o600
        , "u+rw"  ≈ 0o600

        , "u+rw,g/w,o+x" ≈ 0o651
        , "u+rw,g/w,o-x" ‼ priorSettingClause 'o'
        , "ug+wx" ≈ 0o330
        , "a+rx"  ≈ 0o555
        , "a=rx"  ≈ 0o555
        , "a/w"  ≈ 0o555
        , "+rx"  ≈ 0o555
        , "=rx"  ≈ 0o555
        , "/w"  ≈ 0o555
        , "u+s"   ≈ 0o4100
        , "u+S"   ≈ 0o4000
        , "g+s"   ≈ 0o2010
        , "g+S"   ≈ 0o2000
        , "ug+s"  ≈ 0o6110
        , "ug+S"  ≈ 0o6000
        , "o+t"   ≈ 0o1001
        , "o+T"   ≈ 0o1000
        , "uo+st" ≈ 0o5101
        , "uo+ST" ≈ 0o5000
        , "uo+sT" ≈ 0o5100
        , "uo+St" ≈ 0o5001

        , "ga+rx" ‼ "'a' may not be combined with g in ga"
        , "gg+rx" ‼ "duplicate who specifiers found in 'gg'"
        , "g+rxa" ‼ "'a' may not be combined with r/x in rxa"
        , "g+sa,o=rx" ≈ 0o2075

        , "g+aw"  ‼ "'a' may not be combined with w in aw"
        , "g+awr" ‼ "'a' may not be combined with r/w in aw"
        , "g+aS"  ‼ "'a' contradicts S in aS"
        , "a+aST" ‼ "'a' contradicts S,T in aST"
        , "a+xST" ‼ "'x' contradicts S,T in xST"
        , "o+xT"  ‼ "'x' contradicts T in xT"
        , "g+t"   ‼ "'t' is not applicable to g in g+t"
        , "o+S"   ‼ "'S' is not applicable to o in o+S"

        , "g+rx" ≈ 0o050
        , "u+rw,g+rw" ≈ 0o660
        , "g/r" ≈ 0o030
        , "o=a" ≈ 0o007
        , "g+x,g-r" ≈ 0o010
        , "g+a,g-r" ≈ 0o030
        , "a+x,g-r" ≈ 0o111
        , "a+a,g-r" ≈ 0o737

        , "a+x,g-r" ≈ 0o111
        , "go=a,g-w" ≈ 0o057
        , "a=a,g-w" ≈ 0o757
        , "a+rw,g-w" ≈ 0o646

        , "g-r"          ‼ priorSettingClause 'g'
        , "u+x,g-r"      ‼ priorSettingClause 'g'
        , "o=a,g-w"      ‼ priorSettingClause 'g'
        , "u+rw,g-w"     ‼ priorSettingClause 'g'
        , "u+rw,g-w,o=a" ‼ priorSettingClause 'g'
        , "u+rw,o=a,g-w" ‼ priorSettingClause 'g'

        , "u+rw,a=a,g-w" ≈ 0o757
        , "a+rw,o-w" ≈ 0o664
        , "u+x" ≈ 0o0100
        , "u+s" ≈ 0o4100
        , "u+S" ≈ 0o4000
        , "+t" ≈ 0o1001
        , "u+s,+t" ≈ 0o5101
        , "u+s,+t,o=a" ≈ 0o5107
        , "u+s,+T,o=a" ≈ 0o5107
        , "u=rwS,o=rT" ≈ 0o5604
        , "u=rwS,g=s,o=rT" ≈ 0o7614
        -- test for ordering, with reading l→r so a-r "overrides"
        , "u=rwS,g=s,o=rT,a-r" ≈ 0o7210
        ]

----------------------------------------

{-| render the brwxr-xr-- bit of an 'ls'-style output line -}
permLSTxt ∷ Word16 → 𝕋
permLSTxt p =
  let -- fstat user perms
      permsUser  ∷ Word8
      permsUser  = fromIntegral $ (p .&. 0o700) .>>. 6
      -- fstat group perms
      permsGroup ∷ Word8
      permsGroup = fromIntegral $ (p .&. 0o070) .>>. 3
      -- fstat other perms
      permsOther ∷ Word8
      permsOther = fromIntegral $ p .&. 0o007

      -- '-' for no perm; c for regular perm (r/w/x); upper case s for irregular
      -- perm without c (setUserID/setGroupID: S || sticky bit: T); lower case
      -- s for irregular perm with c
      t'' c i s i' n = [fmt|%t|] (case (i .&. n ≡ 0, i' .&. p ≡ 0) of
                                    (𝓣,𝓣) → "-"
                                    (𝓣,𝓕) → T.toUpper s
                                    (𝓕,𝓣) → c
                                    (𝓕,𝓕) → s)
      -- Simple mask to character, c is character, i is bitmask to match
      -- like t'' but using ⵥ for the irregular char; which should never be
      -- used, since the mask for the irregular char is 0
      t' c i n = t'' c i "ⵥ" 0 n
      t s x n = -- Word16 (0b000-0b111) → rwx with s+t for uid/sticky bits
        ю [ t' "r" 4 n, t' "w" 2 n, t'' "x" 1 s x n ]
  in  [fmt|%t%t%t|] (t "s" 0o4000 $ permsUser) (t "s" 0o2000 $ permsGroup)
                    (t "t" 0o1000 $ permsOther)

--------------------

permLSTxtTests ∷ TestTree
permLSTxtTests =
  let (≈) ∷ HasCallStack => Word16 → 𝕋 → TestTree
      input ≈ expect =
        testCase ([fmt|0o%04o ≈ %w|] input expect) $ permLSTxt input @?= expect
  in  testGroup "permLSTxt" $
        [ 0o0000 ≈ "---------"
        , 0o0333 ≈ "-wx-wx-wx"
        , 0o0444 ≈ "r--r--r--"
        , 0o0666 ≈ "rw-rw-rw-"
        , 0o0777 ≈ "rwxrwxrwx"
        , 0o0654 ≈ "rw-r-xr--"
        , 0o7000 ≈ "--S--S--T"
        , 0o7777 ≈ "rwsrwsrwt"
        ]

----------------------------------------

filePermsParser ∷ Parser Word16
filePermsParser = spaces ⋫ choice [ octalMode, lsMode, chmodMode] ⋪ spaces ⋪ eof

parseFilePerms ∷ String → Result Word16
parseFilePerms = parseString filePermsParser ф

--------------------

parseFilePermsTests ∷ TestTree
parseFilePermsTests =
  let perms ≈ exp = testCase perms $ case (parseFilePerms perms) of
        Failure e →  assertFailure ("failed: " ◇ show e)
        Success r →
          assertBool ([fmt|expected: 0o%04o, got 0o%04o|] exp r) (r ≡ exp)

      (‼) ∷ HasCallStack => 𝕊 → 𝕊 → TestTree
      perms ‼ m = checkUnsuccessfulParse (filePermsParser, perms) m
      (¡) ∷ HasCallStack => 𝕊 → 𝕊 → TestTree
      perms ¡ m = checkFailedParse (filePermsParser, perms) m

  in  testGroup "parseFilePerms" $
        [ -- octal mode tests --
          "0777" ≈ 0o777
        , "0o777" ≈ 0o777
        , "07777" ≈ 0o7777
        , "0o7777" ≈ 0o7777
        , "7777" ¡ "missing leading 0"
        , "010000" ‼ "octal perms larger than 07777"
        , "0o10000" ‼ "octal perms larger than 07777"

        -- ls mode tests --
        , "rwxr-xr--" ≈ 0o0754
        , "rwsr-Sr-t" ≈ 0o7745

        -- chmod mode tests --
        , "u+rw,g-w,o=a" ‼ priorSettingClause 'g'
        , "u+rw,g/w,o=a" ≈ 0o0657
        , "u+s,+t"       ≈ 0o5101
        , "+s,+t"        ≈ 0o7111
        , "u=rwS,o=rT"   ≈ 0o5604
        , "-w"           ¡ "no user specified for -w"
        ]

-- tests ---------------------------------------------------

tests ∷ TestTree
tests = testGroup "FilePerms" [ octalModeTests, lsModeTests
                              , chmodModeTests, permLSTxtTests
                              , parseFilePermsTests ]

_test ∷ IO()
_test = defaultMain tests

-- that's all, folks! ----------------------------------------------------------
