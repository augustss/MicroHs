{-# LANGUAGE OverloadedStrings #-}
-- | Combinators, Just in Time — slides for a talk about the MicroHs JIT.
module Main (main) where

import           Miso (ms, text)
import           Miso.CSS (styleInline_)
import qualified Miso.Html as H
import qualified Miso.Html.Property as P
import           Miso.Slides
import           Miso.Slides.Diagram
import           Miso.String (MisoString)
import qualified Miso.String as MS
import qualified Miso.Svg as S
import qualified Miso.Svg.Property as SP

main :: IO ()
main = runSlides deck

-- | A slide whose heading can contain inline 'Html' (e.g., 'tt').
slideH :: [Html] -> [Html] -> Slide
slideH title body = Slide "content" (H.h2_ [] title : body) []

-- | Compact code block with an explicit font size so tall slides don't clip.
codeBlock :: MisoString -> [MisoString] -> Html
codeBlock sz ls =
  H.pre_ [styleInline_ ("font-size: " <> sz <> "; padding: 0.45em 0.8em; margin: 0.35em 0; line-height: 1.25")]
    [ H.code_ [] [text (MS.intercalate "\n" ls)] ]

-- | Inline code that can contain formatted children (e.g., subscripts).
ttH :: [Html] -> Html
ttH = H.code_ []

sub :: MisoString -> Html
sub s = H.sub_ [] [text s]

deck :: [Slide]
deck =
  [ Slide "title"
      [ H.img_
          [ P.src_ "adm3a-vax.jpg"
          , P.alt_ "Anachronistic candlelit study with an ADM-3A terminal and a VAX-11/780"
          , styleInline_ "position: absolute; inset: 0; width: 100%; height: 100%; max-height: none; object-fit: cover; z-index: 1;"
          ]
      ]
      []

  , bookmark '0' $
    titleSlideWith
      []
      "Combinators, Just in Time"
      "A JIT for MicroHs"
      [ author "Lennart Augustsson"
      , H.div_ [styleInline_ "position: absolute; bottom: 1.8em; left: 0; right: 0; text-align: center; font-size: 0.75em; color: #555"]
          [ link "mailto:lennart@augustsson.net" "lennart@augustsson.net"
          , "  ·  "
          , link "https://github.com/augustss/MicroHs" "https://github.com/augustss/MicroHs"
          ]
      ]

  , slide "What is MicroHs?"
      [ H.div_ [styleInline_ "font-size: 0.82em"]
          [ bullets
              [ H.span_ []
                  [ strong "A self-hosting Haskell compiler: "
                  , "~16k lines of Haskell with ~95 GHC extensions ("
                  , tt "RankNTypes", ", ", tt "GADTs", ", ", tt "FunctionalDependencies"
                  , ", ", tt "PolyKinds", ", ", tt "DerivingVia", ", ", tt "PatternSynonyms", ", …)."
                  ]
              , H.span_ []
                  [ strong "Simple target: "
                  , "compiles Haskell to ", strong "untyped λ-calculus + primitives"
                  , ", then bracket-abstracts to ", strong "combinators"
                  , " — no optimizer or overloading specializer."
                  ]
              , H.span_ []
                  [ strong "Small & portable: "
                  , "the full self-hosting ", tt "mhs", " binary is ~700 KB; portable C runtime runs on Unix, Windows, WebAssembly, and microcontrollers."
                  ]
              , H.span_ []
                  [ strong "Real-world features: "
                  , "green threads (", tt "MVar", ", ", tt "STM", ", async exceptions), FFI, ", tt "base", " + ", tt "mcabal", ", and an interactive REPL."
                  ]
              , H.span_ []
                  [ strong "The catch: "
                  , "combinator graph reduction is simple and compact, but slow."
                  ]
              ]
          ]
      , flow
          [ [strong "Haskell",     small "+ extensions"]
          , [strong "λ-calculus",  small "+ primitives"]
          , [strong "Combinators", small "compact graph"]
          , [strong "C Runtime",   small "eval / JIT"]
          ]
      ]

  , bookmark '1' $ titleSlide "Compiling with combinators" ""

  , slideH [tt "SKI", " and ", tt "BC", " combinators"]
      [ columns
          [ [ strong "Abstraction"
            , codeLines
                [ "[x] x     = I"
                , "[x] a     = K a     (a ≠ x)"
                , "[x] (f a) = S ([x]f) ([x]a)"
                , "[x] λy.e  = [x] ([y] e)"
                ]
            , strong "Optimization"
            , codeLines
                [ "S (K x) (K y) ⇒ K (x y)"
                , "S (K x) I     ⇒ x"
                , "S (K x) y     ⇒ B x y"
                , "S x (K y)     ⇒ C x y"
                ]
            ]
          , [ strong "Reduction"
            , codeLines
                [ "S x y z ⇒ x z (y z)"
                , "K x y   ⇒ x"
                , "I x     ⇒ x"
                , "B x y z ⇒ x (y z)"
                , "C x y z ⇒ x z y"
                ]
            ]
          ]
      ]

  , slideH ["Example: ", tt "\\ x -> \\ y -> 2*x + y"]
      [ strong "Abstraction"
      , codeLines
          [ "  [x] ([y] (+ (* 2 x) y))"
          , "= [x] (S (K (+ (* 2 x))) I)   -- [y]"
          , "= [x] (+ (* 2 x))             -- S (K x) I ⇒ x"
          , "= S (K +) (S (K (* 2)) I)     -- [x]"
          , "= B + (* 2)                   -- S (K x) I, S (K x) y"
          ]
      , strong "Reduction"
      , codeLines
          [ "  B + (* 2) 20 2"
          , "⇒ + (* 2 20) 2                -- B"
          , "⇒ + 40 2                      -- *"
          , "⇒ 42                          -- +"
          ]
      ]

  , slideH ["Example: ", tt "fac"]
      [ codeLines
          [ "fac = \\ n -> if n == 0 then 1 else n * fac (n - 1)" ]
      , H.strong_ [] ["Abstraction (assuming an ", tt "if", " combinator)"]
      , codeLines
          [ "[n] (== n 0)            = S == (K 0)         = C == 0"
          , "[n] (if (== n 0))       = S (K if) (C == 0)  = B if (C == 0)"
          , "[n] (if (== n 0) 1)     = C (B if (C == 0)) 1"
          , "[n] (- n 1)             = C - 1"
          , "[n] (fac (- n 1))       = B fac (C - 1)"
          , "[n] (* n (fac (- n 1))) = S * (B fac (C - 1))"
          ]
      , codeLines
          [ "fac = S (C (B if (C == 0)) 1) (S * (B fac (C - 1)))" ]
      ]

  , slideH ["Reducing ", tt "fac 5"]
      [ codeLines
          [ "  fac 5"
          , "⇒ S (C (B if (C == 0)) 1) (S * (B fac (C - 1))) 5  -- fac"
          , "⇒ C (B if (C == 0)) 1 5 (S * (B fac (C - 1)) 5)    -- S"
          , "⇒ B if (C == 0) 5 1 (S * (B fac (C - 1)) 5)        -- C"
          , "⇒ if (C == 0 5) 1 (S * (B fac (C - 1)) 5)          -- B"
          , "⇒ if (== 5 0) 1 (S * (B fac (C - 1)) 5)            -- C"
          , "⇒ if False 1 (S * (B fac (C - 1)) 5)               -- =="
          , "⇒ S * (B fac (C - 1)) 5                            -- if"
          , "⇒ * 5 (B fac (C - 1) 5)                            -- S"
          , "⇒ * 5 (fac (C - 1 5))                              -- B"
          , "⇒ * 5 (fac (- 5 1))                                -- C"
          ]
      ]

  , bookmark '2' $ titleSlide "Constructors and case" ""

  , slide "Why special combinators?"
      [ H.div_ [styleInline_ "font-size: 0.92em"]
          [ bullets
              [ "MicroHs used to use Scott encoding of data types (pure lambda expressions)."
              , "That makes it very hard to recognize what represents constructors and case expressions."
              , H.span_ []
                  [ "So we introduce special combinators: "
                  , tt "C_k_n", " for constructors and ", tt "D_...", " for "
                  , tt "case", " expressions."
                  ]
              ]
          ]
      , strong "Scott encoding (old)"
      , codeBlock "0.62em"
          [ "False   = \\f t -> f"
          , "True    = \\f t -> t"
          , "Nothing = \\n j -> n"
          , "Just    = \\x n j -> j x"
          ]
      ]

  , slideH ["Constructors: ", tt "C_k_n"]
      [ H.div_ [styleInline_ "font-size: 0.94em"]
          [ bullets
              [ H.span_ []
                  [ tt "C_k_n", " is constructor number ", tt "k"
                  , " (0-based) taking ", tt "n", " fields."
                  ]
              , H.span_ []
                  [ "Applied to ", tt "n", " arguments, "
                  , ttH ["C_k_n x", sub "1", " ... x", sub "n"]
                  , " is a value (WHNF — no reduction)."
                  ]
              ]
          ]
      , strong "Examples"
      , codeBlock "0.60em"
          [ "False   = C_0_0    -- data Bool = False | True"
          , "True    = C_1_0"
          , ""
          , "Nothing = C_0_0    -- data Maybe a = Nothing | Just a"
          , "Just    = C_1_1"
          , ""
          , "[]      = C_0_0    -- data [a] = [] | a : [a]"
          , "(:)     = C_1_2"
          ]
      ]

  , slideH ["Case expressions: ", tt "D_..."]
      [ H.div_ [styleInline_ "font-size: 0.88em"]
          [ bullets
              [ H.span_ []
                  [ ttH ["D_a", sub "0", "_..._a", sub "m-1", " f", sub "0", " ... f", sub "m-1", " e"]
                  , " — ", tt "m", " arms ("
                  , ttH ["a", sub "k"], " = arity of constructor ", tt "k"
                  , "), scrutinee ", tt "e", " last."
                  ]
              , H.span_ []
                  [ "Evaluate ", tt "e", " to "
                  , ttH ["C_k_n x", sub "1", " ... x", sub "n"]
                  , ", then reduce to "
                  , ttH ["f", sub "k", " x", sub "1", " ... x", sub "n"], "."
                  ]
              ]
          ]
      , H.div_ [styleInline_ "font-size: 0.90em"] [strong "Examples"]
      , codeBlock "0.52em"
          [ "-- False = C_0_0, True = C_1_0"
          , "if c then t else e  ≡  D_0_0 e t c"
          , ""
          , "-- maybe :: b -> (a -> b) -> Maybe a -> b"
          , "-- maybe d _ Nothing  = d"
          , "-- maybe _ f (Just x) = f x"
          , "maybe d f m  ≡  D_0_1 d f m      -- i.e. maybe = D_0_1"
          ]
      , H.div_ [styleInline_ "font-size: 0.78em"]
          [ para
              [ "Putting the scrutinee last lets ", tt "\\x -> case x of ..."
              , " eta-reduce (so ", tt "maybe = D_0_1", ")."
              ]
          ]
      ]

  , slide "Sparse case expressions"
      [ bullets
          [ H.span_ []
              [ "For types with many constructors and a default branch, "
              , tt "D_...", " would repeat the default arm for every missing constructor."
              ]
          , H.span_ []
              [ "MicroHs also has a sparse case combinator (", tt "E_..."
              , ") that lists only the matched constructor tags and a default arm."
              ]
          , "We won't describe it further here."
          ]
      ]

  , bookmark '3' $ titleSlide "Compiling with combinators, reality" ""

  , slideH ["Desugaring ", tt "fac :: Int -> Int"]
      [ codeLines
          [ "fac :: Int -> Int"
          , "fac n = if n == 0 then 1 else n * fac (n - 1)"
          ]
      , H.strong_ [] ["Output of ", tt "mhs -ddump-desugar", " (reformatted)"]
      , codeLines
          [ "Fac.fac = \\$q1. D_0_0"
          , "  (Data.Num.* inst$Data.Num.Num@Primitives.Int $q1"
          , "    (Fac.fac"
          , "      (Data.Num.- inst$Data.Num.Num@Primitives.Int $q1 #1)))"
          , "  #1"
          , "  (Data.Eq.== inst$Data.Eq.Eq@Primitives.Int $q1 #0)"
          ]
      ]

  , slideH ["Overloading: ", tt "Data.Num.*", " and ", tt "inst$..."]
      [ H.strong_ []
          [ tt "Data.Num.*", ", ", tt "Data.Num.-", ", ", tt "Data.Eq.=="
          , " — method selectors"
          ]
      , codeLines
          [ "Data.Eq.== = \\d -> d (\\x1 x2 -> x1)          -- 1st of 2"
          , "Data.Num.- = \\d -> d (\\x1 x2 x3 .. x9 -> x2) -- 2nd of 9"
          , "Data.Num.* = \\d -> d (\\x1 x2 x3 .. x9 -> x3) -- 3rd of 9"
          ]
      , H.strong_ []
          [ tt "inst$Class@Type"
          , " — instance dictionaries (Scott-encoded)"
          ]
      , codeLines
          [ "Eq$C = \\x1 x2 f -> f x1 x2                -- tuple builder"
          , "inst$Data.Eq.Eq@Primitives.Int   = Eq$C i== i/="
          , "inst$Data.Num.Num@Primitives.Int = Num$C i+ i- i* ..."
          ]
      ]

  , slideH ["Combinators for ", tt "fac"]
      [ strong "Desugared (without module qualifiers)"
      , codeLines
          [ "fac = \\$q1. D_0_0"
          , "  (* inst$Num@Int $q1 (fac (- inst$Num@Int $q1 #1)))"
          , "  #1"
          , "  (== inst$Eq@Int $q1 #0)"
          ]
      , H.strong_ []
          [ "Combinators (", tt "C' c f g x ⇒ c (f x) g", ")" ]
      , codeLines
          [ "fac = S"
          , "  (C' D_0_0 (S (* inst$Num@Int)"
          , "               (B fac (C (- inst$Num@Int) #1))) #1)"
          , "  (C (== inst$Eq@Int) #0)"
          ]
      ]

  , slideH ["Combinators for ", tt "fac", " after use"]
      [ H.strong_ []
          [ tt "cprint fac", " (", tt ":34143269", " / ", tt "_34143269"
          , " = recursive knot)"
          ]
      , codeLines
          [ ":34143269 ((S (((C' D_0_0) ((S i*)"
          , "  ((B _34143269) (isub #1)))) #1)) (i== #0))"
          ]
      , strong "Without redundant parentheses"
      , codeLines
          [ "fac = S (C' D_0_0 (S i* (B fac (isub #1))) #1) (i== #0)" ]
      , bullets
          [ H.span_ []
              [ "All dictionary lookups reduced in place ("
              , tt "i*", ", ", tt "i-", ", ", tt "i==", ")."
              ]
          , H.span_ []
              [ "GC reductions simplified "
              , tt "C i-", " ⇒ ", tt "isub"
              , " and ", tt "C i==", " ⇒ ", tt "i==", "."
              ]
          ]
      ]

  , bookmark '4' $ titleSlide "Graph reduction" ""

  , slideH ["Application graph: ", tt "B + (* 2) 20 2"]
      [ graph exprGraph
      , para
          [ "Each ", tt "@", " node is a binary application:"
          , " function on the left, argument on the right."
          ]
      ]

  , slideH ["Reducing ", tt "B + (* 2) 20 2"]
      [ row [graph exprStep0, stepArrow "B", graph exprStep1]
      , row [stepArrow "*", graph exprStep2, stepArrow "+", graph exprStep3]
      ]

  , slideH ["Sharing: ", tt "f = \\ x -> x * x", " (", tt "S * I", ")"]
      [ row [graph sqStep0, stepArrow "S", graph sqStep1]
      , row [ stepArrow "+", graph sqStep2
            , stepArrow "I", graph sqStep3
            , stepArrow "*", graph sqStep4
            ]
      ]

  , slideH ["Cyclic graph: ", tt "fac"]
      [ graph facGraph ]

  , slideH ["Graph reduction of ", tt "fac #5"]
      [ H.div_ [styleInline_ "font-size: 0.39em"]
          [ row [graph fac5Step0, stepArrowBig "S", graph fac5Step1]
          , row [ stepArrowBig "C'", graph fac5Step2
                , stepArrowBig "i==", graph fac5Step3
                ]
          , row [ stepArrowBig "D_0_0", graph fac5Step4
                , stepArrowBig "S", graph fac5Step5
                , stepArrowBig "B", graph fac5Step6
                , stepArrowBig "isub", graph fac5Step7
                ]
          ]
      ]

  , bookmark '5' $ titleSlide "Graph reduction, reality" ""

  , slideH ["Graph transformations: ", tt "SKIBC"]
      [ H.div_ [styleInline_ "font-size: 0.66em"]
          [ ruleRow [ rulePair sBefore sAfter
                    , rulePair kBefore kAfter
                    , rulePair iBefore iAfter
                    ]
          , ruleRow [ rulePair bBefore bAfter
                    , rulePair cBefore cAfter
                    ]
          ]
      , para
          [ "Red = updated in place, blue = newly allocated, "
          , tt ".", " = indirection node."
          ]
      ]

  , slideH ["Pointer stack: unwinding ", tt "fac #5"]
      [ H.div_ [styleInline_ "font-size: 0.74em"]
          [ graphWithStack ["s0", "s1", "s2"] fac5Stack ]
      , H.div_ [styleInline_ "font-size: 0.88em"]
          [ para
              [ "Unwinding the left spine pushes each ", tt "@"
              , " node onto the pointer stack until a combinator ("
              , tt "S", ") is reached."
              ]
          ]
      ]

  , slide "Evaluation algorithm"
      [ codeBlock "0.60em"
          [ "eval(n):"
          , "  loop:"
          , "    while n is (@ f a):          -- push left spine"
          , "      push n"
          , "      n = f"
          , "    if n is a combinator with enough args on stack:"
          , "      rewrite root @ in place    -- graph transformation"
          , "      pop used stack entries"
          , "      n = root"
          , "    else:"
          , "      return n                   -- no rewrite applies (WHNF)"
          ]
      , H.div_ [styleInline_ "font-size: 0.88em"]
          [ bullets
              [ H.span_ []
                  [ "Follow indirections (", tt "."
                  , ") while unwinding the left spine."
                  ]
              , H.span_ []
                  [ "Strict primitives (e.g., ", tt "i+", ", ", tt "i=="
                  , ") call ", tt "eval", " on their arguments first."
                  ]
              ]
          ]
      ]

  , bookmark '6' $ titleSlide "Detour, partial evaluation" ""

  , slideH ["Overloaded ", tt "nfibO"]
      [ codeBlock "0.68em"
          [ "nfibO :: (Num a, Ord a) => a -> a"
          , "nfibO n = if n < 2 then 1 else nfibO (n - 1) + nfibO (n - 2) + 1"
          ]
      , strong "Desugared"
      , codeBlock "0.52em"
          [ "nfibO = \\d. Y (\\nfibO' n."
          , "  D_0_0"
          , "    (+ (fst d)"
          , "      (+ (fst d)"
          , "        (nfibO' (- (fst d) n (fromInteger (fst d) (_intToInteger #1))))"
          , "        (nfibO' (- (fst d) n (fromInteger (fst d) (_intToInteger #2)))))"
          , "      (fromInteger (fst d) (_intToInteger #1)))"
          , "    (fromInteger (fst d) (_intToInteger #1))"
          , "    (< (snd d) n (fromInteger (fst d) (_intToInteger #2))))"
          ]
      , H.div_ [styleInline_ "font-size: 0.85em"]
          [ para
              [ tt "d", " is the ", tt "(Num a, Ord a)", " dictionary pair; "
              , tt "Y", " sits inside ", tt "\\d.", ", so ", tt "nfibO'"
              , " recurses on ", tt "n", " alone."
              ]
          ]
      ]

  , slideH ["Desugared ", tt "nfibO (10 :: Int)"]
      [ codeBlock "0.68em"
          [ "nfibO (C_0_2 inst$Num@Int inst$Ord@Int) #10" ]
      , H.strong_ []
          [ "Applying ", tt "nfibO", " to ", tt "d", " creates a single cyclic ", tt "nfibO'" ]
      , codeBlock "0.50em"
          [ "let d      = C_0_2 inst$Num@Int inst$Ord@Int"
          , "    nfibO' = \\n. D_0_0"
          , "      (+ (fst d)"
          , "        (+ (fst d)"
          , "          (nfibO' (- (fst d) n (fromInteger (fst d) (_intToInteger #1))))"
          , "          (nfibO' (- (fst d) n (fromInteger (fst d) (_intToInteger #2)))))"
          , "        (fromInteger (fst d) (_intToInteger #1)))"
          , "      (fromInteger (fst d) (_intToInteger #1))"
          , "      (< (snd d) n (fromInteger (fst d) (_intToInteger #2)))"
          , "in  nfibO' #10"
          ]
      , H.div_ [styleInline_ "font-size: 0.85em"]
          [ para
              [ "Every dictionary lookup and ", tt "fromInteger"
              , " inside ", tt "nfibO'", " is independent of ", tt "n"
              , " and reduces in place on first use."
              ]
          ]
      ]

  , slideH ["Combinators for ", tt "nfibI"]
      [ codeBlock "0.68em"
          [ "nfibI :: Int -> Int"
          , "nfibI = nfibO"
          ]
      , strong "Compiled combinators"
      , codeBlock "0.50em"
          [ "nfibI = nfibO (C_0_2 inst$Num@Int inst$Ord@Int)"
          , "nfibO = B Y"
          , "  (S' (C' S)"
          , "    (S' (C' (C' D_0_0))"
          , "      (S (S' C' (B C' (B + (D_2 K)))"
          , "           (S (S' S' (B S' (B + (D_2 K)))"
          , "                (B (C B) (S' C (B - (D_2 K)) (C' fromInteger (D_2 K) (_intToInteger #1)))))"
          , "              (B (C B) (S' C (B - (D_2 K)) (C' fromInteger (D_2 K) (_intToInteger #2))))))"
          , "         (C' fromInteger (D_2 K) (_intToInteger #1)))"
          , "      (C' fromInteger (D_2 K) (_intToInteger #1)))"
          , "    (S' C (B < (D_2 A)) (C' fromInteger (D_2 K) (_intToInteger #2))))"
          ]
      ]

  , slideH ["Combinators for ", tt "nfibI", " after first use"]
      [ H.strong_ []
          [ tt "cprint nfibI", " after evaluating ", tt "nfibI 10" ]
      , codeBlock "0.60em"
          [ ":36281924 ((S (((C' D_0_0) (((C' i+) (((S' i+) ((B _36281924) (isub #1)))"
          , "  ((B _36281924) (isub #2)))) #1)) #1)) (i> #2))"
          ]
      , strong "Without redundant parentheses"
      , codeBlock "0.60em"
          [ "nfibI = S (C' D_0_0 (C' i+ (S' i+ (B nfibI (isub #1))"
          , "                                  (B nfibI (isub #2))) #1) #1) (i> #2)"
          ]
      , H.div_ [styleInline_ "font-size: 0.85em"]
          [ bullets
              [ H.span_ []
                  [ "All dictionary lookups and ", tt "fromInteger"
                  , " calls reduced in place (", tt "i+", ", ", tt "isub", ", "
                  , tt "i>", ", ", tt "#1", ", ", tt "#2", "; "
                  , tt "C i<", " ⇒ ", tt "i>", ")."
                  ]
              , H.span_ []
                  [ "Identical node-for-node to a monomorphic ", tt "nfib :: Int -> Int", "!" ]
              , "Graph reduction gives partial evaluation / specialization for free."
              ]
          ]
      ]

  , bookmark '7' $ titleSlide "Just in time compilation" ""

  , slide "The basic idea"
      [ bullets
          [ H.span_ []
              [ "Interpret code as usual, but keep track of which functions are "
              , strong "\"hot\"", " (used a lot)."
              ]
          , "When a function is hot, generate machine code for it and change the interpreted call to jump to the machine code."
          ]
      , flow
          [ [strong "Interpret"]
          , [strong "Profile",   small "find hot functions"]
          , [strong "Compile",   small "emit machine code"]
          , [strong "Patch",     small "call machine code"]
          ]
      ]

  , slide "Where are the functions?"
      [ bullets
          [ H.span_ []
              [ strong "Traditional languages: "
              , "easy — the functions are the function definitions."
              ]
          , H.span_ []
              [ strong "With combinators: "
              , "there are no named functions at runtime, just graphs of "
              , tt "@", " nodes and primitive combinators."
              ]
          , H.span_ []
              [ "Some graphs come from source definitions, "
              , strong "but many don't", ":"
              , " e.g., the hot function in ", tt "nfibO (10 :: Int)"
              , " was created dynamically by partial evaluation."
              ]
          ]
      , codeBlock "0.58em"
          [ "nfibO' = S (C' D_0_0 (C' i+ (S' i+ (B nfibO' (isub #1))"
          , "                                   (B nfibO' (isub #2))) #1) #1) (i> #2)"
          ]
      ]

  , slide "Finding hot functions" hotIdea

  , slide "Finding hot functions"
      ( hotIdea ++
        [ H.div_ [styleInline_ "margin-top: 0.8em"] [strong "Actual implementation"]
        , bullets
            [ "Put the counters in a small table and hash the node address to access it."
            , "Only sample every 1000 reductions (reusing the time-slice counter)."
            ]
        ]
      )

  , slide "Extracting the combinator graph"
      [ para
          [ "When a node gets hot, do a breadth-first search of the graph starting at the hot node." ]
      , strong "Stop when:"
      , bullets
          [ H.span_ [] [strong "Data: ", "found a value or data constructor with its fields."]
          , H.span_ [] [strong "A loop: ", "found a cycle."]
          , H.span_ [] [strong "A redex: ", "found a saturated application."]
          , H.span_ [] [strong "Size limit: ", "too many ", tt "@", " nodes extracted."]
          ]
      ]

  , slide "Decompiling combinators"
      [ para
          [ "After extraction, decompile the combinators simply by replacing"
          , " each combinator with its lambda expression and beta-reducing"
          , " (turning ", tt "D_...", " back into ", tt "case", ")."
          ]
      , H.strong_ [] ["Extracted ", tt "fac"]
      , codeBlock "0.62em"
          [ "self = S (C' D_0_0 (S i* (B self (isub #1))) #1) (i== #0)" ]
      , H.strong_ [] ["Decompiled ", tt "fac"]
      , codeBlock "0.64em"
          [ "self = \\ x1 ->"
          , "  case i== x1 #0 of"
          , "    C_0_0 -> i* x1 (self (i- x1 #1))"
          , "    C_1_0 -> #1"
          ]
      ]

  , slideH ["Decompiling ", tt "nfib", ": the wrong hot node"]
      [ H.div_ [styleInline_ "font-size: 0.86em"]
          [ para
              [ "Every ", tt "@"
              , " node on a cycle gets unwound just as often — sampling can pick an inner node:"
              ]
          ]
      , codeBlock "0.52em"
          [ "nfib = (S (C' D_0_0 (C' i+ (S' i+ (B nfib (isub #1))"
          , "                                    (B nfib (isub #2))) #1) #1)) (i> #2)"
          , "       └────────────────────── hot node ───────────────────────┘"
          ]
      , H.div_ [styleInline_ "font-size: 0.90em"] [strong "Decompiled from that hot node"]
      , codeBlock "0.52em"
          [ "self = \\ x1 x2 ->"
          , "  case x1 x2 of"
          , "    C_0_0 -> i+ (i+ (self (\\ x3 -> i< x3 #2) (i- x2 #1))"
          , "                    (self (\\ x4 -> i< x4 #2) (i- x2 #2))) #1"
          , "    C_1_0 -> #1"
          ]
      , H.div_ [styleInline_ "font-size: 0.84em"]
          [ para
              [ "Still valid, but a strange 2-argument higher-order function that passes "
              , tt "\\ x -> i< x #2", " to itself on every call!"
              ]
          ]
      ]

  , slide "Finding the right root"
      [ para
          [ "Every node on a recursive cycle is a rotation of the same function."
          , " Extract and decompile the nodes on the cycle, and pick the simplest result."
          ]
      , columns
          [ [ strong "Cost metric (lower wins)"
            , H.div_ [styleInline_ "font-size: 0.88em"]
                [ numbered
                    [ "Fewest external cycle references"
                    , "Fewest extra lambdas & helper defs"
                    , "Fewest parameters"
                    , "Smallest expression size"
                    ]
                ]
            ]
          , [ H.strong_ [] ["Best root for ", tt "nfib"]
            , codeBlock "0.52em"
                [ "self = \\ x1 ->"
                , "  case i< x1 #2 of"
                , "    C_0_0 ->"
                , "      i+ (i+ (self (i- x1 #1))"
                , "             (self (i- x1 #2))) #1"
                , "    C_1_0 -> #1"
                ]
            , H.div_ [styleInline_ "font-size: 0.82em"]
                [ para ["0 extra lambdas, 1 param (vs. 2 and 2)."] ]
            ]
          ]
      ]

  , slide "Case-of-case conversion"
      [ codeBlock "0.64em"
          [ "f x = if 0 < x && x < 10 then 1 else 2" ]
      , columns
          [ [ strong "Decompiled"
            , codeBlock "0.52em"
                [ "\\ x1 ->"
                , "  case (case i< #0 x1 of"
                , "          C_0_0 -> C_0_0"
                , "          C_1_0 -> i< x1 #10) of"
                , "    C_0_0 -> #2"
                , "    C_1_0 -> #1"
                ]
            ]
          , [ strong "After case-of-case"
            , codeBlock "0.52em"
                [ "\\ x1 ->"
                , "  case i< #0 x1 of"
                , "    C_0_0 -> #2"
                , "    C_1_0 -> case i< x1 #10 of"
                , "               C_0_0 -> #2"
                , "               C_1_0 -> #1"
                ]
            ]
          ]
      , H.div_ [styleInline_ "font-size: 0.88em"]
          [ para
              [ "Push the outer ", tt "case", " into each arm of the inner ", tt "case"
              , " and simplify known constructors (", tt "case C_0_0 of ... ⇒ #2"
              , ") — eliminating intermediate ", tt "Bool", " values so comparisons compile to direct branches."
              ]
          ]
      ]

  , slide "Lambda lifting"
      [ codeBlock "0.64em"
          [ "mkPair k = (\\ x -> x + k, \\ x -> x * k)" ]
      , columns
          [ [ strong "Decompiled"
            , codeBlock "0.56em"
                [ "\\ x1 ->"
                , "  C_0_2 (\\ x2 -> i+ x2 x1)"
                , "        (\\ x3 -> i* x3 x1)"
                ]
            ]
          , [ strong "After lambda lifting"
            , codeBlock "0.56em"
                [ "lift_0 = \\ x1 x2 -> i+ x2 x1"
                , "lift_1 = \\ x1 x3 -> i* x3 x1"
                , ""
                , "\\ x1 ->"
                , "  C_0_2 (lift_0 x1) (lift_1 x1)"
                ]
            ]
          ]
      , H.div_ [styleInline_ "font-size: 0.88em"]
          [ para
              [ "Lift nested lambdas (and ", tt "let rec"
              , ") to top-level functions by passing free variables ("
              , tt "x1", ") as extra parameters; each lifted function is compiled independently"
              , " and referenced as a partial application."
              ]
          ]
      ]

  , slide "Abstract machine code"
      [ columns
          [ [ para ["Generate abstract machine code, similar to the G-machine."]
            , codeBlock "0.54em"
                [ "f :: Int -> Int"
                , "f x = if x < 0 then 0 else x + 1"
                ]
            , codeBlock "0.54em"
                [ "\\ x1 ->"
                , "  case i< x1 #0 of"
                , "    C_0_0 -> i+ x1 #1"
                , "    C_1_0 -> #0"
                ]
            , H.div_ [styleInline_ "font-size: 0.80em"]
                [ bullets
                    [ "Checks arity first (WHNF on underflow)."
                    , H.span_ [] ["Unboxes ", tt "x1", " directly into ", tt "x0", "."]
                    , H.span_ [] ["Overwrites root redex with ", tt "D_INT", ", pops 2."]
                    ]
                ]
            ]
          , [ strong "Generated instructions"
            , codeBlock "0.52em"
                [ "  CHECK_ARITY 1 L0"
                , "  PUSH_SELF_ENTRY"
                , "  EVAL_UNBOX_ARG x1"
                , "  CMP_IMM 0"
                , "  BRANCH_lt L1"
                , "  INT_+_IMM 1            -- False"
                , "  RETURN_DINT (pop=2)"
                , "  TAIL_JUMP L_evala_ret"
                , "L1:                      -- True"
                , "  INT_IMM x0 <- 0"
                , "  RETURN_DINT (pop=2)"
                , "  TAIL_JUMP L_evala_ret"
                , "L0:                      -- underflow"
                , "  UNDERFLOW_RET"
                , "  TAIL_JUMP L_evala_ret"
                ]
            ]
          ]
      ]

  , slideH ["ARM64 machine code (", tt "160 bytes", ")"]
      [ columns
          [ [ H.pre_ [styleInline_ "font-size: 0.34em; padding: 0.35em 0.65em; margin: 0.15em 0; line-height: 1.13"]
                [ H.code_ [] [text (MS.intercalate "\n"
                    [ "; CHECK_STACK 1 L2"
                    , "  0000: d1002288  sub x8, x20, #8"
                    , "  0004: eb15011f  cmp x8, x21"
                    , "  0008: 540004a3  b.lo L2"
                    , "; CHECK_ARITY 1 L0"
                    , "  000c: cb140268  sub x8, x19, x20"
                    , "  0010: f100211f  cmp x8, #8"
                    , "  0014: 5400040b  b.lt L0"
                    , "; PUSH_SELF_ENTRY"
                    , "  0018: f81f8e80  str x0, [x20, #-8]!"
                    , "; EVAL_UNBOX_ARG x1"
                    , "  001c: f9400680  ldr x0, [x20, #8]"
                    , "  0020: f9400400  ldr x0, [x0, #8]"
                    , "  0024: 37080080  tbnz w0, #1, L3"
                    , "  0028: f9400009  ldr x9, [x0]"
                    , "  002c: eb1b013f  cmp x9, x27"
                    , "  0030: 540000c0  b.eq L4"
                    , "L3:"
                    , "  0034: 97fe99a3  bl L_jit_evala"
                    , "  0038: f84207e9  ldr x9, [sp], #32"
                    , "  003c: f9001349  str x9, [x26, #32]"
                    , "  0040: f9400689  ldr x9, [x20, #8]"
                    , "  0044: f9000520  str x0, [x9, #8]"
                    , "L4:"
                    , "  0048: f9400400  ldr x0, [x0, #8]"
                    , "; CMP_IMM 0 / BRANCH_lt L1"
                    , "  004c: f100001f  cmp x0, #0"
                    , "  0050: 5400012b  b.lt L1"
                    ])] ]
            ]
          , [ H.pre_ [styleInline_ "font-size: 0.34em; padding: 0.35em 0.65em; margin: 0.15em 0; line-height: 1.13"]
                [ H.code_ [] [text (MS.intercalate "\n"
                    [ "; ARM False: INT_+_IMM 1"
                    , "  0054: 91000400  add x0, x0, #1"
                    , "; RETURN_DINT (pop=2)"
                    , "  0058: f9400689  ldr x9, [x20, #8]"
                    , "  005c: 91004294  add x20, x20, #16"
                    , "  0060: f900013b  str x27, [x9]"
                    , "  0064: f9000520  str x0, [x9, #8]"
                    , "  0068: aa0903e0  mov x0, x9"
                    , "; TAIL_JUMP L_evala_ret"
                    , "  006c: a8c17bf3  ldp x19, x30, [sp], #16"
                    , "  0070: d65f03c0  ret"
                    , "L1: ; ARM True: INT_IMM x0 <- 0"
                    , "  0074: d2800000  movz x0, #0x0"
                    , "; RETURN_DINT (pop=2)"
                    , "  0078: f9400689  ldr x9, [x20, #8]"
                    , "  007c: 91004294  add x20, x20, #16"
                    , "  0080: f900013b  str x27, [x9]"
                    , "  0084: f9000520  str x0, [x9, #8]"
                    , "  0088: aa0903e0  mov x0, x9"
                    , "; TAIL_JUMP L_evala_ret"
                    , "  008c: a8c17bf3  ldp x19, x30, [sp], #16"
                    , "  0090: d65f03c0  ret"
                    , "L0: ; UNDERFLOW_RET"
                    , "  0094: a8c17bf3  ldp x19, x30, [sp], #16"
                    , "  0098: d65f03c0  ret"
                    , "L2: ; STACK_OVERFLOW"
                    , "  009c: 17fe99d4  b L_evala_stackerr"
                    ])] ]
            ]
          ]
      , H.div_ [styleInline_ "font-size: 0.74em"]
          [ para
              [ tt "x20", " = pointer stack, ", tt "x19", " = frame base, "
              , tt "x21", " = stack limit, ", tt "x26", " = ", tt "eng", ", "
              , tt "x27", " = ", tt "D_INT", " tag, ", tt "x0", " = node / unboxed ", tt "Int", "."
              ]
          ]
      ]

  , bookmark '8' $ titleSlide "Register use" ""

  , slide "Hot evaluator state in registers"
      [ H.div_ [styleInline_ "font-size: 0.78em"]
          [ table ["Hot state", "ARM64", "x86-64"]
              [ [ "Current node (arg & result)"
                , tt "x0", tt "rax" ]
              , [ "Eval stack (sp / limit)"
                , H.span_ [] [tt "x20", " / ", tt "x21"]
                , H.span_ [] [tt "rbx", " / ", tt "r13"] ]
              , [ "Frame base"
                , tt "x19", tt "r12" ]
              , [ "Bump allocator (ptr / end)"
                , H.span_ [] [tt "x23", " / ", tt "x24"]
                , H.span_ [] [tt "r14", " / ", tt "r15"] ]
              , [ "Engine pointer"
                , tt "x26", tt "rbp" ]
              , [ "Time-slice counter"
                , tt "w22", tt "[rbp+...]" ]
              , [ "Jump table & tags"
                , H.span_ [] [tt "x25", ", ", tt "x27", ", ", tt "x28"]
                , "RIP-rel / imm" ]
              ]
          ]
      , H.div_ [styleInline_ "font-size: 0.76em; margin-top: 0.3em"]
          [ para
              [ "All pinned registers are C callee-saved (10 on ARM64, 6 on x86-64); "
              , tt "x27", " = ", tt "D_INT", ", ", tt "x28", " = ", tt "D_IND", "."
              ]
          ]
      ]

  , slide "A custom calling convention in assembly"
      [ H.div_ [styleInline_ "font-size: 0.84em"]
          [ bullets
              [ H.span_ []
                  [ strong "C ABI limitation: "
                  , "C cannot keep 6–10 mutable globals in registers across calls (recursive "
                  , tt "eval", " or JIT calls)."
                  ]
              , H.span_ []
                  [ strong "Custom ABI: "
                  , "the only way to keep them live across calls is our own calling convention, "
                  , strong "coded in assembly", "."
                  ]
              , H.span_ []
                  [ strong "Shared by interpreter & JIT: "
                  , tt "L_evala", " and JIT code share the same pinned registers and mutate them in place."
                  ]
              , H.span_ []
                  [ strong "C boundary: "
                  , tt "evali", " loads registers on entry; rare C/GC calls flush & reload only mutable fields ("
                  , tt "EV_SAVE", " / ", tt "EV_LOAD", ")."
                  ]
              ]
          ]
      , H.div_ [styleInline_ "font-size: 0.90em"]
          [ flow
              [ [strong "C caller", small "evali"]
              , [strong "Load regs", small "C → asm ABI"]
              , [strong "L_evala ⇄ JIT", small "regs live across calls"]
              , [strong "EV_SAVE / LOAD", small "rare C / GC calls"]
              ]
          ]
      ]

  , bookmark '9' $ titleSlide "Memory allocation" ""

  , slide "Free bitmap & single-cell allocation"
      [ heapSingleSVG
      , H.div_ [styleInline_ "font-size: 0.80em; margin-top: 0.35em"]
          [ bullets
              [ H.span_ []
                  [ strong "Separate bitmap (", tt "free_map", "): "
                  , "1 bit per 2-word heap cell (", tt "1", " = free, ", tt "0"
                  , " = used) — no mark bit needed inside cells."
                  ]
              , H.span_ []
                  [ strong "GC marking: "
                  , "set every bit to ", tt "1", " (", tt "memset"
                  , "), then walk from the roots clearing reachable bits to "
                  , tt "0", ". No sweep phase needed!"
                  ]
              , H.span_ []
                  [ strong "Allocating one cell: "
                  , "scan ", tt "free_map", " for a non-zero 64-bit word "
                  , tt "w", "; find the first set bit (", tt "k = ctz(w)"
                  , ") and clear it (", tt "w & (w - 1)", ")."
                  ]
              ]
          ]
      ]

  , slide "Free runs & bump-pointer allocation"
      [ heapBumpSVG
      , H.div_ [styleInline_ "margin-top: 0.2em"]
          [ columns
              [ [ H.div_ [styleInline_ "font-size: 0.82em"] [strong "Finding a run of free cells"]
                , codeBlock "0.48em"
                    [ "k   = ctz(w);           // first 1 bit"
                    , "run = ctz(~(w >> k));   // 1-run len"
                    , "w  &= ~(((1ULL<<run)-1)<<k);"
                    ]
                , H.div_ [styleInline_ "font-size: 0.74em"]
                    [ para
                        [ "If the run reaches bit 63, keep claiming consecutive all-"
                        , tt "1", " words (and leading ", tt "1"
                        , "s of the next word) and clear their bits eagerly."
                        ]
                    ]
                ]
              , [ H.div_ [styleInline_ "font-size: 0.82em"] [strong "Bump-pointer allocation"]
                , codeBlock "0.48em"
                    [ "if (bump_ptr == bump_end)"
                    , "  bump_refill();        // cold path"
                    , "n = bump_ptr++;         // 2 insns!"
                    ]
                , H.div_ [styleInline_ "font-size: 0.74em"]
                    [ para
                        [ tt "bump_ptr", " / ", tt "bump_end"
                        , " live in pinned registers ("
                        , tt "x23", "/", tt "x24"
                        , "), avoiding per-cell bitmap traffic. The JIT batches "
                        , tt "n", " cells into a single range check."
                        ]
                    ]
                ]
              ]
          ]
      , H.div_ [styleInline_ "font-size: 0.74em; margin-top: 0.15em"]
          [ para
              [ strong "In practice: "
              , "median free run is 10–15 cells, average 40–50 — so "
              , tt "bump_refill()", " is cold."
              ]
          ]
      ]

  , bookmark 'a' $ titleSlide "Preemption" ""

  , slide "Preemption: just throw away the stack"
      [ H.div_ [styleInline_ "font-size: 0.84em"]
          [ bullets
              [ H.span_ []
                  [ strong "No per-thread stacks: "
                  , "a MicroHs green thread is just a root node ("
                  , tt "mt_root", ") in the heap."
                  ]
              , H.span_ []
                  [ strong "When to switch: "
                  , tt "glob_slice", " counts down on reductions, or the thread blocks on "
                  , tt "takeMVar", ", ", tt "threadDelay", ", or I/O."
                  ]
              , H.span_ []
                  [ strong "Discard the stack: "
                  , tt "resched()", " simply throws away both the C stack and the pointer stack via "
                  , tt "longjmp", " back to the scheduler."
                  ]
              , H.span_ []
                  [ strong "Recreate on resume: "
                  , "every combinator step updates its redex in place, so all progress lives in the heap — re-evaluating "
                  , tt "mt_root", " naturally rebuilds the stack."
                  ]
              ]
          ]
      , H.div_ [styleInline_ "font-size: 0.88em"]
          [ flow
              [ [strong "Run thread", small "eval mt_root"]
              , [strong "Slice / block", small "resched()"]
              , [strong "Throw away stacks", small "longjmp"]
              , [strong "Resume later", small "re-eval mt_root"]
              ]
          ]
      ]

  , slide "How it goes wrong with JIT code"
      [ codeBlock "0.64em"
          [ "f x = case g x of { ... }" ]
      , H.div_ [styleInline_ "margin-top: 0.25em"]
          [ columns
              [ [ H.div_ [styleInline_ "font-size: 0.86em"] [strong "Combinator interpreter"]
                , H.div_ [styleInline_ "font-size: 0.78em"]
                    [ bullets
                        [ H.span_ []
                            [ tt "f x", " overwrites the heap redex with "
                            , tt "D_... ... (g x)", " ", em "before", " evaluating "
                            , tt "g x", "."
                            ]
                        , H.span_ []
                            [ tt "g x", " lives in the heap, so every reduction inside "
                            , tt "g", " is saved there."
                            ]
                        , "Throwing away the stack is completely safe."
                        ]
                    ]
                ]
              , [ H.div_ [styleInline_ "font-size: 0.86em"] [strong "JIT-compiled ", tt "f"]
                , H.div_ [styleInline_ "font-size: 0.78em"]
                    [ bullets
                        [ H.span_ []
                            [ "To avoid allocation, ", tt "f", " evaluates "
                            , tt "g x", " ", strong "only on the stack", " — nothing in the heap."
                            ]
                        , H.span_ []
                            [ "The heap redex is still untouched ("
                            , tt "f x", ")."
                            ]
                        , H.span_ []
                            [ "Rescheduling inside ", tt "g"
                            , " discards the stack and ", strong "loses all of ", tt "g", strong "'s work", "!"
                            ]
                        ]
                    ]
                ]
              ]
          ]
      , H.div_ [styleInline_ "font-size: 0.78em; margin-top: 0.2em"]
          [ para
              [ "Resuming re-runs ", tt "f x", " from scratch — risking "
              , strong "livelock", " (if ", tt "g", " exceeds one slice) or "
              , strong "duplicate side effects", ". (Same for tail-recursive self-loops.)"
              ]
          ]
      ]

  , slide "Solution: on-demand checkpointing"
      [ H.div_ [styleInline_ "font-size: 0.83em"]
          [ bullets
              [ H.span_ []
                  [ strong "Cheap fast path: "
                  , "each JIT → ", tt "L_evala"
                  , " call links a 48-byte ", tt "jit_frame", " on the C stack onto "
                  , tt "eng->jit_frame_top", " and unlinks it on return; self-loops check "
                  , tt "glob_slice", "."
                  ]
              , H.span_ []
                  [ strong "Only on ", tt "resched()", ": "
                  , "before ", tt "longjmp"
                  , ", walk active JIT frames innermost-to-outermost and materialize each one into its heap redex:"
                  ]
              , H.span_ []
                  [ strong "Self-loop yield: "
                  , "overwrite the redex with "
                  , ttH ["self a", sub "0", " ... a", sub "n-1"], "."
                  ]
              , H.span_ []
                  [ strong "Suspended call (e.g., ", tt "g x", "): "
                  , "capture ", tt "g x", ", live stack slots & saved unboxed values in a continuation ("
                  , tt "L_jit_resume", ") at the redex; resuming jumps straight back to "
                  , tt "resume_pc", "."
                  ]
              ]
          ]
      , H.div_ [styleInline_ "font-size: 0.86em"]
          [ flow
              [ [strong "JIT → eval", small "link jit_frame"]
              , [strong "Normal return", small "unlink (zero alloc)"]
              , [strong "resched() only", small "checkpoint to heap"]
              , [strong "Resume", small "L_jit_resume → pc"]
              ]
          ]
      ]

  , bookmark 'b' $ titleSlide "Results" ""

  , benchResultsSlide False

  , benchResultsSlide True

  , slide "Results: highlights & bottlenecks"
      [ H.div_ [styleInline_ "display: flex; gap: 1.4em; align-items: flex-start"]
          [ H.div_ [styleInline_ "flex: 0.96; min-width: 0"]
              [ H.div_ [styleInline_ "font-size: 0.80em; margin-bottom: 0.15em"]
                  [strong "Top JIT speedups (vs. interpreter)"]
              , benchBarSVG
              ]
          , H.div_ [styleInline_ "flex: 1.04; min-width: 0"]
              [ H.div_ [styleInline_ "font-size: 0.80em"] [strong "Observations"]
              , H.div_ [styleInline_ "font-size: 0.68em; line-height: 1.32"]
                  [ H.ul_ [styleInline_ "padding-left: 1.15em; margin: 0.35em 0"]
                      [ H.li_ [styleInline_ "margin: 0.28em 0"]
                          [ strong "Symbolic & list code: "
                          , "5–17× faster; ", strong "1.0–3×", " of GHC ("
                          , tt "ansi", ", ", tt "linear", ", ", tt "life", ", ", tt "infer"
                          , "), beating GHC on ", tt "wheel-sieve2", " (0.4×) & ", tt "eff/CSD", " (0.6×)."
                          ]
                      , H.li_ [styleInline_ "margin: 0.28em 0"]
                          [ strong "Low JIT overhead: "
                          , "full ", tt "mhs", " self-compile compiles "
                          , strong "19,873 fns", " in ", strong "0.30s (9.3%)"
                          , " (", strong "2.4×", " of GHC); ", tt "nfib 38"
                          , ": ", strong "351 Mnfib/s", "."
                          ]
                      , H.li_ [styleInline_ "margin: 0.28em 0"]
                          [ strong "GHC stays ahead on: "
                          , "boxed float/array loops ("
                          , tt "pic", ", ", tt "simple", ": "
                          , H.span_ [styleInline_ "white-space: nowrap"] ["11.6–14.8×"]
                          , ") & big-integer math (", tt "imath", " vs. GMP: 3–7×; "
                          , strong "61/63", " programs < 10× GHC)."
                          ]
                      , H.li_ [styleInline_ "margin: 0.28em 0"]
                          [ strong "Exact semantics: "
                          , strong "0 mismatches", " across all 65 "
                          , tt "nofib", " programs."
                          ]
                      ]
                  ]
              ]
          ]
      ]

  , bookmark 'c' $ titleSlide "Conclusions" ""

  , slide "Conclusions"
      [ H.div_ [styleInline_ "font-size: 0.82em"]
          [ bullets
              [ H.span_ []
                  [ strong "Combinators + JIT fit naturally: "
                  , "graph reduction specializes overloaded code in place for free; the JIT compiles the specialized graphs at runtime."
                  ]
              , H.span_ []
                  [ strong "Seamless runtime integration: "
                  , "compiled and interpreted code share the exact same heap, tags, GC, serialization, and green threads."
                  ]
              , H.span_ []
                  [ strong "Low-level machinery pays off everywhere: "
                  , "a custom assembly ABI keeps hot state in registers across calls, and bitmap free runs enable 2-instruction bump allocation."
                  ]
              , H.span_ []
                  [ strong "Stackless preemption still works: "
                  , "on-demand checkpointing preserves exact concurrency semantics without slowing down the fast path."
                  ]
              , H.span_ []
                  [ strong "Still small: "
                  , "~7,500 lines of C for extraction, decompilation, optimization, and ARM64 + x86-64 backends (plus ~2,200 lines of asm/arch)."
                  ]
              ]
          ]
      ]

  , titleSlideWith
      []
      "Thank you"
      "Questions?"
      [ H.div_ [styleInline_ "margin-top: 1.2em; font-size: 0.9em"]
          [ link "https://github.com/augustss/MicroHs" "github.com/augustss/MicroHs" ]
      ]

  , bookmark 'z' $
    slide "About these slides"
      [ H.div_ [styleInline_ "font-size: 0.82em"]
          [ bullets
              [ H.span_ []
                  [ "Written in Haskell with the "
                  , link "https://github.com/augustss/miso-slides" "miso-slides"
                  , " package on top of "
                  , link "https://haskell-miso.org" "miso", "."
                  ]
              , H.span_ []
                  [ "Built and served with the "
                  , link "https://haskell-miso.org/docs/cli/" "miso CLI"
                  , " (", tt "miso dev", " / ", tt "miso build", ")."
                  ]
              , "Compiled by MicroHs and emscripten to WebAssembly — running directly in the browser (no GHC needed)."
              , H.span_ []
                  [ "Combinator graphs ("
                  , tt "Miso.Slides.Diagram"
                  , "), heap diagrams, bookmarks, and laser pointer ("
                  , tt "Shift+P", ") are all pure Haskell + SVG."
                  ]
              ]
          ]
      , codeBlock "0.52em"
          [ "deck :: [Slide]"
          , "deck ="
          , "  [ bookmark '0' $"
          , "    titleSlideWith [] \"Combinators, Just in Time\" \"A JIT for MicroHs\""
          , "      [ author \"Lennart Augustsson\", ... ]"
          , "  , bookmark '1' $ titleSlide \"Compiling with combinators\" \"\""
          , "  , ..."
          , "  ]"
          ]
      ]
  ]

hotIdea :: [Html]
hotIdea =
  [ strong "Idea"
  , numbered
      [ "Every node is a potential function."
      , H.span_ []
          [ "Put a counter on every ", tt "@"
          , " node, and increment it when unwinding the spine."
          ]
      ]
  ]

-----------------------------------------------------------------------------
-- Graphs

l :: MisoString -> Graph
l = Leaf

stepArrow :: MisoString -> Html
stepArrow lbl =
  H.div_ [styleInline_ "text-align: center; line-height: 1.1"]
    [ H.div_ [] [tt lbl]
    , H.div_ [] ["⇒"]
    ]

stepArrowBig :: MisoString -> Html
stepArrowBig lbl = H.div_ [styleInline_ "font-size: 1.5em"] [stepArrow lbl]

ruleRow :: [Html] -> Html
ruleRow =
  H.div_ [styleInline_ "display: flex; align-items: center; justify-content: center; gap: 2.8em; margin: 0.8em 0"]

rulePair :: Graph -> Graph -> Html
rulePair before after =
  H.div_ [styleInline_ "display: flex; align-items: center; gap: 0.6em"]
    [ graph before
    , H.span_ [styleInline_ "font-size: 1.4em"] ["⇒"]
    , graph after
    ]

-- | B + (* 2) 20 2
exprGraph :: Graph
exprGraph = l "B" :@ l "+" :@ (l "*" :@ l "2") :@ l "20" :@ l "2"

-- | Successive reduction steps: B + (* 2) 20 2 ⇒ + (* 2 20) 2 ⇒ + 40 2 ⇒ 42
exprStep0, exprStep1, exprStep2, exprStep3 :: Graph
exprStep0 = l "B" :@ l "+" :@ (l "*" :@ l "2") :@ l "20" :@ l "2"
exprStep1 = Mark (l "+" :@ Alloc (l "*" :@ l "2" :@ l "20")) :@ l "2"
exprStep2 = l "+" :@ Mark (l "40") :@ l "2"
exprStep3 = Mark (l "42")

-- | f (2 + 3) where f = S * I, showing sharing of (2 + 3)
sqStep0, sqStep1, sqStep2, sqStep3, sqStep4 :: Graph
sqStep0 = l "S" :@ l "*" :@ l "I" :@ (l "+" :@ l "2" :@ l "3")
sqStep1 = Mark (Alloc (l "*" :@ Ref "a") :@ Alloc (l "I" :@ Share "a" (l "+" :@ l "2" :@ l "3")))
sqStep2 = l "*" :@ Ref "a" :@ (l "I" :@ Share "a" (Mark (l "5")))
sqStep3 = l "*" :@ Share "a" (l "5") :@ Ref "a"
sqStep4 = Mark (l "25")

-- | fac = S (C' D_0_0 (S i* (B fac (isub #1))) #1) (i== #0)
facGraph :: Graph
facGraph =
  Share "fac" (Label "fac" (Mark (
    l "S"
    :@ (l "C'" :@ l "D_0_0"
         :@ (l "S" :@ l "i*" :@ (l "B" :@ Ref "fac" :@ (l "isub" :@ l "#1")))
         :@ l "#1")
    :@ (l "i==" :@ l "#0"))))

-- | Reduction steps of fac #5 until the recursive call
facBody :: Graph
facBody = l "S" :@ l "i*" :@ (l "B" :@ l "fac" :@ (l "isub" :@ l "#1"))

fac5Step0, fac5Step1, fac5Step2, fac5Step3, fac5Step4, fac5Step5, fac5Step6, fac5Step7 :: Graph
fac5Step0 = Label "fac" (l "S" :@ (l "C'" :@ l "D_0_0" :@ facBody :@ l "#1") :@ (l "i==" :@ l "#0")) :@ l "#5"
fac5Step1 = Mark (Alloc (l "C'" :@ l "D_0_0" :@ facBody :@ l "#1" :@ Ref "5") :@ Alloc (l "i==" :@ l "#0" :@ Share "5" (l "#5")))
fac5Step2 = Mark (Alloc (l "D_0_0" :@ Alloc (facBody :@ Ref "5")) :@ l "#1") :@ (l "i==" :@ l "#0" :@ Share "5" (l "#5"))
fac5Step3 = l "D_0_0" :@ (facBody :@ l "#5") :@ l "#1" :@ Mark (l "False")
fac5Step4 = Mark (facBody :@ l "#5")
fac5Step5 = Mark (Alloc (l "i*" :@ Ref "5") :@ Alloc (l "B" :@ l "fac" :@ (l "isub" :@ l "#1") :@ Share "5" (l "#5")))
fac5Step6 = l "i*" :@ Ref "5" :@ Mark (l "fac" :@ Alloc (l "isub" :@ l "#1" :@ Share "5" (l "#5")))
fac5Step7 = l "i*" :@ l "#5" :@ (l "fac" :@ Mark (l "#4"))

-- | SKIBC graph transformations (red = updated in place, blue = allocated, . = indirection)
sBefore, sAfter, kBefore, kAfter, iBefore, iAfter, bBefore, bAfter, cBefore, cAfter :: Graph
sBefore = l "S" :@ l "x" :@ l "y" :@ l "z"
sAfter  = Mark (Alloc (l "x" :@ Ref "z") :@ Alloc (l "y" :@ Share "z" (l "z")))

kBefore = l "K" :@ l "x" :@ l "y"
kAfter  = Mark (Ind (l "x"))

iBefore = l "I" :@ l "x"
iAfter  = Mark (Ind (l "x"))

bBefore = l "B" :@ l "x" :@ l "y" :@ l "z"
bAfter  = Mark (l "x" :@ Alloc (l "y" :@ l "z"))

cBefore = l "C" :@ l "x" :@ l "y" :@ l "z"
cAfter  = Mark (Alloc (l "x" :@ l "z") :@ l "y")

-- | fac #5 with left-spine @ nodes named for the pointer stack
fac5Stack :: Graph
fac5Stack =
  Share "s0"
    ( Share "s1"
        ( Label "fac"
            ( Share "s2" (l "S" :@ (l "C'" :@ l "D_0_0" :@ facBody :@ l "#1"))
            :@ (l "i==" :@ l "#0")
            )
        )
    :@ l "#5"
    )

-----------------------------------------------------------------------------
-- Heap & free-bitmap diagrams

svgMono :: MisoString
svgMono = "ui-monospace, Menlo, Consolas, monospace"

svgText :: Int -> Int -> MisoString -> MisoString -> MisoString -> MisoString -> MisoString -> Html
svgText x y anchor fill sz wt s =
  S.text_
    [ SP.x_ (ms x), SP.y_ (ms y)
    , SP.textAnchor_ anchor, SP.dominantBaseline_ "central"
    , SP.fill_ fill, SP.fontSize_ sz, SP.fontWeight_ wt
    , SP.fontFamily_ svgMono
    ]
    [text s]

-- | Heap cells paired with the separate free bitmap, highlighting the first set bit.
heapSingleSVG :: Html
heapSingleSVG =
  H.div_ [P.class_ "graph"]
    [ S.svg_
        [ SP.viewBox_ "0 0 2740 460"
        , styleInline_ "width: 26em"
        ]
        ( rowLabels
          ++ concatMap drawCol (zip [0 :: Int ..] cells)
          ++ firstBitCallout
          ++ [ svgText 2640 426 "end" "#666" "62" "normal" "1 = free,  0 = used" ]
        )
    ]
  where
    x0 = 540
    cw = 175
    cellY = 62
    cellH = 112
    bitY  = 230
    bitH  = 94
    -- (isFree, cell label)
    cells :: [(Bool, MisoString)]
    cells =
      [ (False, "@"), (False, "#1"), (True,  ""),  (False, "@")
      , (True,  ""),  (True,  ""),   (True,  ""),  (True,  "")
      , (False, "C"), (True,  ""),   (True,  ""),  (True,  "")
      ]
    rowLabels =
      [ svgText 500 (cellY + cellH `div` 2) "end" "#222" "68" "bold" "cells[]"
      , svgText 500 (bitY  + bitH  `div` 2) "end" "#222" "68" "bold" "free_map"
      ]
    drawCol (i, (isFree, lbl)) =
      let x  = x0 + i * cw
          cx = x + cw `div` 2
          isFirst = i == 2
          cFill
            | isFirst   = "#fbeeec"
            | isFree    = "#fdfdfb"
            | otherwise = "#e8e7e0"
          cStroke = if isFirst then "#b33" else "#777"
          cSw     = if isFirst then "11" else "7"
          bFill   = if isFree then "#fbeeec" else "#f0f0eb"
          bStroke = if isFree then "#b33" else "#888"
          bTxtCol = if isFree then "#b33" else "#777"
          bTxtWt  = if isFree then "bold" else "normal"
          bTxt    = if isFree then "1" else "0"
      in  [ svgText cx 30 "middle" "#888" "56" "normal" (ms i)
          , S.rect_ [ SP.x_ (ms x), SP.y_ (ms cellY)
                    , P.width_ (ms cw), P.height_ (ms cellH)
                    , SP.fill_ cFill, SP.stroke_ cStroke, SP.strokeWidth_ cSw ]
          , svgText cx (cellY + cellH `div` 2) "middle" "#444" "68" "normal" lbl
          , S.line_ [ SP.x1_ (ms cx), SP.y1_ (ms (cellY + cellH + 6))
                    , SP.x2_ (ms cx), SP.y2_ (ms (bitY - 6))
                    , SP.stroke_ "#bbb", SP.strokeWidth_ "6", SP.strokeDasharray_ "12 10" ]
          , S.rect_ [ SP.x_ (ms x), SP.y_ (ms bitY)
                    , P.width_ (ms cw), P.height_ (ms bitH)
                    , SP.fill_ bFill, SP.stroke_ bStroke, SP.strokeWidth_ "7" ]
          , svgText cx (bitY + bitH `div` 2) "middle" bTxtCol "70" bTxtWt bTxt
          ]
    firstBitCallout =
      let cx = x0 + 2 * cw + cw `div` 2
      in  [ S.line_ [ SP.x1_ (ms cx), SP.y1_ "392"
                    , SP.x2_ (ms cx), SP.y2_ "346"
                    , SP.stroke_ "#b33", SP.strokeWidth_ "9" ]
          , S.polygon_ [ SP.points_ (ms cx <> ",332 " <> ms (cx - 18) <> ",360 " <> ms (cx + 18) <> ",360")
                       , SP.fill_ "#b33" ]
          , svgText cx 426 "middle" "#b33" "64" "bold" "first set bit (k = 2)"
          ]

-- | Heap & bitmap after claiming a contiguous run of 4 free cells into [bump_ptr, bump_end).
heapBumpSVG :: Html
heapBumpSVG =
  H.div_ [P.class_ "graph"]
    [ S.svg_
        [ SP.viewBox_ "0 0 2740 490"
        , styleInline_ "width: 23em"
        ]
        ( rowLabels
          ++ concatMap drawCol (zip [0 :: Int ..] cells)
          ++ runHighlight
          ++ ptrArrows
          ++ bottomBracket
        )
    ]
  where
    x0 = 540
    cw = 175
    cellY = 122
    cellH = 112
    bitY  = 278
    bitH  = 94
    -- 0=used, 1=claimed run, 2=remaining free
    cells :: [(Int, MisoString)]
    cells =
      [ (0, "@"),  (0, "#1"), (0, "@"),  (0, "@")
      , (1, "+0"), (1, "+1"), (1, "+2"), (1, "+3")
      , (0, "C"),  (2, ""),   (2, ""),   (2, "")
      ]
    rowLabels =
      [ svgText 500 (cellY + cellH `div` 2) "end" "#222" "68" "bold" "cells[]"
      , svgText 500 (bitY  + bitH  `div` 2) "end" "#222" "68" "bold" "free_map"
      ]
    drawCol (i, (st, lbl)) =
      let x  = x0 + i * cw
          cx = x + cw `div` 2
          cFill   = case st of { 1 -> "#fbeeec"; 2 -> "#fdfdfb"; _ -> "#e8e7e0" }
          cStroke = if st == 1 then "#b33" else "#777"
          cTxtCol = if st == 1 then "#b33" else "#444"
          bFill   = case st of { 1 -> "#f3d3cf"; 2 -> "#fbeeec"; _ -> "#f0f0eb" }
          bStroke = if st == 0 then "#888" else "#b33"
          bTxtCol = if st == 0 then "#777" else "#b33"
          bTxtWt  = if st == 0 then "normal" else "bold"
          bTxt    = case st of { 1 -> "1→0"; 2 -> "1"; _ -> "0" }
          bSz     = if st == 1 then "58" else "70"
      in  [ S.rect_ [ SP.x_ (ms x), SP.y_ (ms cellY)
                    , P.width_ (ms cw), P.height_ (ms cellH)
                    , SP.fill_ cFill, SP.stroke_ cStroke, SP.strokeWidth_ "7" ]
          , svgText cx (cellY + cellH `div` 2) "middle" cTxtCol "64" "normal" lbl
          , S.line_ [ SP.x1_ (ms cx), SP.y1_ (ms (cellY + cellH + 5))
                    , SP.x2_ (ms cx), SP.y2_ (ms (bitY - 5))
                    , SP.stroke_ "#bbb", SP.strokeWidth_ "6", SP.strokeDasharray_ "10 10" ]
          , S.rect_ [ SP.x_ (ms x), SP.y_ (ms bitY)
                    , P.width_ (ms cw), P.height_ (ms bitH)
                    , SP.fill_ bFill, SP.stroke_ bStroke, SP.strokeWidth_ "7" ]
          , svgText cx (bitY + bitH `div` 2) "middle" bTxtCol bSz bTxtWt bTxt
          ]
    rxStart = x0 + 4 * cw
    rxEnd   = x0 + 8 * cw
    runHighlight =
      [ S.rect_ [ SP.x_ (ms rxStart), SP.y_ (ms cellY)
                , P.width_ (ms (4 * cw)), P.height_ (ms cellH)
                , SP.fill_ "none", SP.stroke_ "#b33", SP.strokeWidth_ "13" ]
      ]
    ptrArrows =
      [ svgText rxStart 28 "middle" "#b33" "66" "bold" "bump_ptr"
      , S.line_ [ SP.x1_ (ms rxStart), SP.y1_ "56", SP.x2_ (ms rxStart), SP.y2_ "100"
                , SP.stroke_ "#b33", SP.strokeWidth_ "9" ]
      , S.polygon_ [ SP.points_ (ms rxStart <> ",114 " <> ms (rxStart - 18) <> ",88 " <> ms (rxStart + 18) <> ",88")
                   , SP.fill_ "#b33" ]
      , svgText rxEnd 28 "middle" "#26b" "66" "bold" "bump_end"
      , S.line_ [ SP.x1_ (ms rxEnd), SP.y1_ "56", SP.x2_ (ms rxEnd), SP.y2_ "100"
                , SP.stroke_ "#26b", SP.strokeWidth_ "9" ]
      , S.polygon_ [ SP.points_ (ms rxEnd <> ",114 " <> ms (rxEnd - 18) <> ",88 " <> ms (rxEnd + 18) <> ",88")
                   , SP.fill_ "#26b" ]
      , svgText ((rxStart + rxEnd) `div` 2) 80 "middle" "#b33" "60" "normal" "bump region (4 cells)"
      ]
    bottomBracket =
      let midX = (rxStart + rxEnd) `div` 2
      in  [ S.line_ [ SP.x1_ (ms rxStart), SP.y1_ "386", SP.x2_ (ms rxStart), SP.y2_ "410"
                    , SP.stroke_ "#b33", SP.strokeWidth_ "8" ]
          , S.line_ [ SP.x1_ (ms rxStart), SP.y1_ "410", SP.x2_ (ms rxEnd), SP.y2_ "410"
                    , SP.stroke_ "#b33", SP.strokeWidth_ "8" ]
          , S.line_ [ SP.x1_ (ms rxEnd), SP.y1_ "386", SP.x2_ (ms rxEnd), SP.y2_ "410"
                    , SP.stroke_ "#b33", SP.strokeWidth_ "8" ]
          , svgText midX 454 "middle" "#b33" "62" "bold" "k = 4, run = 4  (cleared at once)"
          ]

-----------------------------------------------------------------------------
-- Benchmark result table & chart

benchResultsSlide :: Bool -> Slide
benchResultsSlide showGhc =
  slide "Benchmark results"
    [ benchTable showGhc
    , H.div_ [styleInline_ "font-size: 0.63em; color: #555; margin-top: 0.28em; line-height: 1.3"]
        [ para
            ( [ "Apple M6 (ARM64), MicroHs 0.18.9.0 (", tt "imath", ", ", tt "mimalloc", ")" ]
              ++ (if showGhc then [ ", GHC 9.14.2 (", tt "-O2", "; ", tt "gmhs", ": ", tt "-O", ", 1.38s)" ] else [])
              ++ [ ". Median of 3 interleaved runs; "
                 , tt "nofib", " rows are geometric means across 63 programs (excluding "
                 , tt "atom", " & ", tt "mkhprog", ", where combinator sharing skips repeated work)."
                 ]
            )
        ]
    ]

benchTable :: Bool -> Html
benchTable showGhc =
  H.div_ [styleInline_ "font-size: 0.70em"]
    [ H.table_ [styleInline_ "width: 100%; border-collapse: separate; border-spacing: 0; margin: 0.2em 0"]
        [ H.thead_ []
            [ H.tr_ []
                [ thL "Benchmark"
                , thR False "JIT speedup"
                , thR False "Range / time"
                , thR (not showGhc) "mhs / GHC"
                , thR (not showGhc) "JIT / GHC"
                ]
            ]
        , H.tbody_ []
            [ row False [tt "nofib", " / imaginary (14)"] "3.18×" "1.19 – 9.15×"   "12.1×" "3.8×"
            , row False [tt "nofib", " / spectral (34)"]  "3.75×" "1.23 – 8.63×"   "12.8×" "3.4×"
            , row False [tt "nofib", " / real (15)"]      "3.71×" "1.02 – 16.85×"  "11.2×" "3.0×"
            , row True  [tt "nofib", " overall (63)"]     "3.60×" "1.02 – 16.85×"  "12.3×" "3.4×"
            , row False [tt "nfib 38"]                    "6.53×" "2.36s → 0.36s"  "23.0×" "3.5×"
            , row False [tt "mhs", " self-compile (", tt "base.pkg", ")"]
                                                          "2.44×" "4.36s → 1.79s"  "—"     "—"
            , row False [tt "mhs", " self-compile (from source)"]
                                                          "3.26×" "10.65s → 3.27s" "7.7×"  "2.4×"
            ]
        ]
    ]
  where
    vis hidden = if hidden then "visibility: hidden; " else ""
    thL s = H.th_ [styleInline_ "text-align: left; padding: 0.21em 0.7em 0.21em 0.35em; color: #b33; border-bottom: 0.08em solid #b33"] [text s]
    thR hidden s = H.th_ [styleInline_ (vis hidden <> "text-align: right; padding: 0.21em 0.45em; color: #b33; border-bottom: 0.08em solid #b33; white-space: nowrap")] [text s]
    row hi lbl sp rng mg jg =
      let bg     = if hi then "background: #fbeeec; " else ""
          bdr    = if hi then "border-top: 0.07em solid #b33; border-bottom: 0.07em solid #b33; " else "border-bottom: 0.04em solid #ddd; "
          wt     = if hi then "font-weight: 700; " else ""
          numSt  = styleInline_ (bg <> bdr <> wt <> "text-align: right; padding: 0.21em 0.45em; font-variant-numeric: tabular-nums; white-space: nowrap")
          ghcSt  = styleInline_ (vis (not showGhc) <> bg <> bdr <> wt <> "text-align: right; padding: 0.21em 0.45em; font-variant-numeric: tabular-nums; white-space: nowrap")
          spSt   = styleInline_ (bg <> bdr <> "text-align: right; padding: 0.21em 0.45em; font-weight: 700; color: #b33; font-variant-numeric: tabular-nums; white-space: nowrap")
          lblSt  = styleInline_ (bg <> bdr <> wt <> "text-align: left; padding: 0.21em 0.7em 0.21em 0.35em; white-space: nowrap")
      in  H.tr_ []
            [ H.td_ [lblSt] lbl
            , H.td_ [spSt]  [text sp]
            , H.td_ [numSt] [text rng]
            , H.td_ [ghcSt] [text mg]
            , H.td_ [ghcSt] [text jg]
            ]

-- | Horizontal bar chart of top JIT speedups over the interpreter.
benchBarSVG :: Html
benchBarSVG =
  H.div_ [P.class_ "graph"]
    [ S.svg_
        [ SP.viewBox_ "0 0 1040 875"
        , styleInline_ "width: 100%"
        ]
        ( gridAndAxis
          ++ concatMap drawBar (zip [0 :: Int ..] bars)
          ++ geomeanLine
        )
    ]
  where
    barX  = 315 :: Int
    scale = 34  :: Double  -- px per 1x
    y0    = 24  :: Int
    rowH  = 86  :: Int
    barH  = 50  :: Int
    axisY = y0 + length bars * rowH + 10
    bars :: [(MisoString, Double, MisoString)]
    bars =
      [ ("eff/VSD",      16.85, "16.9×")
      , ("x2n1",          9.15,  "9.2×")
      , ("boyer",         8.63,  "8.6×")
      , ("eff/CSD",       8.21,  "8.2×")
      , ("queens",        7.77,  "7.8×")
      , ("ansi",          7.76,  "7.8×")
      , ("life",          7.24,  "7.2×")
      , ("rfib",          6.83,  "6.8×")
      ]
    px :: Double -> Int
    px v = barX + round (v * scale)
    gridAndAxis =
      concatMap tick [0, 4, 8, 12, 16 :: Int]
      ++ [ S.line_ [ SP.x1_ (ms barX), SP.y1_ (ms (y0 - 12))
                   , SP.x2_ (ms barX), SP.y2_ (ms axisY)
                   , SP.stroke_ "#555", SP.strokeWidth_ "4" ]
         , S.line_ [ SP.x1_ (ms barX), SP.y1_ (ms axisY)
                   , SP.x2_ (ms (px 17.5)), SP.y2_ (ms axisY)
                   , SP.stroke_ "#555", SP.strokeWidth_ "4" ]
         ]
    tick k =
      let x = px (fromIntegral k)
      in  [ S.line_ [ SP.x1_ (ms x), SP.y1_ (ms (y0 - 8))
                    , SP.x2_ (ms x), SP.y2_ (ms axisY)
                    , SP.stroke_ "#e6e5de", SP.strokeWidth_ "3" ]
          , svgText x (axisY + 34) "middle" "#666" "36" "normal" (ms k <> "×")
          ]
    drawBar (i, (name, val, lbl)) =
      let y  = y0 + i * rowH
          cy = y + barH `div` 2
          w  = round (val * scale) :: Int
          bx = barX + w
      in  [ svgText (barX - 20) cy "end" "#222" "40" "normal" name
          , S.rect_ [ SP.x_ (ms barX), SP.y_ (ms y)
                    , P.width_ (ms w), P.height_ (ms barH)
                    , SP.fill_ "#b33" ]
          , svgText (bx + 16) cy "start" "#b33" "40" "bold" lbl
          ]
    geomeanLine =
      let gx = px 3.60
      in  [ S.line_ [ SP.x1_ (ms gx), SP.y1_ (ms (y0 - 12))
                    , SP.x2_ (ms gx), SP.y2_ (ms axisY)
                    , SP.stroke_ "#26b", SP.strokeWidth_ "6", SP.strokeDasharray_ "14 10" ]
          , svgText gx (axisY + 96) "middle" "#26b" "36" "bold" "nofib geomean (3.60×)"
          ]
