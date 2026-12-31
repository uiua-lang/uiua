Lines ← ⌅(⬚@\s⊜∘ ⊸≠@\n|◌ ⬚@\n°⊜□)

# Uniqueness

# Msg Cond ? ReprA ReprB ExprA ExprB
Distinct ← ⊓($"(_) and (_) give ambiguous output:\n_"|¬≍) ⊙⊙(⊸°Lines ∩pretty)
Unique!  ←^ ⍚/($"⍤ Distinct _ _ _ _" ◡∩repr) ⧅<2

Unique!(
  {5} | {□5} | {□□5}
| {[5]} | {□[5]} | {□□[5]}
| {{5}} | {□{5}}
)

Unique!(
  {1 2 3}
| {1 2_3}
| {1 {2 3}}
| {1 {2_3}}
)

Unique!(
  {°△2}
| {°△1_2}
| {°△2_1}
| {°△1_1_2}
| {°△2_1_1}
)

Unique!(
  {°△1_2_2}
| {°△2_1_2}
| {°△2_2_1}
)

Unique!(
  {°△2 °△2_2}
| {°△1_2 °△2_2}
| {°△1_1_2 °△2_2}
| {°△1_1_2 °△1_2_2}
)

Unique!(
  {"hi" °△2_2}
| {"hi" °△1_2_2}
| {¤"hi" °△2_2}
| {¤"hi" °△1_2_2}
)

Unique!({@a}|{□@a})

Unique!(
  {°△2_2_2 2}
| {°△2_2_2 ¤2}
| {°△2_2_2 ¤¤2}
| {°△2_2_2 ¤¤¤2}
)

# Experimental!
Unique!(
  {$a ⇡3 $b ⇡3}
| {$a ⇡3 $b ℂ0 ⇡3}
| {$a ⇡3 $b ≡𝕍 ⇡3}
)

Unique!(
  map 0 0
| map ˙ℂ0 0
| map 0 ˙ℂ0
| map ˙ℂ0 ˙ℂ0
)

# Experimental!
Unique!(
  map ⇡5 ⇡5
| map ℂ0⇡5 ⇡5
| map ⇡5 ℂ0⇡5
| map ℂ0⇡5 ℂ0⇡5
)

# Message ? Repr Actual Expected
Diff′ ← °Lines ⍚$"_:\n_" {"Input" "Expected" "Got"} □₃ ⊙˜∩(°Lines ≡$"\"_\"")
# Message ? Value Actual Expected
Diff ← Diff′ repr
# Message Success ? Value Expected
Snapshot ← ⊃Diff⋅≍ ⟜⊓prettyLines
# For test cases where the `repr` is unreasonably large (i.e., tests for summaries)
Snapshot′! ←^ $"⊃Diff′⋅≍ _ ⊓prettyLines _" ⊸repr °□⊢

$ {[5]}
⍤Snapshot {[5]}

$ {[1 2] [3 4] 5 6 7}
⍤Snapshot {1_2 3_4 5 6 7}

$ ┌─
$   □[e]│{[e]}│┌─    │┌─    │┌─    │┌─     │┌─     │┌─     │┌─
$       │     │╷ e│  │╷ e║  │╷     │╷      │╷      │╷      │╷
$       │     │  ─┘  │╷ ─╜  │╷ e║  │╷ e││  │╷ e││  │╷      │╷
$       │     │     ┘│     ┘│╷ ═╝  │╷ ═╛│  │╷ ─┘│  │╷ e║║  │╷ e║║
$       │     │      │      │     ┘│╷      │╷ ──┘  │╷ ─╜║  │╷ ═╝║
$       │     │      │      │      │      ┘│╷      │╷ ──╜  │╷ ══╝
$       │     │      │      │      │       │      ┘│╷      │╷
$       │     │      │      │      │       │       │      ┘│╷
$       │     │      │      │      │       │       │       │      ┘
$                                                                   ┘
⍤Snapshot ⍚(˜⍥¤ □¤e)⇡9

# SoA

$ ┌─
$     a   │
$   ──────┤
$   □b: 5 │
$       □6│
$           ┘
⍤Snapshot {$a {$b 5 6}}

# Boxed fixed arrays
$ ┌─       
$   ¤"1"│  
$         ┘
⍤Snapshot {¤"1"}
$ ┌─        
$   ¤"23"│  
$          ┘
⍤Snapshot {¤"23"}
$ ┌─         
$   ¤¤"23"│  
$           ┘
⍤Snapshot {¤¤"23"}
$ ┌─          
$   ¤"23"│∙1  
$            ┘
⍤Snapshot {¤"23" 1}

# Labels
$ ┌─       
$    a│ b  
$   ∙5│∙6  
$         ┘
⍤Snapshot {$a 5 $b 6}

$ ┌─       
$    a│b   
$   ∙5│@x  
$         ┘
⍤Snapshot {$a 5 $b @x}

$ ┌─              
$   x        │ y  
$   0 1 2 3 4│∙5  
$                ┘
⍤Snapshot {$x⇡5 $y5}

$ ┌─      
$ ╷ ∙1 │  
$   ───┤  
$   2 3│  
$        ┘
⍤Snapshot ⍉¤{1 2_3}

$ ┌─      
$ ╷ 1  │  
$   ───┤  
$   2 3│  
$        ┘
⍤Snapshot ⍉¤{¤1 2_3}

$ ╭─
$   10000.125 →   1
$      10.25  →  10
$     100.5   → 100
$                   ╯
⍤Snapshot map [10000.125 10.25 100.5] [1 10 100]

$ {0 → □Num: [1]}
⍤Snapshot insert 0 □$Num[1] []

# Basic nontrivial SoA
$ ┌─
$   foo │bar
$   ────┼───
$   "Aa"│  0
$   "Bb"│  1
$   "Cc"│  2
$   "Dd"│  3
$   "Ee"│  4
$            ┘
⍤Snapshot □₂ ⊓$foo$bar ⊸≡⌞+"Aa" ⇡5

# More complex SoA
$ ┌─
$   foo │  bar  │          baz
$   ────┼───────┼───────────────────────
$   "Aa"│   1   │□start: []
$   "Bb"│   2.72│        □[0]
$   "Cc"│   7.39│        □[0 1]
$   "Dd"│  20.09│        □[0 1 2]
$   "Ee"│  54.6 │        □[0 1 2 3]
$   "Ff"│ 148.41│        □[0 1 2 3 4]
$   "Gg"│ 403.43│        □[0 1 2 3 4 5]
$   "Hh"│1096.63│  □end: [0 1 2 3 4 5 6]
$                                        ┘
⍤Snapshot ⊃{$foo +¤"Aa"|$bar ⁅₂ₑ|$baz ⍜(∩°□⊃⊢⊣|⊓$start$end) ⍚⇡} ⇡8

# SoA with a high-rank column
$ ┌─
$   foo│ bar │      baz
$   ───┼─────┼───────────────
$     1│"abc"│╭─
$      │     │╷ 0 1 2 3
$      │     │  4 5 6 7
$      │     │          ╯
$    22│"def"│╭─
$      │     │╷  8  9 10 11
$      │     │  12 13 14 15
$      │     │              ╯
$   333│"ghi"│╭─
$      │     │╷ 16 17 18 19
$      │     │  20 21 22 23
$      │     │              ╯
$                             ┘
⍤Snapshot {$foo 1_22_333 $bar +@a°△3_3 $baz °△3_2_4}

# Struct of arrays of grids of boxed scalars
$ ┌─
$   a│    b
$   ─┼─────────
$   0│┌─
$    │╷ @a│@b
$    │  ──┼──
$    │  ∙2│∙3
$    │        ┘
$   1│┌─
$    │╷ ∙4│∙5
$    │  ──┼──
$    │  @g│@h
$    │        ┘
$               ┘
⍤Snapshot {⊓$a$b°⊏} ⍜⊙⊃[⊢⊢|⊣⊣]+@a ≡₀□ °△2_2_2

# Struct of arrays of lists of boxed lists
$ ┌─
$   a│               b
$   ─┼───────────────────────────────
$   0│{[0 1] [0 1 2] [0 1 2 3]}
$   1│{[0 1 2] [0 1 2 3] [0 1 2 3 4]}
$                                     ┘
⍤Snapshot {⊓$a$b°⊏} ≡(⍚⇡ + ⇡3) [2 3]

# Struct of arrays of boxes
$ ┌─
$   a│              b
$   ─┼──────────────────────────────
$   0│□[0]
$   1│ ╭─
$    │ ╷ 0 1
$    │□  2 3
$    │       ╯
$   2│ ╭─
$    │ ╷ 0 1 2   9 10 11  18 19 20
$    │□╷ 3 4 5  12 13 14  21 22 23
$    │   6 7 8  15 16 17  24 25 26
$    │                             ╯
$                                    ┘
⍤Snapshot {⊓$a$b°⊏} ⍚°△⍚˙↯ ⇡₁3

# "Compressed" string layout rules out SoA formatting for rank-1 text arrays
$ ┌─
$   foo  │bar
$   "ABC"│0 1 2
$               ┘
⍤Snapshot □₂ ⊓$foo$bar ⊸≡⌞+@A ⇡3

# This was a bug related to rank-1 strings inside rank-2+ box arrays getting 2D box outlines instead of quotes.
$ ┌─
$ ╷ "a" │
$   ────┤
$   "bc"│
$   ────┤
$   "d" │
$         ┘
⍤Snapshot ≡¤{"a" "bc" "d"}

# Mismatching lengths rule out SoA formatting,
# but foo being multiline forces bar to follow suit
$ ┌─
$   ╭─ foo  │╭─ bar
$   ╷ "Aa"  │  0 1 2 3 4 5
$     "Bb"  │              ╯
$     "Cc"  │
$     "Dd"  │
$     "Ee"  │
$          ╯│
$                            ┘
⍤Snapshot □₂ ⊓$foo$bar ≡⌞+"Aa" ⊸↙5 ⇡6

# Hashmap blocks SoA formatting (because SoA formatting would hide the keys)
$ ┌─
$   foo  │bar
$   0 → 0│0 1 2 3
$   1 → 1│
$   2 → 2│
$   3 → 3│
$                 ┘
⍤Snapshot □₂ ˙map ⊃$foo$bar ⇡4

# Rank-2 cells are separated horizontally, including for unequal dimensions
$ ╭─
$ ╷ 0 1 2   9 10 11  18 19 20
$ ╷ 3 4 5  12 13 14  21 22 23
$   6 7 8  15 16 17  24 25 26
$                             ╯
⍤Snapshot °△3_3_3

$ ╭─
$ ╷ 0 1 2  6  7  8
$ ╷ 3 4 5  9 10 11
$                  ╯
⍤Snapshot °△2_2_3

# Rank-3 cells are separated vertically using the row dimension
$ ╭─
$ ╷  0  1  2   6  7  8
$ ╷  3  4  5   9 10 11
$ ╷
$   12 13 14  18 19 20
$   15 16 17  21 22 23
$                      ╯
⍤Snapshot °△2_2_2_3

# High-rank non-box array
$ ╭─
$ ╷  0  1   4  5   16 17  20 21
$ ╷  2  3   6  7   18 19  22 23
$ ╷
$ ╷  8  9  12 13   24 25  28 29
$ ╷ 10 11  14 15   26 27  30 31
$                              
$                              
$   32 33  36 37   48 49  52 53
$   34 35  38 39   50 51  54 55
$                              
$   40 41  44 45   56 57  60 61
$   42 43  46 47   58 59  62 63
$                               ╯
⍤Snapshot °△ ↯6 2

# High-rank box array
$ ┌─                                  
$ ╷ [] │1  ║4  │5  ││1 6│1 7║2 0│2 1  
$ ╷ ───┼───╫───┼───┤├───┼───╫───┼───  
$ ╷ 2  │3  ║6  │7  ││1 8│1 9║2 2│2 3  
$ ╷ ═══╪═══╬═══╪═══╡╞═══╪═══╬═══╪═══  
$ ╷ 8  │9  ║1 2│1 3││2 4│2 5║2 8│2 9  
$   ───┼───╫───┼───┤├───┼───╫───┼───  
$   1 0│1 1║1 4│1 5││2 6│2 7║3 0│3 1  
$   ───┴───╨───┴───┘└───┴───╨───┴───  
$   ───┬───╥───┬───┐┌───┬───╥───┬───  
$   3 2│3 3║3 6│3 7││4 8│4 9║5 2│5 3  
$   ───┼───╫───┼───┤├───┼───╫───┼───  
$   3 4│3 5║3 8│3 9││5 0│5 1║5 4│5 5  
$   ═══╪═══╬═══╪═══╡╞═══╪═══╬═══╪═══  
$   4 0│4 1║4 4│4 5││5 6│5 7║6 0│6 1  
$   ───┼───╫───┼───┤├───┼───╫───┼───  
$   4 2│4 3║4 6│4 7││5 8│5 9║6 2│6 3  
$                                    ┘
⍤Snapshot ≡₀(□⇌⊥10) °△ ↯6 2

# 2D box array with labels
$ ┌─
$ ╷ ∙0 │ b │∙2 │∙3
$      │∙1 │   │
$   ───┼───┼───┼───
$   ∙4 │ b │∙6 │∙7
$      │∙5 │   │
$   ───┼───┼───┼───
$    a │ b │ a │ a
$   ∙8 │∙9 │∙10│∙11
$   ───┼───┼───┼───
$   ∙12│ b │∙14│∙15
$      │∙13│   │
$                   ┘
⍤Snapshot ⍜⧋⊡₁⍚$b ⍜⊡₂⍚$a ≡₀□ °△ 4_4

# High-rank text array
$ ╭─
$ ╷ "abcdef" "efghij" "ijklmn" "mnopqr"  "wxyzab" "abcdef" "efghij" "ijklmn"
$ ╷ "ghijkl" "klmnop" "opqrst" "stuvwx"  "cdefgh" "ghijkl" "klmnop" "opqrst"
$ ╷ "mnopqr" "qrstuv" "uvwxyz" "yzabcd"  "ijklmn" "mnopqr" "qrstuv" "uvwxyz"
$ ╷ "stuvwx" "wxyzab" "abcdef" "efghij"  "opqrst" "stuvwx" "wxyzab" "abcdef"
$   "yzabcd" "cdefgh" "ghijkl" "klmnop"  "uvwxyz" "yzabcd" "cdefgh" "ghijkl"
$  
$   "qrstuv" "uvwxyz" "yzabcd" "cdefgh"  "mnopqr" "qrstuv" "uvwxyz" "yzabcd"
$   "wxyzab" "abcdef" "efghij" "ijklmn"  "stuvwx" "wxyzab" "abcdef" "efghij"
$   "cdefgh" "ghijkl" "klmnop" "opqrst"  "yzabcd" "cdefgh" "ghijkl" "klmnop"
$   "ijklmn" "mnopqr" "qrstuv" "uvwxyz"  "efghij" "ijklmn" "mnopqr" "qrstuv"
$   "opqrst" "stuvwx" "wxyzab" "abcdef"  "klmnop" "opqrst" "stuvwx" "wxyzab"
$  
$   "ghijkl" "klmnop" "opqrst" "stuvwx"  "cdefgh" "ghijkl" "klmnop" "opqrst"
$   "mnopqr" "qrstuv" "uvwxyz" "yzabcd"  "ijklmn" "mnopqr" "qrstuv" "uvwxyz"
$   "stuvwx" "wxyzab" "abcdef" "efghij"  "opqrst" "stuvwx" "wxyzab" "abcdef"
$   "yzabcd" "cdefgh" "ghijkl" "klmnop"  "uvwxyz" "yzabcd" "cdefgh" "ghijkl"
$   "efghij" "ijklmn" "mnopqr" "qrstuv"  "abcdef" "efghij" "ijklmn" "mnopqr"
$                                                                            ╯
⍤Snapshot ↯⇡₂6 +@a ⇡26

# Multivectors

$ e₂ + 2e₃ + 3e₄ + 4e₅ + 5e₆ + 6e₇ + 7e₈
# Experimental!
⍤Snapshot 𝕍°△8

$ ╭─
$   e₂ + 2e₃ + 3e₄
$   4e₁ + 5e₂ + 6e₃ + 7e₄
$   8e₁ + 9e₂ + 10e₃ + 11e₄
$   12e₁ + 13e₂ + 14e₃ + 15e₄
$                             ╯
# Experimental!
⍤Snapshot 𝕍°△4_4

$ ╭─
$ ╷ e₂ + 2e₃            3e₁ + 4e₂ + 5e₃     6e₁ + 7e₂ + 8e₃
$   9e₁ + 10e₂ + 11e₃   12e₁ + 13e₂ + 14e₃  15e₁ + 16e₂ + 17e₃
$   18e₁ + 19e₂ + 20e₃  21e₁ + 22e₂ + 23e₃  24e₁ + 25e₂ + 26e₃
$                                                              ╯
# Experimental!
⍤Snapshot 𝕍°△3_3_3

$ ╭─
$ ╷ e₂           2e₁ + 3e₂     8e₁ + 9e₂    10e₁ + 11e₂    32e₁ + 33e₂  34e₁ + 35e₂   40e₁ + 41e₂  42e₁ + 43e₂
$ ╷ 4e₁ + 5e₂    6e₁ + 7e₂     12e₁ + 13e₂  14e₁ + 15e₂    36e₁ + 37e₂  38e₁ + 39e₂   44e₁ + 45e₂  46e₁ + 47e₂
$ ╷
$ ╷ 16e₁ + 17e₂  18e₁ + 19e₂   24e₁ + 25e₂  26e₁ + 27e₂    48e₁ + 49e₂  50e₁ + 51e₂   56e₁ + 57e₂  58e₁ + 59e₂
$   20e₁ + 21e₂  22e₁ + 23e₂   28e₁ + 29e₂  30e₁ + 31e₂    52e₁ + 53e₂  54e₁ + 55e₂   60e₁ + 61e₂  62e₁ + 63e₂
$                                                                                                              ╯
# Experimental!
⍤Snapshot 𝕍°△ ↯6 2

# Scalar boxes are not eligible for the borderless-elements style
# that is used with rank-homogenous arrays of boxes

$  ┌─
$    0 1│
$ □  2 3│
$         ┘
⍤Snapshot □¤□ °△˙⊟2

$   ╭─
$   ╷ 0 1 2
$ □□  3 4 5
$     6 7 8
$           ╯
⍤Snapshot □□ °△˙⊟3

# Summaries

$ ╭─
$     100×100 ℕ
$   0-9999 μ4999.5
$                  ╯
⍤Snapshot′!(°△100_100)

$ [100000 ℤ: ◴ ¯2 ¯1 0 1 2 ⧆ 23000 18955 16089 18954 23002 μ 0.00003]
⍤Snapshot′!(⁅×2∿⇡1e5)

$ ╭─
$      100×100 ℤ
$   ◴  ¯1   0    1
$   ⧆ 3324 3351 3325
$   μ 0.0001
$                    ╯
⍤Snapshot′!(⁅∿°△100_100)

$ ╭─
$      1×10000 @
$   ◴  @a   @b   @c
$   ⧆ 3324 3351 3325
$                    ╯
⍤Snapshot′!(¤+@b⁅∿⇡1e4)

$ ╭─
$      100×140 𝕌
$   6100 lowercase
$   1200 uppercase
$    800 digits
$   1300 punctuation
$   3300 whitespace
$   1300 other
$                    ╯
⍤Snapshot′!(˙⊟₁₀₀ &fras "example.ua")

$ [7700 @: 6500 lower, 1200 upper]
⍤Snapshot′!(˙⊂₁₀₀ /◇⊂ Zodiac)

$ ╭─
$   2×2×2×2×2×2×2×2×2×2 ℕ
$       0-1023 μ511.5
$                         ╯
⍤Snapshot′!(°△ ↯10 2)

$ ╭─
$   2×2×2×2×1×1×1×1×1×1×1×1×1×1×1×1×1×1×1×1× … ×1×1×1×1×1×1×1×1×1×1×1×1×1×1×1×1×2×2×2×2 ℕ
$                                       0-255 μ127.5
$                                                                                         ╯
⍤Snapshot′!(°△ ⍜↙₋₄×₂ ⍜↙₄×₂ ↯60 1)

$ ┌─ 
$         10×10 □
$   all shape [10 × 10]
$    all type ℕ
$                       ┘
⍤Snapshot′!(↯10_10 □ °△10_10)

$ {900 □: lengths 7-23, types @ 𝕌}
⍤Snapshot′!(▽100 ⊜□⊸≠@\n &fras "example.ua")

# Even if the min/max shapes in a box array are both rank 1,
# there may be higher-ranked shapes with intermediate element counts,
# which should prevent reporting the shapes as "lengths"
$ ┌─
$   1500 □: ranks 1-3, shapes [1]-[30], types ℕ ℝ 𝔹
$                                                   ┘
⍤Snapshot′!(▽500 {¤π ⇡30 ⇡2_2})

# Summarized boxes don't count their full contents towards their parent's summary heuristic
$ ┌─                          
$   ∙1│╭─         │╭─
$     │  2 3 4 5  │  100×100 ℕ
$     │          ╯│    all 6
$     │           │            ╯
$                                ┘
⍤Snapshot′!({1 [2 3 4 5] ↯100_100 6})

# Summary wildcard resilience

⍤Snapshot′!(⊂ W ⇡ 9000) $ [9001 ℝ: 0-8999 μ4499.5 (1 nan)]
⍤Snapshot′!(⊂W_W ⇡9000) $ [9002 ℝ: 0-8999 μ4499.5 (2 nans)]
⍤Snapshot′!(⊂↯5W⁅∿⇡5e3) $ [5005 ℝ: ◴ W ¯1 0 1 ⧆ 5 1662 1676 1662 μ 0]

⍤Snapshot′!(♭ ⊂@\W ↯900 "coffee") $ [5406 𝕌: ◴ @\W @c @e @f @o ⧆ 6 900 1800 1800 900]

# Maplings

$ 1234 → 5678
⍤Snapshot map 1234 5678

$      ╭─
$      ╷ 0 1  2  3
$ 5 → □  4 5  6  7
$        8 9 10 11
$                  ╯
⍤Snapshot map 5 □°△3_4

$ ╭─                 
$ ╷  0  1  2  3      
$    4  5  6  7      
$    8  9 10 11   → 0
$   12 13 14 15      
$               ╯    
⍤⊸Snapshot °¤↙1 map °△2_4_4 0_0
⍤Snapshot °¤ map ∩¤ °△4_4 0

Roundtrip!     ← ⍤⟜≍⊃(|0 pretty^0||0 ¤(repr°□₁)^!^0)
RoundtripRepr! ← ⍤⟜≍⊃(|0 repr^0||0 (repr°□₁)^!^0)

Roundtrip!@\W
Roundtrip!@\_

RoundtripRepr!@\s
RoundtripRepr!@\W
RoundtripRepr!@\_
RoundtripRepr!@\u{100001}
RoundtripRepr!@\u{100002}

⍤Snapshot @\s "@ "
⍤Snapshot @\u{2ffff} $ @\∅
⍤Snapshot @\u{2fffe} $ @\⊥

$ ╭─ label
$ ╷ 1
$     ╯
⍤Snapshot ¤ $label [1]

# Experimental!
⍤Snapshot ⍜(bytes"f64")⍜⊢+₁nan "∅"
