# Experimental Features

Uiua has a number of features that are considered experimental. They are available in the interpreter for testing, but may be removed or changed in the future.

Using experimental features requires an `# Experimental!` comment to be placed at the top of a Uiua source file.

## Experimental Functions and Modifiers

`EXPERIMENTAL FUNCTIONS AND MODIFIERS`

## Custom Subscript Functions

Functions can be given custom numeric subscript behavior by ending their name with a `ₙ` (which formats from `,n`).

`ₙ` can then be used inside the function anywhere subscripts are permitted.

```uiua
# Experimental!
Fₙ ← ∩ₙ¯
[F₁ 1 2 3]
[F₂ 1 2 3]
[F₃ 1 2 3]
```

```uiua
# Experimental!
Gₙ ← ⊂ₙ ×ₙ
G₂ 10 5
G₃ 10 11 12
```

You can get the subscript as a constant anywhere in the function using a `^n` placeholder.

```uiua
# Experimental!
Gₙ ← [1 ^n 3]
G₂
G₋₅
```

## Type Checking

The Uiua compiler can do limited compile-time analysis of how the scalar types and shapes of arrays change at compile time.

_Note: Uiua type checking is and always will be best-effort. Uiua is a highly dynamic language, so not everything can be type checked completely._

By putting a `#?` comment above or at the end of a function definition, you can make the compiler check the scalar types and shapes of arguments and outputs of the function, based on the function's body.

The formatter will insert a representation of this type signature after the `#?`. The output types are to the left of the `?` and the argument types are to the right.

```uiua
# Experimental!
#? Try formatting
F ← ↙5
```

The `…` syntax on its own represents an array of any/unknown scalar type and any/unknown shape. `5×…` indicates an array with a leading axis of `5` and unknown additional dimensions.

If we use a function such as [reshape](/docs/reshape) to ensure the shape, the output shape will be more refined.

```uiua
# Experimental!
#? 5×12 ? …
F ← ↙5 ↯10_12
```

```uiua
# Experimental!
#? …×2 ? … …
F ← ⍉⊟
```

This system can catch some errors at compile time. They are currently emitted as warnings.

```uiua should diag
# Experimental!
#?
F ← ↙10↯3_4
```

Attempting to call the function will fail at runtime.

```uiua should fail
# Experimental!
#?
F ← ⊡3⊟
F 1 2
```

The `ℝ` and `ℂ` symbols in this example indicate that those arrays are of numbers and complexes respectively.

```uiua
# Experimental!
#? 3×…ℂ ? …ℝ …ℝ
F ← ↯3 ℂ
```

```uiua
# Experimental!
#? _□str ? str
F ← ⊜□⊸≠@\n &fras
```

This system is meant to often be used in conjunction with [validate](/docs/validate), which can more explicitly verify type/shape information. See its documentation for detail on how to use it.

```uiua should diag
# Experimental!
# Type check!
F ← ↙5 ↯3
G ← +@0 ⊨{𝕌}
```

Data definitions have a built-in item called `t`, which is a [validate](/docs/validate)-compatible type specification. `t` currently only exists in `# Experimental!` contexts.

```uiua
# Experimental!
~Foo {A B}
Foo.t
```

Data definition field initializers can inform the type system.

```uiua
# Experimental!
~Foo {A ← ⊨{𝕌∞}|B ← ⊨ℝ}
Foo.t
```

The type system implementation is such that most type information can only flow _forward_ through the system, not backward. Except for at the very beginning of a function, type constants cannot go backward to inform the argument types of the function.

## Data Definitions

[Data definitions](</tutorial/Data Definitions>) have a few experimental features.

### Validators

You can add validation functions to a field. This function will be called both upon construction (after the initializer) and upon mutation.

The function should come after the name and a `:`, but before the initializer.

A common use case for this is to validate the type of a field.

```uiua should fail
# Experimental!
~MyData {Foo: °0type|Bar: °1type}
MyData 1 "hi" # Works
MyData 3 5    # Fails
```

```uiua should fail
# Experimental!
~MyData {Foo: °0type|Bar: °1type}
MyData 1 "hi"
°⊸MyData.Bar 5
```

## Lexical Ordering

Consider this example:

```uiua
3 6
⊃(+
| -
| ×
| ÷
)
```

Notice that even though [divide](/docs/divide) is on the last line of the pack, its result (`2`) is _under_ the results of all the other functions. This is because the collapsed version of this code looks like this:

```uiua
⊃(+|-|×|÷) 3 6
```

Those need to do the same thing for consistency reasons, but the first example seems backwards! The function that is further down in the actual source runs first, so to read in execution order, we have to read from the bottom up.

To solve this, we can prefix the function pack with a `↓` symbol, which formats from `|,`. See how it changes the flow of the pack:

```uiua
# Experimental!
3 6
⊃↓(
  +
| -
| ×
| ÷
)
```

Now the result of `÷` is at the top of the stack! Each function in the pack lines up with its result in the output.

Note that collapsing this code actually changes its behavior.

```uiua
# Experimental!
⊃↓(+|-|×|÷) 3 6
```

This is because a pack with a `↓` ignores syntax tree ordering and only considers the layout of the code in the actual source.

This kind of function pack is said to be _lexically ordered_.

The lexical ordering symbol `↓` can also be used on stack array notation to make the lines run in the normal top-down order instead of bottom-up.

```uiua
# Experimental!
[1 2
 3 4]
```

```uiua
# Experimental!
↓[1 2
  3 4]
```

## [fold](/docs/fold) Function Packs

Using [fold](/docs/fold) with a function pack of 2 functions acts like a cross between [fold](/docs/fold) and [do](/docs/do).

The second function is a condition check. If it returns false, iteration ends early.

This simple example folds while the number is `<` `10`. Note that in most cases, it is likely faster to simply filter the array first and do a [reduce](/docs/reduce)

```uiua
# Experimental!
∧(+|<10) ⊙0 [1 2 3 10 4 5]
```

This example folds while the _sum_ is `<` `10`. The only other way to do this is with [do](/docs/do) with manual accumulation.

```uiua
# Experimental!
∧(+|<⋅10) ⊙0 [1 2 3 10 4 5]
```

## [derivative](/docs/derivative) and [integral](/docs/integral)

These modifiers transform a mathematical expression.

Currently, only polynomials are supported.

```uiua
# Experimental!
∂˙× 5                 # x² → 2x
∂√ 1/9                  # √x → 1/(2√x)
∂(-4+⊃(ⁿ2|×¯2)) [0 1 2] # x² - 2x - 4  →  2x² - 2x
```

```uiua
# Experimental!
∫˙× 3   # x² → x³/3
∫√ 1      # √x → (2x^1.5)/3
∫(+5×2) 2 # 2x + 5  →  x² + 5x
```

## Geometric Algebra

Arrays have an experimental scalar type: [multivector]()s. Multivectors are the primary objects operated on in [Geometric Algebra](https://en.wikipedia.org/wiki/Geometric_algebra).

Geometric Algebra unifies many useful mathematical concepts, including complex numbers, quaternions, and linear transformations. This page does not go into detail on all the ins and outs of the topic. [This video](https://youtu.be/60z_hpEAtD8) is a great introduction to Geometric Algebra.

Because multivectors are a superset of complex numbers, in Uiua, they have the same [type]() and are fully compatible.

### Using Multivectors

While Geometric Algebra has many applications, the most obvious and common use is in representing and manipulation geometric objects. As a motivating example we will start by simply rotating a square.

Vectors are a core objects in most geometric algebra spaces, so we will represent the square as a list of coordinates of points that lie on its boundary. We'll start with a simple list of points from `¯1` to `1`. The `wrench` idiom `-⊸¬` maps a range from `[0, 1]` to `[¯1, 1]`.

```uiua
-⊸¬ ÷⟜⇡₀ 4
```

These are points along a 1-dimensional square, but we need 2 dimensions. To increase the number of dimensions, we start by [join]()ing every number with `¯1` and `1`.

```uiua
-⊸¬ ÷⟜⇡₀ 4
♭₂⊞⊂¯1_1
```

This gives us coordinates along the the top and bottom of the square. Then, we simply [join]() the same list with the rows [reverse]()d to get points for the sides. We [deduplicate]() to remove duplicate corner points.

```uiua
-⊸¬ ÷⟜⇡₀ 4
◴⊂⟜≡⇌♭₂⊞⊂¯1_1
```

To render these points, we can normalize them to positive integer positions and then use [un]() [where]() to draw the points.

```uiua
-⊸¬ ÷⟜⇡₀ 4
◴⊂⟜≡⇌♭₂⊞⊂¯1_1
°⊚⁅×30⧋-⊸/↧
```

Now that we have our list of points, we can convert it into a list of multivectors using [multivector](). Because the last axis of the coordinate list is [length]() 2, the multivectors will be 2D vectors.

```uiua
# Experimental!
-⊸¬ ÷⟜⇡₀ 4
𝕍 ◴⊂⟜≡⇌♭₂⊞⊂¯1_1
```

`e₁` and `e₂` are length-1 multivector equivalent to our 2D X and Y axes In geometric. Multivectors are usually shown as above, as a sum of its *blades*. A blade is a coefficient times a *basis*. `e₁` and `e₂` are vector bases.

The rotation will look cool as an animation, so we'll generate a list of angles to rotate by. A square rotated 90° looks the same as an unrotated square, so we only need to generate angles up to a quarter-turn instead of a full one, and the animation will still look smooth. In Uiua, `π/2` is [eta]().

```uiua
×η÷⟜⇡8
```

In geometric algebra, rotations are also represented by multivectors. The formula for a multivector that represents a rotation by angle `θ` is `e^(θ/2 * axis)`. In 2D, we only have 1 axis of rotation, and it is also represented by a multivector, in this case, the *bivector* `e₁₂`, which we can write as a [blade literal](#blade-literals).

```uiua
# Experimental!
ₑ ×e₁₂÷2 ×η÷⟜⇡8
```

A multivector used to rotate things is called a *rotor*. To apply a rotor to another multivector, we use a formula often called the *sandwich product*, which Uiua has an alias for: `sandwi`/`sandwich`.

We want to apply every rotation to every point, so we'll use [table]()`(sandwi)`.

```uiua
# Experimental!
-⊸¬ ÷⟜⇡₀ 4
𝕍 ◴⊂⟜≡⇌♭₂⊞⊂¯1_1
ₑ×e₁₂÷2×η÷⟜⇡8
⊞(×⊃¯⌟˜×)
```

There are our rotated points! All that's left to do it render them.

To convert from multivectors back to numbers, we use [un]() [multivector](). This specifically extracts only the *grade-1 coefficients* of the multivector. In geometric algebra, a *grade* is all the blades that have the same number of dimenions. The grade-0 blade is a scalar, the grade-1 blades are vectors, the grade-2 blades are bivectors, and so on.

```uiua
# Experimental!
-⊸¬ ÷⟜⇡₀ 2
𝕍 ◴⊂⟜≡⇌♭₂⊞⊂¯1_1
ₑ×e₁₂÷2×η÷⟜⇡8
⊞(×⊃¯⌟˜×)
°𝕍
```

We will then normalize the numbers to be all positive, scale them to nice integer sizes, and then render each row with [un]() [where]().

```uiua
# Experimental!
-⊸¬ ÷⟜⇡₀ 8
𝕍 ◴⊂⟜≡⇌♭₂⊞⊂¯1_1
ₑ×e₁₂÷2×η÷⟜⇡30
⊞(×⊃¯⌟˜×)
⬚0≡°⊚ ⁅×30 ⧋-/↧⊸♭₂ °𝕍
```

### Projective Geometric Algebra

Rotating a square is cool, but we actually could have done this animation even more easily using just [complex]() numbers! However, geometric algebra's strength comes in its ability to work with more than 2 dimenions. In Uiua, multivectors may have up to 10 dimensions!

To make this example more interesting, let's rotate a cube instead of a square! First, we'll modify the generation of our square points to add an extra dimension using [repeat](). The number of points has been reduced here so that the output doesn't look too long, but we'll increase it again later.

```uiua
# Experimental!
-⊸¬ ÷⟜⇡₀ 2
𝕍 ⍥(◴⊂⟜≡⇌♭₂⊞⊂¯1_1)2
```

Notice that there are now `e₃` blades.

We still want to rotate the points around an axis. In 3D, there are now 3 axes of rotation, but we'll still stick with `e₁₂` for now, which is rotation in the XY plane/about the Z axis. We'll use the exact same rotation code from our 2D example.

```uiua
# Experimental!
-⊸¬ ÷⟜⇡₀ 1
𝕍 ⍥(◴⊂⟜≡⇌♭₂⊞⊂¯1_1)2
ₑ×e₁₂÷2×η÷⟜⇡8
⊞(×⊃¯⌟˜×)
```

And that's our rotated points. But now we have a problem. While in 2D, we could trivially convert those points to an array to be rendered on the screen, but because our points are 3D now, we have to somehow convert them to 2D so they can be rendered.

This is where *Projective Geometric Algebra* comes in. It is a geometric algebra "flavor" with slightly different rules and representations. [This video](https://youtu.be/0i3ocLhbxJ4) is a great introduction to the topic, but we'll cover the concepts that apply to our problem here.

To convert our "vanilla" geometric algebra (VGA) multivector into projective geometric algebra (PGA) vectors, we can [add]() the vector `e₀`, which is a special PGA unit vector that squares to `0`.

```uiua
# Experimental!
-⊸¬ ÷⟜⇡₀ 2
𝕍 ⍥(◴⊂⟜≡⇌♭₂⊞⊂¯1_1)2
ₑ×e₁₂÷2×η÷⟜⇡8
⊞(×⊃¯⌟˜×)
+e₀
```

In 3D PGA, points are actually represented by trivectors, a multivector made only of grade-3 blades. We can do this conversion easily by getting the *dual*, which in Uiua has alias `dual`.

```uiua
# Experimental!
-⊸¬ ÷⟜⇡₀ 2
𝕍 ⍥(◴⊂⟜≡⇌♭₂⊞⊂¯1_1)2
ₑ×e₁₂÷2×η÷⟜⇡8
⊞(×⊃¯⌟˜×)
¯₄+e₀
```

Now that we have our PGA points, we need to simulate a camera to be able to render them in 2D. We'll place our camera at the point `(-4, 0, 0)`. The point can be constructed in a similar way as before.

```uiua
# Experimental!
¯₄+e₀𝕍[¯4 0 0]
```

We can then construct multivectors representing lines from each cube point to the camera point. This operation is sometimes called the *join*. In PGA, it is done with the *regressive product* `⍜∩¯₄⨱`, with Uiua alias `regr`.

```uiua
# Experimental!
-⊸¬ ÷⟜⇡₀ 2
𝕍 ⍥(◴⊂⟜≡⇌♭₂⊞⊂¯1_1)2
ₑ×e₁₂÷2×η÷⟜⇡8
⊞(×⊃¯⌟˜×)
¯₄+e₀
⍜∩¯₄⨱ ¯₄+e₀𝕍[¯4 0 0]
```

Now that we have our lines running from cube points to the camera, we can find the intersection of those lines with a [frustum plane](https://en.wikipedia.org/wiki/Viewing_frustum), the plane that our "screen" would be in. In PGA, planes are actually just vectors. We'll use the plane normal to the X axis at `X = ¯2`. Here, `𝕍[1 0 0]` gives us the plane going through the origin, and `+2e₀` moves it into place.

```uiua
# Experimental!
+2e₀𝕍[1 0 0]
```

Intersections in PGA are calculated simply using the [outer product]().

```uiua
# Experimental!
-⊸¬ ÷⟜⇡₀ 2
𝕍 ⍥(◴⊂⟜≡⇌♭₂⊞⊂¯1_1)2
ₑ×e₁₂÷2×η÷⟜⇡8
⊞(×⊃¯⌟˜×)
¯₄+e₀
⍜∩¯₄⨱ ¯₄+e₀𝕍[¯4 0 0]
⨱ +2e₀𝕍[1 0 0]
```

Now, we will use [sign]() to normalize accumulated magnitude, re-`dual` the points to convert from bivectors to vectors, and [un]() [multivector]() to get back to numbers.

```uiua
# Experimental!
-⊸¬ ÷⟜⇡₀ 1
𝕍 ⍥(◴⊂⟜≡⇌♭₂⊞⊂¯1_1)2
ₑ×e₁₂÷2×η÷⟜⇡8
⊞(×⊃¯⌟˜×)
¯₄+e₀
⍜∩¯₄⨱ ¯₄+e₀𝕍[¯4 0 0]
⨱ +2e₀𝕍[1 0 0]
°𝕍¯₄±
```

The first number in each vector is `1` (from normalized `e₀`). The second number in every vector is the same, because it's the dimension that was projected onto our X-axis plane. These are both unnecessary now, so we will [drop]() them.

```uiua
# Experimental!
-⊸¬ ÷⟜⇡₀ 1
𝕍 ⍥(◴⊂⟜≡⇌♭₂⊞⊂¯1_1)2
ₑ×e₁₂÷2×η÷⟜⇡8
⊞(×⊃¯⌟˜×)
¯₄+e₀
⍜∩¯₄⨱ ¯₄+e₀𝕍[¯4 0 0]
⨱ +2e₀𝕍[1 0 0]
↘0_0_2 °𝕍¯₄±
```

Finally, we'll use similar rendering code as before, while also increasing the number of points and frames. We use [transpose]() on the rendered frames so that the rotation look as we would expect. Here is the final code including comments:

```uiua
# Experimental!
-⊸¬ ÷⟜⇡₀ 20           # Edge points
𝕍 ⍥(◴⊂⟜≡⇌♭₂⊞⊂¯1_1)2   # Cube points
ₑ×e₁₂÷2×η÷⟜⇡30        # Rotors
⊞(×⊃¯⌟˜×)             # Rotate points
¯₄+e₀                 # Convert to PGA
⍜∩¯₄⨱ ¯₄+e₀𝕍[¯4 0 0]  # Lines from points to camera
⨱ +2e₀𝕍[1 0 0]        # Project to frustum plane
↘0_0_2 °𝕍¯₄±          # Convert back to numbers
⬚0≡(⍉°⊚) ⁅×50 ⧋-/↧⊸♭₂ # Render
```

What if we swapped out `e₁₂` for other bivectors?

```uiua
# Experimental!
-⊸¬ ÷⟜⇡₀ 20         # Edge points
𝕍 ⍥(◴⊂⟜≡⇌♭₂⊞⊂¯1_1)2 # Cube points
[e₁₂ e₃₁ e₂₃]
/≡₁⊂ ⬚0≡⌟(
  ₑ× ÷2×η÷⟜⇡30          # Rotors
  ⊞(×⊃¯⌟˜×)             # Rotate points
  ¯₄+e₀                 # Convert to PGA
  ⍜∩¯₄⨱ ¯₄+e₀𝕍[¯4 0 0]  # Lines from points to camera
  ⨱ +2e₀𝕍[1 0 0]        # Project to frustum plane
  ↘0_0_2 °𝕍¯₄±          # Convert back to numbers
  ⬚0≡(⍉°⊚) ⁅×50 ⧋-/↧⊸♭₂ # Render
)
```

What if we used a sum of different bivectors? Here we use [sign]() to normalize the rotation.

```uiua
# Experimental!
-⊸¬ ÷⟜⇡₀ 20                    # Edge points
𝕍 ⍥(◴⊂⟜≡⇌♭₂⊞⊂¯1_1)2            # Cube points
ₑ ×±/+[e₁₂ 2e₃₁ e₂₃] ÷2×τ÷⟜⇡30 # Rotors
⊞(×⊃¯⌟˜×)                      # Rotate points
¯₄+e₀                          # Convert to PGA
⍜∩¯₄⨱ ¯₄+e₀𝕍[¯4 0 0]           # Lines from points to camera
⨱ +2e₀𝕍[1 0 0]                 # Project to frustum plane
↘0_0_2 °𝕍¯₄±                   # Convert back to numbers
⬚0≡(⍉°⊚) ⁅×30 ⧋-/↧⊸♭₂          # Render
```

Without much additional effort, we can even rotate a tesseract, the 4D analogue to a cube! All it requires is an additional projection step from 4D to 3D.

```uiua
# Experimental!
-⊸¬ ÷⟜⇡₀ 10            # Edge points
𝕍 ⍥(◴⊂⟜≡⇌♭₂⊞⊂¯1_1)3    # Cube points
ₑ×¯e₁₂÷2×η÷⟜⇡20        # Rotors
⊞(×⊃¯⌟˜×)              # Rotate points
¯₄+e₀                  # Convert to PGA
⍜∩¯₄⨱ ¯₄+e₀𝕍[¯4 0 0 0] # Lines from points to camera
⨱ +2e₀𝕍[1 0 0 0]       # Project to frustum space
¯₄+e₀𝕍 ↘0_0_2°𝕍¯₄±     # Shift to 3D
⍜∩¯₄⨱ ¯₄+e₀𝕍[¯4 ¯3 ¯2] # Lines from points to camera
⨱ +2e₀𝕍[1 0 0]         # Project to frustum plane
↘0_0_2 °𝕍¯₄±           # Convert back to numbers
⬚0≡(⍉°⊚) ⁅×100 ⧋-/↧⊸♭₂ # Render
```

### Autodifferentiation

0-dimensional PGA vectors, aka the [dual numbers](https://en.wikipedia.org/wiki/Dual_number) can be used to automatically calculate the derivative of a function. They consist of a scalar plus some multiple of a special constant usually called `ε`. `ε`'s core property is that it squares to `0`, which is exactly what PGA basis vector `e₀` does.

Consider this function `F` which calculates `F(x) = x³ - 2x² + 5x`. Its derivative `F′` calculates `F(x) = 3x² - 4x + 5`.

```uiua
# Experimental!
F  ← ++⊃(ⁿ3|×¯2ⁿ2|×5)
F′ ← ++⊃(×3ⁿ2|×¯4|5)
```

The key equation that makes autodifferentiation possible is that `F(x+ε) = F(x) + F′(x)ε`. This means that by simply adding `e₀` (our `ε`), to some input values, calling the function, and then extracting the vector coefficients, we can find the values at x of the derivative function `F′` without actually having to figure out the derivative ourself. Notice that the result is the same as our hand-written derivative function!

```uiua
# Experimental!
F  ← ++⊃(ⁿ3|×¯2ⁿ2|×5)
F′ ← ++⊃(×3ⁿ2|×¯4|5)

F′ ⇡10
♭°𝕍 F +e₀ ⇡10
```

### GA Reference

Here is a quick reference table how various Uiua operators work on multivectors:

| Primitive                 | GA Functionality         |
| ------------------------- | ------------------------ |
| [multivector]()           | Create multivector       |
| [multiply]()              | Geometric Product        |
| [divide]()                | Scalar division          |
| [add]()                   | Multivector addition     |
| [subtract]()              | Multivector subtraction  |
| [negate]()                | Negate multivector       |
| [reciprocal]()            | Invert multivector       |
| [absolute value]()        | Multivector magnitude    |
| [sign]()                  | Normalize multivector    |
| [exponential]()           | Exponentiate multivector |
| [un]() [exponential]()    | Multivector natural log  |
| [power]()                 | Multivector power        |
| [negate]()`⌟`             | Reverse (`conj`)         |
| [negate]()`⌞`             | Negative reverse         |
| [negate]()`₄`             | Dual (`dual`)            |
| [negate]()`₋₄`            | Antidual                 |
| [outer product]()         | Outer product            |
| [inner product]()         | Inner product            |
| [inner product]()`⌞`      | Left contraction         |
| [inner product]()`⌟`      | Right contraction        |
| [un]() [reduce]() [add]() | Grade decomposition      |

In general, all product operators on multivectors are not commutative, meaning the order of the operands matters. Uiua uses a convention where an operation like `AB` or `A∧B` in normal mathematical notation becomes `×B A` or `⨱B A`, with the "right" argument as the first. This is in line with many other Uiua operators.

### Blade Literals

Multivector blade literals can be written with an optional sign and magnitude number before the letter `e` followed by subscripts numbers indicating the bases.

```uiua
# Experimental!
e₂ 4e₁₂ 3e₃₁ ¯e₀ e₁₂₃₄
```

If the blades are not in their canonical order, they will be automatically reordered by the formatter, changing the sign or cancelling out if necessary.

```uiua
# Experimental!
e,321  4e,13  5e,120 # Try formatting!
e,00  10e,121  5e,112323
```

### Basis Order Convention

It is common among users of GA to order the 3D bivector blade that is the product of `e₁` `e₃` as `e₃₁` instead of `e₁₃`. This also applies to the 2D PGA bivector `e₂₀`. This is nice when taking the dual of a 3D vector, because it results in matching signs for the resulting bivectors. It also makes the bivectors form a nice cycle.

```uiua
# Experimental!
[⊸¯₄] 𝕍[1 2 3]
```

In more then 3 dimensions, no such cycle exists, so all bivectors are ordered normally. When a multivector that requires 4 or more dimensions combines with a 3D multivector, the sign of that blade is flipped to account for this.

```uiua
# Experimental!
+ e₄ 2e₃₁
```

### PGA Cheatsheet

For first argument A and second argument B:
| Operation                    | Code                |
| ---------------------------- | ------------------- |
| Project A onto B             | `×⤙⨰`               |
| Project B onto A             | `×⟜˜⨰`              |
| Reflect B across A           | `×⟜˜×`              |
| Intersection of A and B      | [outer product]()   |
| Smallest superset of A and B | `⍜∩¯₄⨱` (`regr`)    |
| Apply rotor A to B           | `×⊃¯⌟˜×` (`sandwi`) |
