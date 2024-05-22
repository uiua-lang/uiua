# Images and GIFs

Uiua has built-in support for generating images and GIFs.

## Images

Creating an image is as simple as creating an array of pixel data.

To start, we can create a list of numbers from 0 to 1 by dividing a [range]() by its length.

```uiua
÷⟜⇡10
```

If we make the list a bit bigger and [table]() it with itself, we can form a square array of numbers.

Let's see what that looks like with different functions used in the [table]().

```uiua
˙⊞< ÷⟜⇡100
```

```uiua
˙⊞× ÷⟜⇡100
```

```uiua
˙⊞◿ ÷⟜⇡100
```

We can use a bit of math(s) to make more interesting patterns. Here, we use a [dip]() and [identity]() in the [table]() to turn each list into its own image. See what happens if you remove [less than]().

```uiua
< ⊞⊙∘ ⊃(-1/2|×0.2∿×τ) ÷⟜⇡100
```

So far, these images have all been rank-2 arrays of grayscale pixel data, but rank-3 arrays allow for multiple color channels!

The last axis is always the colors. In this example, we create an array with [shape]() `[100 100 2]`. Because there are only 2 color channels, the image will be interpreted as grayscale with an alpha channel.

```uiua
˙⊞⊟ ÷⟜⇡100
```

With 3 or 4 color channels, you can create full-color images.

```uiua
˙⊞(⊂˙⊂) ÷⟜⇡100 # RGB
```

```uiua
˙⊞(˙⊂⊂) ÷⟜⇡100 # RGBA
```

In the examples above, the image array is constructed in such a way that the color channels are already the last axis. To create an image by combining color channels, it may be necessary to use [transpose]().

```uiua
< ⊞⊙∘ ⊃(-0.4|×0.2∿×τ) ÷⟜⇡100
[⊸⍉⊸⇌]
⟜△ # Not a valid image shape
⍉
⊸△ # Valid image shape
```

Of course, images need not be square.

```uiua
⊞< ⊙(+1/2÷3∿×τ) ∩(÷100⇡) 100 300
```

The `Logo` constant is a quick way to get the Uiua logo as an image.

```uiua
Logo
```

The [keep]() function can be used to scale an image vertically. [≡]()[▽]() scales it horizontally. Non-integer scales are allowed.

```uiua
▽ 0.5 Logo
```

```uiua
≡▽ 2 Logo
```

Subscripted [keep]() scales multiple dimensions by the same amount.

```uiua
▽₂ 0.7 Logo
```

## GIFs

To create a GIF, simply create an array where every row is an image.

Here, we define a function that takes a frame parameter and generates an image, then evaluate it for each value in a range.

```uiua
F ← <˙⊞× ÷⟜⇡100 ÷2+1∿×τ
≡F ÷⟜⇡30
```

## System Functions

If you use the native interpreter, arrays will not be automatically converted into images or GIFs like they are on the website. To generate them, you must explicitly call certain system functions.

You can find lists of [image](/docs/image) and [GIF](/docs/gif) system functions on the main docs page.

One system function that is particularly useful on the website is [&gifs](), which lets you set the framerate of a GIF.

```uiua
÷2+1∿×τ÷⟜⇡30
≡(⍉[˙(⍉⊙⊙∘)]⊞× ⟜(+∿) ÷⟜⇡80)
&gifs 30
```
