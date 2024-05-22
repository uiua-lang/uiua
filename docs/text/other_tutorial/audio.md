# Audio Output

Uiua has a built-in support for audio output.

## Basic Synthesis

In the online editor, you need only make an array that looks like audio samples.

Audio samples must be either a rank 1 where each element is a sample or a rank 2 array where each row is a multi-channel sample.

The samples must be between `-1` and `1`. We use the [&asr]() system function to get the sample rate of the audio output.

For a minimal example, here is a simple 1 second sawtooth wave:

```uiua
÷2 ◿1×220 ÷⟜⇡&asr
```

First, we make a range of numbers from 0 to 1 by getting the [range]() up to the sample rate and dividing it by that much. This array represents the time at each sample.

Then, we multiply the time by 220, the frequency of an A3 note, and take the [modulo]()1 of that. This gives us a nice pure sawtooth wave.

Finally, the wave is a little loud on its own, so we [divide]() it by 2.

For longer time arrays, [multiply]() the number of samples by the number of seconds you want before calling [range]() but inside [on]().

```uiua
÷2◿1×220÷⟜(⇡×3)&asr
```

If you [multiply]() by a non-integer, you may need to use [round]() to prevent an error.

```uiua
÷2◿1×220÷⟜(⇡⁅×0.5)&asr
```

## Notes

My favorite way to make multiple notes is to [table]() different frequencies with the time array.

Then, if you want a chord, you can use [/]()[+]() to add them together.

If you want sequence instead, you can use [/]()[⊂]().

You can calculate freqencies `f` that are a certain number of half-steps `n` from another with the formula `f×2^(n/12)` which can be written in Uiua as[×]()`f`[˜]()[ⁿ]()`2`[÷]()`12 n`.

In this example, we make both a chord and a sequence from the same notes. We use [∿]()[×]()[τ]() to make a sine wave instead of a saw wave.

```uiua
f ← ×220˜ⁿ2÷12 [0 4 7]
s ← ∿×τ⊞×f ÷⟜⇡&asr
÷⧻f/+s
÷⧻f/⊂s
```

## Native Audio

If running code in the native Uiua interpreter, arrays will not be automatically turned into audio.

Instead, you must use the [&ap]() system function to play it.

[&ap]() should work fine on the website as well, but it is not necessary.

```uiua
&ap ÷2×(¬◿1×4)⟜(±∿×τ×55)÷⟜(⇡×2) &asr
```

## Encoding Audio

You can encode an array of audio samples into a byte array using the [audio]() function. It requires a format and a sample rate. Currently, only the `wav` format is supported.

You can use [un]()[audio]() to decode audio.

```uiua
÷2 ◿1×220 ÷⟜⇡&asr # Some audio
audio "wav" &asr
⊸{°audio}
```
