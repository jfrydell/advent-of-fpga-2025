# Advent of FPGA 2025

## Building and Running

This project uses the Oxcaml version of Hardcaml (specifically v0.18~preview.130.83+317).
A new `opam switch` with the required compiler and dependencies can be installed with.

```
opam switch create . 5.2.0+ox --repos ox=git+https://github.com/oxcaml/opam-repository.git,default
```

Puzzle descriptions and inputs have been omitted in accordance with https://adventofcode.com/2025/about.
They can be seen at the [Advent of Code website](https://adventofcode.com/2025/).

To simulate a design on an input file, run

```
dune exec advent-of-fpga-2025 <DAY> <INPUTFILE>
```

This prints the output for part 1 and 2, as well as the number of cycles taken to compute the results.

All designs accept input one ASCII character at a time with a ready/valid handshake (though come to think of it, I never tested wiggling valid), and assume the input file is NULL-terminated.
A `result_valid` flag is asserted once the result has been computed.

I haven't bothered to test the designs for anything besides my input from the Advent of Code website,let alone documenting preconditions on the input or adding overflow checks or anything.
Most design parameters could be changed fairly easily to accomodate different inputs, though (so I guess if it doesn't work try doubling all the constants?).

## Designs

### Day 1

As each rotation streams in, we separately extract the last two digits and the rest of the number.
We track the current position of the dial and update it based on the last 2 digits, wrapping to within [0,100) on overflow.
As we rotate, we track how many times we pass through or hit zero, incrementing the former based on the number of full rotations as well.

This design can take in input at line rate, and the result is ready the cycle after input completes.

### Day 2

Most of the logic is in a [Sum_invalid_before] module computing the sum of the invalid IDs made up
a statically given number of repeated 'repetends' assuming the streamed-in number has a statically
given number of digits. By instantiating one for every digit count up to a max of 16, we can get
this sum for any input number. To find the sum of invalid IDs in an interval, we subtract the sum
for the left endpoint from that for the right (taking care to handle endpoints correctly).

We set the number of repeats to 2 to for part 1, and for part 2, counting any number of repeats
exactly once involves multiplying the number for each repeat count by some constant (e.g. 6 repeats
is multiplied by -1 to cancel out the double counting for 2 and 3). (Conveniently, this constant is
always either 1, -1, or 0, presumably by connection to the Mobius inversion).

The [Sum_invalid_before] module works by reading in one repetend length (recall that each module
works for numbers with a given number of digits). This repetend gives the number of invalid IDs
before the input number, +/- 1 based on where the repeated repetend falls relative to the input.
We check this endpoint by cycling through the first repetend as the rest of the number streams in,
comparing digit by digit.

Given the number of invalid IDs before a point, we can construct the sum in three terms:
- The sum of the repetends with the same number of digits, using the sum-of-consecutive int formula, multiplied by
- The number of the form `100010001` (for repetend length 4, 12 digits) to account for repeating repetends, plus
- The sum of invalid IDs with fewer than the given number of digits, calculated statically for each module.

This design can take in input at line rate, and the result is ready the cycle after input completes.

### Day 3

The first digit of our max joltage is simply the largest digit in the list not in the last [n]
digits, where [n] is the number of digits in the joltage we are forming (2 or 12).
Thus, we can consider a sliding window of [n] digits and overwrite our best so far with the window
whenever the first digit of the window is greater than the best so far.

Similarly, for the second digit, we should greedily take any digit in the sliding window which
is greater than our best so far. We'll need to overwrite the remainder with the rest of the window,
but this is worth the increase in the higher-order digit. And the same applies for each subsequent
digit.

So, our algorithm just stores a best so far and a sliding window of digits as they stream in.
Each digit in the best so far is replaced with the one from the window if it or any higher digit
is less than the new one.

Then we just add per line.

(I wrote this solution before updating Hardcaml versions, so it's a bit ugly)

This design can take in input at line rate, and the result is ready the cycle after input completes.

### Day 4

For part 1, we build a 3x3 sliding window (buffering between rows in FIFOs) as the input arrives,
and consider a roll accessible if this window includes fewer than 5 rolls.
This is implemented in the [Remove_accessible] module, which also counts the number for part 1.

For part 2, we need to remove accessible rolls and continue with newly-accessible ones. To support
this, [Remove_accessible] outputs a new stream with accessible rolls removed. By feeding the stream
through this process multiple times until no more rolls are removed, we find the answer to part 2.

To make this work somewhat-efficiently, we pipeline multiple stages of [Remove_accessible], so we
can remove a new 'layer' of rolls at a throughput of the row length. The output of the final stage
goes to a FIFO, and after the last cell of input is read, we feed the output of the FIFO back in.

Every number of cycles equal to the size of the input, we check if the number of rolls has changed,
signalling that the result is valid if it hasn't. We could do better here on latency, but it's fine.

Things work out shockingly nicely around dealing with newlines and stuff. We count newlines as
non-rolls and pass them through the pipeline in the same way, and even allow later stages of the
pipeline to fill with bogus empty cells while we wait for the input to get there. To make rows line
up, all we need is to start emptying all of our row FIFOs when we see our first newline. Everything
moves forward in lockstep when a valid byte is received (or read from the loopback FIFO), so our
row buffers always have exactly one row's worth of data, plus a newline, to make everything line up.

This design can take in input at line rate, but the result for part 2 isn't ready until later.

### Day 5

This was the first of 3 problems which use the [Fold_engine] component described below.
We store an array of all intervals, and for part 1 just check each ingredient against all
intervals. The [Fold_engine] pipelines this, storing the array in small stages. Each ingredient
streams through the stages, looping through all intervals in each stage, so each stage can process
one element at a time for 64 at once.

For part 2, we also have each interval pass through the [Fold_engine] stages before being added.
As it iterates through the existing intervals, it absorbs any intervals that overlap with it,
replacing them with empty ones. Then, as an ingredient streams through for part 1, it sums the size
of all remaining intervals to determine the answer to part 2.

Most of the heavy lifting here is done by [Fold_engine], allowing us to pipeline the iteration over
all intervals. If I ever bothered to extend the [Fold_engine] to support mid-array insertions, we
could do even better by maintaining sorted order, only iterating through the stage the interval
matches. This would let us maintain very high throughput while increasing the elements per stage.
But oh well, December is only so long.

### Day 6

For part 1, we store an accumulated sum and product for each problem. When we read a number in,
we add/multiply it with the value in each memory for that column, and increment the column counter
(which resets at a newline). Once we get to an operation (`+` or `*`), we take the accumulator
from the corresponding memory and add it to the grand total. Since we only have to update the
accumulator by the time we get the next row, we are free to pipeline the multiply (but I was too
lazy to add backpressure, so it will fail for very narrow inputs).

For part 2, we use the same [accumulating_memory] structure to store the number in each 1-character
column of the input. When we see a digit, we multiply the current value for that column by 10 and
add the new digit. As we iterate over columns in the last row, we accumulate the sum and product of
the numbers in each column (detecting column gaps with 0s, so we'll fail if there's a 0 input) and
add the correct one based on which symbol we see.

This design can take in input at line rate, and the result is ready the cycle after input completes.
However, part 2 doing a 64-bit multiply in a single cycle is...optimistic (really ought to pipeline
and lower [ready] during that last row).

### Day 7

We calculate how many paths exist to each point as the diagram streams in. This requires a 3-wide
window of the previous row's path counts and the current rows splitters. We store the counts in a
FIFO read once we get to the next row, increment part 1's result when we see a splitter and a path
in the center of our 3-wide window, and sum all the paths at the end to obtain part 2.

This design can take in input at line rate, and the result is ready the cycle after input completes.

### Day 8

I only completed part 1 of this one.

We first need a way to calculate the distance between all pairs of junctions. To do this, we again
use the [Fold_engine] (specialized in the [Junction_engine] component), with each junction iterating
over all existing junctions before being added to the end. Each stage of the [Fold_engine] outputs
the squared distance between the junction passing through it and one of the junctions stored in its
memory.

Given these [Connection]s for each stage, we need to find the minimum 1000 to connect. To do this,
we feed them into another [Fold_engine] (in [Find_min_engine]) which replaces any larger-distance
connection in its stored array with a smaller-distance connection passing through (here is another
case where a sorted [Fold_engine] would be useful). As connections fold through the [Fold_engine],
any that are outside of the top 1000 will be output. This allows us to filter out any connections
which have higher distance than 1000 that we've seen already before passing through arbitration
logic and into the [Fold_engine]. This is essential for any kind of performance, as the connection
output by a stage of the original [Junction_engine] needs to be acknowledged for the stage to make
progress (tuning the size and number of stages of these [Fold_engines] would be interesting; I
didn't bother to do it).

Once we've processed all input junctions, calculating all pairwise distances, we read out the 1000
smallest stored in the [Find_min_engine]. These are passed back into the [Junction_engine], which
stores a union-find-like data structure linking the junctions into circuits. Specifically, each
junction has a parent, which is a node after it in the array which is in the same circuit. Each
circuit is a tree with links pointing from leaves upward towards a root. To join two junctions, we
essentially just merge the chains of links up to their respective roots as we iterate through the
[Junction_engine]. In hindsight, a traditional disjoint-set data structure may have been better, as
looping through all junctions to merge two chains is slower, even with the pipelining...

Anyway, once we join all junctions, we do one final pass through the [Junction_engine]. Each
junction stores the number of elements below it in its tree (reusing the [x] coordinate),
initialized to 1 while joining connections. By having each junction add its count to its parent
in order, the final pass sets each junction's count to its circuit size. Junctions with no parent
pass their count forward out of the [Junction_engine], allowing us to get the size of each circuit.
Multiplying the largest of these three gives the answer to part 1.

There's definitely a simpler way to do this problem, and faster ones as well, but this isn't
_obviously_ Pareto sub-optimal I think...

### Day 9

I again only completed part 1.

This was a very straightforward use of the [Fold_engine] to loop over all possible pairs of points.
Was pretty lazy at this point, not even unlinking [Fold_engine] ready from upstream input [ready],
so it's much slower than it should be.

## [Fold_engine] Design

Several problems involve folding many items across an array, or iterating through all pairs of
elements in an array. This [Fold_engine] component allows this to be done in a general, pipelined
way. Specifically, it takes in a [Computation] which describes how to fold some [Accum]ulator over
the [Element]s of an array. Each element of the array is combined with the current accumulator to
produce:
- A new accumulator to fold with the next element
- A new value for the element just read
- An element to add, if we're at the end of the array
- Some sidechannel output sent out of the [Fold_engine] for use elsewhere (e.g., the distance in day 8's [Junction_engine])

One could implement this by storing the entire array in a memory, folding each input [Accum] across
it. However, this would be slow. Alternatively, one could store each [Element] in a register,
allowing a new [Accum] to be processed every cycle (assuming the [Computation] takes only one
cycle). However, storing the array in registers is not scalable.

The [Fold_engine] combines these approaches, dividing the computation into pipelined [Stage]s, each
of which stores a chunk of the array in a memory. For example, if 512 elements are stored per stage,
we can process a new computation every cycle while efficiently using BRAMs.

