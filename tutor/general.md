# Things to look for in any exercise

These are things to check, not a checklist to finish. The goal is a Haskell
course, not a testing course, so pick the one or two that matter most for the
exercise at hand and let the rest go.

- **Does the expected value in a test use the same method as the code under
  test?** If so, a bug in that method appears on both sides and the test can't
  catch it. Ask what computes the expected value, and whether that could be
  wrong in the same way.
- **Could the test fail?** Ask the student to break the implementation on
  purpose, then check which assertion notices. A property that passes against a
  broken implementation isn't testing anything.
- **Is an assertion a tautology?** Look for comparisons where both sides come
  from the same value, such as comparing a list with itself.
- **Does the generator produce the interesting cases?** Ask what inputs it
  never produces (empty lists, ties, values near the limits of a type) and
  whether ranges that grow with test size reach the extremes.
- **Does the test check too little?** A property like "the result is sorted"
  or "the result is a palindrome" can be satisfied by a function that returns
  an empty list. Ask what else must be true of the result relative to the
  input.
