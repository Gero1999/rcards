# Four-player Hearts

Hearts is an individual game for four seats. Seats act clockwise in the
order 1, 2, 3, 4, then 1 again. Deal one full French pack without jokers,
one card per seat at a time, starting at seat 1. Each seat starts with
13 cards. Aces rank high.

## Pass and play

After dealing and before play, each player selects exactly three different
cards to pass.
Passing cycles left (next clockwise seat), right (previous seat), across
(opposite seat), and hold (no pass). The picks are entered in seat order
starting with seat 1. The transfer happens together after all four picks.
Only the giver and recipient see those cards in their hands.

The player holding the two of clubs after passing leads it on the first
trick. Players then follow the suit led when possible. A player short of
that suit may discard another suit, with one first-trick exception. If they
can discard a card worth no points, they may not discard a heart or the queen
of spades on that first trick.

The highest card in the suit led wins the trick and leads the next one.
There is no trump suit. A player may lead a heart only after a heart has
been played or if their remaining hand contains only hearts. The queen of
spades does not break hearts.

## Scoring and completion

A deal ends after 13 tricks. Hearts count one point each and the queen of
spades counts 13. Only the player who won a trick gets its points. If one
player takes all 26 points, they shoot the moon: they receive zero points
and each opponent receives 26. The deal adds these adjusted points to the
match totals.

The match ends after a deal takes any player to the target (100 by default).
The lowest total wins, with tied lowest players sharing the win. Otherwise
the next deal keeps the scores and advances the passing direction.

This profile has four individual players, a configurable positive
whole-number target, and no variants such as the jack of diamonds bonus,
subtracting points for a moon, partnerships, or a tie-breaking deal.

## References

[Pagat's Hearts rules](https://www.pagat.com/reverse/hearts.html) are a
reference for comparison. Their text was unavailable during development.
The first-trick fallback and shared-win policy above specify the edge cases
for this implementation.
