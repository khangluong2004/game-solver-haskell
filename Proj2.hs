-- Author: Luong An Khang (ID: 1301266)
-- This file provides the type and functions (as specified in module statement)
-- required to construct a 3-pitch guessing game and a reasonable automatic
-- guessing strategy.
{-|
    Game of Musician's rules are detailed in the given specs.
    To summary, there is a chord, containing 3 pitches that need to be
    guessed, each pitch has a note (A-G) and an octave (1-3).
    Pitches are unique and unordered.

    A "composer" picks the chord of 3 pitches. Then, a "performer" makes 
    a guess of that chord, receives a feedback (also refer to as "answer") 
    on (correct pitches, correct notes, correct octaves), then uses that
    to make a better second guess. Performer tries
    to minimize the number of guesses needed to guess the chord.

    For this program, the user is a composer, enters the chord to be
    guessed, then the algorithm plays as a "performer".

    This file defines the data structure and functions to 
    construct and run the game (Pitch, toPitch, feedback),
    and the implementation of an automated performer 
    (GameState, initialGuess, nextGuess) that aims to minimize
    the number of guesses/ play optimally (along with several helper
    functions).

    The main function is annotated as MAIN in their
    documentations, while the others are helper functions.

    The automatic guessing algorithm implemented examines all possible
    valid guesses (consistent with all previous feedbacks), and selects
    the guess g that'd lead to the smallest expected number of remaining
    guesses after g is guessed and its feedback is received, following the
    given hint:

    E[number of remain guesses] = sum {P(the guess'll remain) for each guess}
    = sum { P(Answer = a1) * number of guess leads 
    to a1, for all possible answer a1} if we group the guess by its answer, 
    as P(remain guess) = P(answer that leads to that guess) since the 
    remaining guess is solely determined by the current guess and its feedback
    where:
    P(Answer = a1) = (Number of valid guess leads to a1)/ Total number of 
        valid guesses.
    
    Detailed implementation is documented near relevant functions for better
    readability.
    Although StateMonad can be used for nextGuess, the required signature
    uses a tuple for simplicity, so that's respected.

    By testing the program on all 1330 possible targets, all
    target is guessed correctly at the end, with the following statistics:
    On my desktop (Windows 11, AMD Ryzen 9 9900X, -O2 compiled):
    Avg number of guess: 4.208270676691729
    Avg score per test case (out of 1.25):  1.5655097565341927
    Avg time per test case (in s):  0.03857326220749016
    Probability having score less than 50 for 40 random target:  0
    (Tested by running the sampling of 40 targets 100,000 times to obtain
    the empirical distributions approximating the theoretical distribution)
-}


module Proj2 (Pitch, GameState, toPitch,
              feedback, initialGuess, nextGuess) where
import qualified Data.Set as Set
import Data.Char
import Data.List
import Data.Ord

-- * DATA STRUCTURE (and its PARSER) FOR THE GAME

-- | MAIN: Pitch contains a note and an octave, both are enum type. 
-- Eq are derived with the default implementation. Although there is 
-- no natural ordering, Ord is derived for subsequent algorithm to sort
-- and group the same pitch in an array efficiently.
data Pitch = Pitch Note Octave
    deriving (Eq, Ord)

-- | Show is derived and customized, showing the note following by an octave
-- when shown/printed
instance Show Pitch where
    show (Pitch note oct) = show note ++ show oct

-- | Note is the enums for note, representing notes from A to G.
-- The printed value is the same as the enum value, so Show can be derived
-- directly.
data Note = A | B | C | D | E | F | G
    deriving (Show, Eq, Ord, Enum)

-- | Octave is the enums for octave, from 1 to 3.
data Octave = One | Two | Three
    deriving (Eq, Ord, Enum)

-- | Show is customized to show the digit character when printed
instance Show Octave where
    show One = "1"
    show Two = "2"
    show Three = "3"

-- | Guess is a type alias for a guess, which is a tuple of 3 pitches
-- internally. Guess is also represented as a list as required by the specs,
-- although more inefficient.
type Guess = (Pitch, Pitch, Pitch)

-- | MAIN: GameState is the new data type/structure to store the state of the
-- game useful for the automatic guessing. In this case, it stores the set of 
-- possible guesses, consistent with previous feedbacks. 
-- The guess is stored as tuple instead of list, for
-- efficiency and built-in ordering/comparator. Set is used for efficient 
-- removal.
newtype GameState = GameState (Set.Set Guess)

-- | MAIN: toPitch takes in a string, and convert
-- it to a Pitch if valid/possible
toPitch :: String -> Maybe Pitch
toPitch pitch
    | length pitch /= 2 = Nothing
    | otherwise = do
        note <- toNote (head pitch)
        let octStr = tail pitch
        oct <- toOctave (head octStr)
        return (Pitch note oct)

-- | toNote takes in a char, and convert it 
-- to a note if it's valid
toNote :: Char -> Maybe Note 
toNote note
    | note == 'A' = Just A
    | note == 'B' = Just B
    | note == 'C' = Just C
    | note == 'D' = Just D
    | note == 'E' = Just E
    | note == 'F' = Just F
    | note == 'G' = Just G
    | otherwise = Nothing

-- | toOctave takes in a char, and convert to
-- an octave if it represents a valid octave
toOctave :: Char -> Maybe Octave
toOctave oct
    | oct == '1' = Just One
    | oct == '2' = Just Two
    | oct == '3' = Just Three
    | otherwise = Nothing

-- * FUNCTIONS TO SUPPORT RUNNING THE GAME AND ENFORCE ITS RULES

-- | MAIN: feedback takes in a target and a guess, and returns a feedback
-- including count of correct pitches, correct note, correct octave (as
-- specified in the specs) in the guess, with the correct pitches excluded
-- when counting the correct notes and pitches
feedback :: [Pitch] -> [Pitch] -> (Int, Int, Int)
feedback target guess
    | (length target /= 3)
        || (length guess /= 3) = error "Guess and target needs 3 pitches"
    | otherwise =
        let
            (correctPitches, filteredTarget, filteredGuess) =
                countCorrectPitches target guess
            correctNotes = countCorrectAttribute filteredTarget filteredGuess
                (\(Pitch note _) -> note)
            correctChords = countCorrectAttribute filteredTarget filteredGuess
                (\(Pitch _ chord) -> chord)
        in (correctPitches, correctNotes, correctChords)

-- | countCorrectPitches takes in a target and a guess,
-- and returns the number of correct pitches, and the filtered target
-- and guess without those correct pitches
countCorrectPitches :: [Pitch] -> [Pitch] -> (Int, [Pitch], [Pitch])
countCorrectPitches target guess =
    let
        filteredTarget = target \\ guess
        filteredGuess = guess \\ target
    in
        (length guess - length filteredGuess, filteredTarget, filteredGuess)

-- | countCorrectAttribute is a higher-level function that takes
-- in a target, a guess, a function to extract some attribute from
-- the pitches in target and guess,
-- and returns the number of those attributes in guess that also
-- occurs in target (number of `correct` attributes).
-- 
-- Note: The attribute has an additional constraint to be Ord (not just Eq)
-- for more efficient removal of duplicates for counting using group . sort.
countCorrectAttribute :: Ord a => [Pitch] -> [Pitch] -> (Pitch -> a) -> Int
countCorrectAttribute target guess extractAttr =
    let
        targetAttr = map extractAttr target
        guessAttr = map extractAttr guess
    in
        -- | group .sort is used to iterate over unique elements of guessAttr
        -- by taking the head of each group
        foldr ((\attr count -> count +
            min (countElem attr targetAttr) (countElem attr guessAttr)) . head)
            0 (group (sort guessAttr))

-- | countElem is a helper function that takes in an element x and a list,
-- and return the number of occurrence of x in that list (as not in 
-- Prelude and simple enough to define one)
countElem :: Eq a => a -> [a] -> Int
countElem elem xs = length (filter (== elem) xs)



-- * FUNCTIONS TO DETERMINE OPTIMAL AUTOMATIC GUESS

-- | MAIN: initialGuess returns the first guess and the inital GameState.
-- The first guess is computed using the same heuristic as subsequent guess,
-- but on all possible valid guesses. It takes significantly longer time 
-- than subsequent guess, due to the large search space, so it's computed 
-- offline (using getBestGuess possibleGuesses) and hard-coded/cached here 
-- for speed
initialGuess :: ([Pitch], GameState)
initialGuess =
    let
        allPitches = [Pitch note oct | note <- [A .. G], 
            oct <- [One .. Three]]
        possibleGuesses = Set.fromList [(g1, g2, g3) |
                                   g1 <- allPitches,
                                   g2 <- allPitches,
                                   g1 < g2,
                                   g3 <- allPitches,
                                   g2 < g3]
        bestGuess@(g1, g2, g3) = (Pitch A One, Pitch B One, Pitch C Two)
    in
        ([g1, g2, g3],
        GameState (Set.delete bestGuess possibleGuesses))

-- | MAIN: nextGuess takes in the previous guess and gamestate, the 
-- answer/feedback given for the previous guess, and return the next guess 
-- and gamestate. The next guess is the valid one with the best heuristic
-- evaluation. In this case, the next guess g is the one that produces the 
-- smallest Expected number of remaining guesses after g is used.
--
-- Note: the possibleGuesses stored in GameState doesn't
-- contain the previous guess
nextGuess :: ([Pitch], GameState) -> (Int, Int, Int) -> ([Pitch], GameState)
nextGuess (prevGuess, GameState possibleGuesses)
    prevAnswer@(countCorrect, countNote, countOct)
    =
        let
            validGuesses = Set.filter (isTargetPossible prevGuess prevAnswer)
                possibleGuesses
            nextGuess@(g1, g2, g3) = if Set.size validGuesses == 0
                then error "No more valid guesses"
                else getBestGuess validGuesses
        in
            ([g1, g2, g3], GameState (Set.delete nextGuess validGuesses))

-- | isTargetPossible takes in a guess, its answer, and another 
-- possible guess (refer to as guess2), and return if the second guess
-- can be the target or not
isTargetPossible :: [Pitch] -> (Int, Int, Int) -> Guess -> Bool
isTargetPossible guess answer (g1, g2, g3) =
    answer == feedback [g1, g2, g3] guess

-- | getBestGuess takes in the set of possible guesses, and return the
-- best guess based on some heuristic. For this assignment, the
-- heuristic is: the smaller the expected number of possible
-- remaining guesses after choosing a guess, the better that guess.
-- If there are ties, any of the tied guess can be chosen 
-- (in this case, we pick the first one for simplicity)
getBestGuess:: Set.Set Guess -> Guess
getBestGuess validGuesses = minimumBy
    (comparing (\guess -> expectedRemaining guess
    (Set.delete guess validGuesses))) validGuesses

-- | expectedRemaining takes in the next guess g and set of possible
-- next guesses to compute the expected number of possible 
-- remaining guesess after guessing g, based on the assignments hint. 
-- We first count the number of guesses leading to the 
-- same answer, then compute
-- E[number of remain guesses] = sum { P(Answer = a1) * number of guess leads 
-- to a1, for all possible answer a1}, 
-- where:
-- P(Answer = a1) = (Number of guesses leads to a1)/ Total number of valid 
-- guesses
--
-- Note: Since the total number of valid guess is the same for all answer, the
-- division is done at the end for efficiency:
-- E[number of remain guesses] = sum { (number of guess leads to a1)^2, 
-- for all possible answer a1} / Total number of valid guess
expectedRemaining :: Guess -> Set.Set Guess -> Double
expectedRemaining nextGuess@(g1, g2, g3) remainChoices =
    let
        -- | feedbacks: List of feedback for all remaining guesses
        feedbacks = Set.foldr (\(choice1, choice2, choice3) accum
            -> feedback [choice1, choice2, choice3] [g1, g2, g3]:accum)
            [] remainChoices
        sum_sq = foldr (\sameFeedbackGroup accum ->
                fromIntegral (length sameFeedbackGroup^2) + accum)
                0 (group (sort feedbacks))
    in
        sum_sq / fromIntegral (length feedbacks)
