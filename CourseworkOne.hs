{-# OPTIONS_GHC -Wno-incomplete-patterns #-}

module CourseworkOne where

import Halatro.Constants
import Halatro.Types
import Data.List (sort, group, nub, subsequences, sortBy, maximumBy, (\\), groupBy)
import Data.Ord (comparing, Down (..))
import qualified Data.Map as Map
import Debug.Trace

--------------------------------------------------------------------------------
-- Part 1: check whether a played hand is a certain hand type

-- this function takes the sequence of hands and try to check the following sequences:
contains :: Hand -> HandType -> Bool
contains hand handType = case handType of
  -- start with five card combinations
  None -> null hand
  HighCard -> hasHighCard hand
  Pair -> hasPair hand
  TwoPair -> hasTwoPair hand
  ThreeOfAKind -> hasThreeOfAKind hand
  Straight -> hasStraight hand
  Flush -> hasFlush hand
  FullHouse -> hasFullHouse hand
  FourOfAKind -> hasFourOfAKind hand
  StraightFlush -> hasStraightFlush hand
  RoyalFlush -> hasRoyalFlush hand

-- check if there is a pair of cards with the same rank (only one pair)
hasPair :: Hand -> Bool
hasPair hand = length (filter ((>= 2) . length) (group . sort $ map rank hand)) >= 1

-- check if there are 2 pairs of cards with the same rank
hasTwoPair :: Hand -> Bool
hasTwoPair hand = length (filter ((>= 2) . length) (group . sort $ map rank hand)) == 2

-- check if there is a sequence of 3 cards with the same rank (more or equal than one)
hasThreeOfAKind :: Hand -> Bool
hasThreeOfAKind hand = length (filter ((>= 3) . length) (group . sort $ map rank hand)) >=1

-- check if there is a sequence of 4 cards with the same rank (more or equal than one)
-- the sign is exact sequnce (==), as this sequence can't be the part of any other sequences (compared to pairs or tripples)  
hasFourOfAKind :: Hand -> Bool
hasFourOfAKind hand = length (filter ((== 4) . length) (group . sort $ map rank hand)) >=1

-- checks if there is a flush, by checking if there are any 5 cards with the same suit
hasFlush :: Hand -> Bool
hasFlush hand = any ((>= 5) . length) (group . sort $ map suit hand)


-- checks if there is a straight
hasStraight :: Hand -> Bool
hasStraight hand =
  -- sort 5 cards by the rank
  let ranks = nub . sort $ map (fromEnum . rank) hand
  -- check if sorted cards are sequential
   in length ranks >= 5 && any isSequential (windows 5 ranks)
  where
    -- head xs gets the first element (smallest rank).
    --last xs gets the last element (highest rank).
    --succ (head xs) computes the next rank after the first one.
    --succ (head xs) + 3 mves forward exactly 4 steps, expecting a sequence of 5 numbers
    -- if last xs is exactly head xs + 4, the sequence is consecutive.
    isSequential xs = last xs == succ (head xs) + 3
    -- window moves through each 5 cards, performing isSequential check
    windows n xs = [take n (drop i xs) | i <- [0 .. length xs - n]]

-- check if there is threeOfAKind and pair in remaining sequence of cards
-- the method hasPair can't be used, as the task require to identify the pair even in the stronger combination
-- so comparing sign >= was used, rather than stricted equality == 
-- however in the full house case it is necessary for equality sign     
hasFullHouse :: Hand -> Bool
hasFullHouse hand = hasThreeOfAKind hand && length (filter ((== 2) . length) (group . sort $ map rank hand)) == 1

-- check if there is both straight and the flush in the sequence
hasStraightFlush :: Hand -> Bool
hasStraightFlush hand = hasFlush hand && hasStraight hand

-- check if there is a flush among "royal" combinations
hasRoyalFlush :: Hand -> Bool
hasRoyalFlush hand =
  let ranks = map rank hand
      royalRanks = [Ten, Jack, Queen, King, Ace]
   in hasFlush hand && all (`elem` ranks) royalRanks

-- check if there are no stronger combinations listed above
hasHighCard :: Hand -> Bool
hasHighCard hand = length hand == 5 && not (any id [hasPair hand, hasTwoPair hand, hasThreeOfAKind hand, hasStraight hand, hasFlush hand, hasFullHouse hand, hasFourOfAKind hand,hasStraightFlush hand, hasRoyalFlush hand])

-- return none if there are no hands to play
hasNone :: Hand -> Bool
hasNone hand = length hand == 0


--------------------------------------------------------------------------------
-- Part 2: identify the highest value hand type in a played hand
-- check hands consequently the order of shronger hands to return the highest identified
bestHandType :: Hand -> HandType
bestHandType hand
  | hasRoyalFlush hand = RoyalFlush
  | hasStraightFlush hand = StraightFlush
  | hasFourOfAKind hand = FourOfAKind
  | hasFullHouse hand = FullHouse
  | hasFlush hand = Flush
  | hasStraight hand = Straight
  | hasThreeOfAKind hand = ThreeOfAKind
  | hasTwoPair hand = TwoPair
  | hasPair hand = Pair
  | hasHighCard hand = HighCard
  | hasNone hand = None
  | otherwise = None 

--------------------------------------------------------------------------------
-- Part 3: score a played hand
-- function identifies only those cards which score
whichCardsScore :: Hand -> [Card]
whichCardsScore hand
-- only 5 card sequnces score definetely
  | hasRoyalFlush hand = hand
  | hasStraightFlush hand = hand
  | hasFullHouse hand = hand
  | hasStraight hand = hand
  | hasFlush hand = hand
-- 4 repeated cards score (if it is FourOfAKind or pair)
  | hasFourOfAKind hand = take 4 (mostFrequentCards hand)
  | hasTwoPair hand = take 4 (mostFrequentCards hand)
-- 3 repeated cards score (if it is ThreeOfAKind)
  | hasThreeOfAKind hand = take 3 (mostFrequentCards hand)
-- 2 repeated cards score (if it is a pair) 
  | hasPair hand = take 2 (mostFrequentCards hand)
  -- if there are no combinations play the most high cards in general
  | hasHighCard hand = [maximumBy (comparing rank) hand]
  | otherwise = []

-- This function finds the most frequent cards in a given hand, prioritizing the highest-scoring ones 
mostFrequentCards :: Hand -> [Card]
mostFrequentCards hand =
  -- sort the ranks in ascending order and group identical ranks together into sublists
  let groupedRanks = group . sort $ map rank hand 
  -- output the most frequent ones
      sortedGroups = sortBy (comparing (negate . length)) groupedRanks 
      mostCommonRanks = concat $ take 2 sortedGroups 
  -- choose the most ranked cards
   in sortBy (comparing (negate . rankScore . rank)) $
        filter (\c -> rank c `elem` mostCommonRanks) hand

-- function that calculates scores
scoreHand :: Hand -> Int
scoreHand hand =
  -- obtain best possible hand from cards presented
  let bestType = bestHandType hand 
  -- from constants output the multiplier and base chips for each combination
      (baseChips, multiplier) = handTypeValues bestType
  -- choose which cards score    
      scoringCards = whichCardsScore hand 
  -- apply the additional scores to hand    
      totalChips = baseChips + bonusChips scoringCards 
  -- multiply the final ones
   in totalChips * multiplier 

-- adding bonus chips from constants
bonusChips :: Hand -> Int
bonusChips hand = sum (map (rankScore . rank) hand)

--------------------------------------------------------------------------------
-- Part 4: find the highest scoring hand of 5 cards out of n>=5 cards

-- take all possible five cards combinations:
fiveCardCombinations :: [Card] -> [[Card]]
fiveCardCombinations cards = filter ((<= 5) . length) (subsequences cards)

-- find the most scorig one from those subsequences:
highestScoringHand :: [Card] -> Hand
highestScoringHand cards
   -- if no hand possible:
  | null cards = [] 
  | null possibleHands = [] 
  | otherwise = case validHands of
  -- If there are possible hands:
  -- return the highest-ranked single card,if no valid 5-card hands exist  
      [] -> [maximumBy (comparing rank) cards] 
      _ -> maximumBy (comparing scoreHand) validHands
  where
    -- If there are valid hands, choose the highest-scoring hand
    possibleHands = fiveCardCombinations cards
    validHands = filter (not . null) possibleHands 

--------------------------------------------------------------------------------
-- Part 5: implement an AI for maximising score across 3 hands and 3 discards

-- plays 5 most ranked cards
simpleAI :: [Move] -> [Card] -> Move
simpleAI moves cards = Move Play (take 5 (reverse (sort cards)))

-- plays hand with highest combination
sensibleAI :: [Move] -> [Card] -> Move
sensibleAI moves cards = Move Play (highestScoringHand cards)

-- the function myAI works by the following the strategy:
-- it takes the sequence of cards and finds out which suit repeats the most
-- This is performed to reach the flush, as the probability to reach the same suit is 1/4 (25%)
-- To identify which sequence to choose, the one with highest cards (most scoring) is chosen
-- other cards with different suits are discarded
-- when the number of discards is out of the limit, best scoring hand is played
-- if there are strong combinations, they are played and flusg strategy is not applied
-- myAI tries to gamble. If the Three of a kind is presented and the fourth one is not discarded,
-- the code tries to reach four of a kind combination.  


myAI :: [Move] -> [Card] -> Move
myAI moves cards
  -- number of discards is checked
  | discardCount >= 3 = Move Play (highestScoringHand cards)
  -- the present of top combinations is checked
  | not (null topHands) = Move Play (highestScoringHand cards) 
  -- the attempt to gamble
  | tryFourOfAKind cards = Move Discard (cards \\ threeOfAKindCards) 
  -- otherwise move to flush strategy
  | otherwise = Move Discard toDiscard 
  where
    -- update the discard counter
    discardCount = length (filter isDiscard moves)
      where
        isDiscard (Move Discard _) = True
        isDiscard _ = False

    -- filter the possible hands to 5 groups
    possibleHands = filter ((== 5) . length) (subsequences cards)
    -- checking if there are top combinations in those groups
    topHands = filter isTopCombination possibleHands
    
    -- group cards by suits
    suitGroups = groupBySuit cards
    -- choose the most large and high scoring group
    bestSuitGroup = chooseBestSuitGroup suitGroups
    -- discard other cards
    toDiscard = cards \\ bestSuitGroup

    -- call for three of a kind for gamble attempt
    threeOfAKindCards = getThreeOfAKindCards cards
    
-- the array of played cards
playedCards :: [Card]
playedCards = []

-- the array of discarded cards
discardedCards :: [Card]
discardedCards = []

-- the list of top combinations and the check if there are some in cards presented
isTopCombination :: Hand -> Bool
isTopCombination hand =
  hasRoyalFlush hand || hasStraightFlush hand || hasFourOfAKind hand || hasFullHouse hand || hasFlush hand || hasStraight hand

-- function which groups cards by suit
groupBySuit :: [Card] -> [[Card]]
groupBySuit cards = 
    let grouped = groupBy (\c1 c2 -> suit c1 == suit c2) (sortBy (comparing suit) cards)
    in sortBy (comparing (Down . sum . map (rankScore . rank))) grouped 

-- function which chooses the most scoring one group
chooseBestSuitGroup :: [[Card]] -> [Card]
chooseBestSuitGroup groups =
    case groups of
        [g] -> g 
        (g1:g2:rest) ->
            let diff = abs (length g1 - length g2)
            in if diff <= 1 then maxByScore g1 g2 else g1 

-- maximisation by score function
maxByScore :: [Card] -> [Card] -> [Card]
maxByScore g1 g2 = if sum (map (rankScore . rank) g1) >= sum (map (rankScore . rank) g2) then g1 else g2

-- gamble attempt mathod
tryFourOfAKind :: Hand -> Bool
tryFourOfAKind hand =
  let groupedRanks = group (sort (map rank hand))
  -- checks the presence of three of a kind
      threeOfKind = concat $ filter ((== 3) . length) groupedRanks
      -- checks if the fourth card is not played or discarded before
      missingRank = head $ filter (`notElem` (map rank (playedCards ++ discardedCards))) threeOfKind
  in not (null threeOfKind) && missingRank `notElem` (map rank (playedCards ++ discardedCards))

-- atempt to create 3 of a kind
getThreeOfAKindCards :: Hand -> Hand
getThreeOfAKindCards hand =
  let groupedRanks = group (sort (map rank hand))
      threeOfKind = concat $ filter ((== 3) . length) groupedRanks
    in filter ((`elem` threeOfKind) . rank) hand
    