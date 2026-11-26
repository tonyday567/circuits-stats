{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# OPTIONS_GHC -Wno-pattern-namespace-specifier #-}

-- | Streaming statistics and state-machine specialisations built on
-- 'Circuit.Channel.MooreT'.
--
-- The 'MooreT' carrier itself lives in "Circuit.Channel"; this module is the
-- box library: moving averages, standard deviations, regression, quantiles,
-- delays, and related streaming combinators.
--
-- 'fold' is re-exported from "Circuit.Channel" and is total (it returns
-- 'Nothing' for an empty list). The statistical implementations in this module
-- are the canonical @circuits-stats@ reference boxes.
module Circuit.Stats
  ( -- * MooreT re-export
    MooreT,
    moore,
    dipure,
    before,
    scan,
    fold,
    Averager (..),
    pattern A,
    av,
    av_,
    online,

    -- * Statistics
    -- $example-set
    ma,
    absma,
    sqma,
    std,
    cov,
    corrGauss,
    corr,
    beta1,
    alpha1,
    reg1,
    beta,
    alpha,
    reg,
    asum,
    aconst,
    last,
    maybeLast,
    delay1,
    delay,
    window,
    diff,
    gdiff,
    same,
    countM,
    sumM,

    -- * median
    Medianer (..),
    onlineL1,
    maL1,
  )
where

import Circuit.Category (id, (.))
import Circuit.Channel (Channel (..), Moore)
import Circuit.Mat.Field (inverseM)
import Control.Applicative (liftA2, liftA3)
import Control.Exception
import Data.List (foldl')
import Data.Map qualified as Map
import Data.Sequence (Seq)
import Data.Sequence qualified as Seq
import Data.Text (Text)
import Data.Vector (Vector)
import GHC.TypeLits
import Harpie.Fixed qualified as Box
import Harpie.Fixed.Generic qualified as F
import Harpie.Shape qualified as S
import NumHask.Prelude hiding (asum, diff, fold, id, last, (.), (|*))

-- | A statistical process with its initial computation sealed beside a
-- recurrent Channel. This local, pair-only abstraction supports the Applicative
-- composition used by the statistics below; it is not a core re-export.
data MooreT t arr i o = forall ch. MooreT (arr i ch) (Moore t ch arr i o)

-- | Build a statistical process from its first-input computation, recurrent
-- step, and observation.
moore :: (a -> s) -> (s -> a -> s) -> (s -> b) -> MooreT (,) (->) a b
moore i st ex = MooreT i (Channel (uncurry st) (((),) . ex))

instance Functor (MooreT (,) (->) a) where
  fmap f (MooreT i (Channel c e)) = MooreT i (Channel c (fmap f . e))

instance Applicative (MooreT (,) (->) a) where
  pure b = moore (const ()) (\_ _ -> ()) (const b)
  MooreT i1 (Channel c1 e1) <*> MooreT i2 (Channel c2 e2) =
    moore
      (\a -> (i1 a, i2 a))
      (\(s1, s2) a -> (c1 (s1, a), c2 (s2, a)))
      (\(s1, s2) -> snd (e1 s1) (snd (e2 s2)))

-- | Precompose a statistical process with a pure input map.
before :: MooreT (,) (->) b c -> (a -> b) -> MooreT (,) (->) a c
before (MooreT i (Channel c e)) f =
  MooreT (i . f) (Channel (\(s, a) -> c (s, f a)) e)

-- | Run the initial computation on the first input and ordinary commits
-- thereafter, observing each resulting channel.
scan :: MooreT (,) (->) a b -> [a] -> [b]
scan (MooreT initial (Channel c e)) = go Nothing
  where
    go _ [] = []
    go previous (a : as) =
      let s = case previous of
            Nothing -> initial a
            Just channel -> c (channel, a)
       in snd (e s) : go (Just s) as

-- | Return the final observation, or 'Nothing' for empty input.
fold :: MooreT (,) (->) a b -> [a] -> Maybe b
fold (MooreT initial (Channel c e)) = fmap (snd . e) . foldl' advance Nothing
  where
    advance previous input =
      Just $ case previous of
        Nothing -> initial input
        Just channel -> c (channel, input)

-- | Run four mealy machines on the same input and combine their outputs.
parWith4 :: (w -> x -> y -> z -> r) -> MooreT (,) (->) a w -> MooreT (,) (->) a x -> MooreT (,) (->) a y -> MooreT (,) (->) a z -> MooreT (,) (->) a r
parWith4 f p1 p2 p3 p4 = liftA2 (\w (x, y, z) -> f w x y z) p1 (liftA3 (,,) p2 p3 p4)

-- | Scale a functorial container by a scalar.
(|*) :: (Functor f, Multiplicative a) => f a -> a -> f a
a |* s = fmap (* s) a

-- | Convert between the generic vector array and the boxed default array.
toBox :: F.Array Vector s a -> Box.Array s a
toBox (F.Array v) = Box.Array v

fromBox :: Box.Array s a -> F.Array Vector s a
fromBox (Box.Array v) = F.Array v

-- $setup
--
-- >>> :set -XDataKinds
-- >>> import Control.Category ((>>>))
-- >>> import Data.List
-- >>> import Data.Maybe (fromMaybe)
-- >>> import Circuit.Stats.Simulate
-- >>> import Data.Vector (Vector)
-- >>> import Harpie.Fixed.Generic qualified as F
-- >>> let fold' p = fromMaybe (error "fold': empty input") . fold p
-- >>> g <- create
-- >>> xs0 <- rvs g 10000
-- >>> xs1 <- rvs g 10000
-- >>> xs2 <- rvs g 10000
-- >>> xsp <- rvsp g 10000 0.8

-- $example-set
-- The doctest examples are composed from some random series generated with Circuit.Stats.Simulate.
--
-- - xs0, xs1 & xs2 are samples from N(0,1)
--
-- - xsp is a pair of N(0,1)s with a correlation of 0.8
--
-- >>> :set -XDataKinds
-- >>> import Data.Maybe (fromMaybe)
-- >>> import Circuit.Stats.Simulate
-- >>> let fold' p = fromMaybe (error "fold': empty input") . fold p
-- >>> g <- create
-- >>> xs0 <- rvs g 10000
-- >>> xs1 <- rvs g 10000
-- >>> xs2 <- rvs g 10000
-- >>> xsp <- rvsp g 10000 0.8

newtype ProcessStatsError = ProcessStatsError {processStatsErrorMessage :: Text}
  deriving (Show)

instance Exception ProcessStatsError

-- | Create a 'Moore' from a (pure) binary operation.
dipure :: (a -> a -> a) -> MooreT (,) (->) a a
dipure f = moore id f id

-- | Most common statistics are averages, which are some sort of aggregation of values (sum) and some sort of sample size (count).
newtype Averager a b = Averager
  { sumCount :: (a, b)
  }
  deriving (Eq, Show)

-- | Pattern for an 'Averager'.
--
-- @A sum count@
pattern A :: a -> b -> Averager a b
pattern A s c = Averager (s, c)

{-# COMPLETE A #-}

instance (Additive a, Additive b) => Semigroup (Averager a b) where
  (<>) (A s c) (A s' c') = A (s + s') (c + c')

-- |
-- > av mempty == nan
instance (Additive a, Additive b) => Monoid (Averager a b) where
  mempty = A zero zero
  mappend = (<>)

instance (Additive a, Additive b) => Additive (Averager a b) where
  zero = A zero zero
  A s c + A s' c' = A (s + s') (c + c')

instance (Subtractive a, Subtractive b) => Subtractive (Averager a b) where
  negate (A s c) = A (negate s) (negate c)
  A s c - A s' c' = A (s - s') (c - c')

-- | extract the average from an 'Averager'
--
-- av gives NaN on zero divide
av :: (Divisive a) => Averager a a -> a
av (A s c) = s / c

-- | substitute a default value on zero-divide
--
-- > av_ (Averager (0,0)) x == x
av_ :: (Eq a, Additive a, Divisive a) => Averager a a -> a -> a
av_ (A s c) def = bool def (s / c) (c == zero)

-- | @online f g@ is a 'Moore' where f is a transformation of the data and
-- g is a decay function (usually convergent to zero) applied at each step.
-- See the readme, § Decay, for what the decay rate is: weight profile,
-- half-life, effective sample size, and the EWMA / GARCH(1,1) / discounted
-- least-squares identifications of this recursion.
--
-- > online id id == av
--
-- @online@ is best understood by examining usage
-- to produce a moving average and standard deviation:
--
-- An exponentially-weighted moving average with a decay rate of 0.9
--
-- > ma r == online id (*r)
--
-- An exponentially-weighted moving average of the square.
--
-- > sqma r = online (\x -> x * x) (* r)
--
-- Parallel-style exponentially-weighted standard deviation computation:
--
-- > std r = liftA2 (\s ss -> sqrt (ss - s ** 2)) (ma r) (sqma r)
online :: (Divisive b, Additive b) => (a -> b) -> (b -> b) -> MooreT (,) (->) a b
online f g = moore intract step av
  where
    intract a = A (f a) one
    step (A s c) a =
      let (A s' c') = intract a
       in A (g s + s') (g c + c')

-- | A moving average using a decay rate of r. r=1 represents the simple average, and r=0 represents the latest value.
--
-- >>> fold' (ma 0) ([1..100])
-- 100.0
--
-- >>> fold' (ma 1) ([1..100])
-- 50.5
--
-- >>> fold' (ma 0.99) xs0
-- 9.713356299018187e-2
ma :: (Divisive a, Additive a) => a -> MooreT (,) (->) a a
ma r = online id (* r)
{-# INLINEABLE ma #-}

-- | absolute average
--
-- >>> fold' (absma 1) xs0
-- 0.8075705557429647
absma :: (Divisive a, Absolute a) => a -> MooreT (,) (->) a a
absma r = online abs (* r)
{-# INLINEABLE absma #-}

-- | average square
--
-- > fold' (ma r) . fmap (**2) == fold' (sqma r)
sqma :: (Divisive a, Additive a) => a -> MooreT (,) (->) a a
sqma r = online (\x -> x * x) (* r)
{-# INLINEABLE sqma #-}

-- | standard deviation
--
-- The construction of standard deviation, combining 'ma' and 'sqma' in parallel:
--
-- > std r = liftA2 (\s ss -> sqrt (ss - s ** (one+one))) (ma r) (sqma r)
--
-- The average deviation of the numbers 1..1000 is about 1 / sqrt 12 * 1000
-- <https://en.wikipedia.org/wiki/Uniform_distribution_(continuous)#Standard_uniform>
--
-- >>> fold' (std 1) [0..1000]
-- 288.9636655359978
--
-- The average deviation with a decay of 0.99
--
-- >>> fold' (std 0.99) [0..1000]
-- 99.28328803163829
--
-- >>> fold' (std 1) xs0
-- 1.0126438036262801
std :: (ExpField a) => a -> MooreT (,) (->) a a
std r = liftA2 (\s ss -> sqrt (ss - s ** (one + one))) (ma r) (sqma r)
{-# INLINEABLE std #-}

-- | The covariance of a tuple given an underlying central tendency fold.
--
-- >>> fold' (cov (ma 1)) xsp
-- 0.7818936662586868
cov :: (Field a) => MooreT (,) (->) a a -> MooreT (,) (->) (a, a) a
cov m =
  liftA3
    (\xy x' y' -> xy - x' * y')
    (before m (uncurry (*)))
    (before m fst)
    (before m snd)
{-# INLINEABLE cov #-}

-- | correlation of a tuple, specialised to Guassian
--
-- >>> fold' (corrGauss 1) xsp
-- 0.7978347126677433
corrGauss :: (ExpField a) => a -> MooreT (,) (->) (a, a) a
corrGauss r =
  liftA3
    (\cov' stdx stdy -> cov' / (stdx * stdy))
    (cov (ma r))
    (before (std r) fst)
    (before (std r) snd)
{-# INLINEABLE corrGauss #-}

-- | a generalised version of correlation of a tuple
--
-- >>> fold' (corr (ma 1) (std 1)) xsp
-- 0.7978347126677433
--
-- > corr (ma r) (std r) == corrGauss r
corr :: (ExpField a) => MooreT (,) (->) a a -> MooreT (,) (->) a a -> MooreT (,) (->) (a, a) a
corr central deviation =
  liftA3
    (\cov' stdx stdy -> cov' / (stdx * stdy))
    (cov central)
    (before deviation fst)
    (before deviation snd)
{-# INLINEABLE corr #-}

-- | The beta in a simple linear regression of an (independent variable, single dependent variable) tuple given an underlying central tendency fold.
--
-- This is a generalisation of the classical regression formula, where averages are replaced by 'Moore' statistics.
--
-- \[
-- \begin{align}
-- \beta & = \frac{n\sum xy - \sum x \sum y}{n\sum x^2 - (\sum x)^2} \\
--     & = \frac{n^2 \overline{xy} - n^2 \bar{x} \bar{y}}{n^2 \overline{x^2} - n^2 \bar{x}^2} \\
--     & = \frac{\overline{xy} - \bar{x} \bar{y}}{\overline{x^2} - \bar{x}^2} \\
-- \end{align}
-- \]
--
-- >>> fold' (beta1 (ma 1)) $ zipWith (\x y -> (y, x + y)) xs0 xs1
-- 0.999747321294513
beta1 :: (ExpField a) => MooreT (,) (->) a a -> MooreT (,) (->) (a, a) a
beta1 m =
  parWith4
    (\xy x' y' x2 -> (xy - x' * y') / (x2 - x' * x'))
    (before m (uncurry (*)))
    (before m fst)
    (before m snd)
    (before m (\(x, _) -> x * x))
{-# INLINEABLE beta1 #-}

-- | The alpha in a simple linear regression of an (independent variable, single dependent variable) tuple given an underlying central tendency fold.
--
-- \[
-- \begin{align}
-- \alpha & = \frac{\sum y \sum x^2 - \sum x \sum xy}{n\sum x^2 - (\sum x)^2} \\
--     & = \frac{n^2 \bar{y} \overline{x^2} - n^2 \bar{x} \overline{xy}}{n^2 \overline{x^2} - n^2 \bar{x}^2} \\
--     & = \frac{\bar{y} \overline{x^2} - \bar{x} \overline{xy}}{\overline{x^2} - \bar{x}^2} \\
-- \end{align}
-- \]
--
-- >>> fold' (alpha1 (ma 1)) $ zipWith (\x y -> ((3+y), x + 0.5 * (3 + y))) xs0 xs1
-- 1.3680496627365146e-2
alpha1 :: (ExpField a) => MooreT (,) (->) a a -> MooreT (,) (->) (a, a) a
alpha1 m = liftA3 (\x b y -> y - b * x) (before m fst) (beta1 m) (before m snd)
{-# INLINEABLE alpha1 #-}

-- | The (alpha, beta) tuple in a simple linear regression of an (independent variable, single dependent variable) tuple given an underlying central tendency fold.
--
-- >>> fold' (reg1 (ma 1)) $ zipWith (\x y -> ((3+y), x + 0.5 * (3 + y))) xs0 xs1
-- (1.3680496627365146e-2,0.4997473212944953)
reg1 :: (ExpField a) => MooreT (,) (->) a a -> MooreT (,) (->) (a, a) (a, a)
reg1 m = liftA2 (,) (alpha1 m) (beta1 m)

data RegressionState (n :: Nat) a = RegressionState
  { _xx :: F.Array Vector '[n, n] a,
    _x :: F.Array Vector '[n] a,
    _xy :: F.Array Vector '[n] a,
    _y :: a
  }
  deriving (Functor)

-- | multiple regression
--
-- \[
-- \begin{align}
-- {\hat  {{\mathbf  {B}}}}=({\mathbf  {X}}^{{{\rm {T}}}}{\mathbf  {X}})^{{ -1}}{\mathbf  {X}}^{{{\rm {T}}}}{\mathbf  {Y}}
-- \end{align}
-- \]
--
-- \[
-- \begin{align}
-- {\mathbf  {X}}={\begin{bmatrix}{\mathbf  {x}}_{1}^{{{\rm {T}}}}\\{\mathbf  {x}}_{2}^{{{\rm {T}}}}\\\vdots \\{\mathbf  {x}}_{n}^{{{\rm {T}}}}\end{bmatrix}}={\begin{bmatrix}x_{{1,1}}&\cdots &x_{{1,k}}\\x_{{2,1}}&\cdots &x_{{2,k}}\\\vdots &\ddots &\vdots \\x_{{n,1}}&\cdots &x_{{n,k}}\end{bmatrix}}
-- \end{align}
-- \]
--
-- >>> let ys = zipWith3 (\x y z -> 0.1 * x + 0.5 * y + 1 * z) xs0 xs1 xs2
-- >>> let zs = zip (zipWith (\x y -> F.array @Vector @'[2] [x,y]) xs1 xs2) ys
-- >>> fold' (beta 0.99) zs
-- [0.6228820021456606,0.8461936860075405]
beta :: (ExpField a, KnownNat n) => a -> MooreT (,) (->) (F.Array Vector '[n] a, a) (F.Array Vector '[n] a)
beta r = moore inject step extract
  where
    -- extract :: Averager (RegressionState n a) a -> (F.Array Vector '[n] a)
    extract (A (RegressionState xx x xy y) c) =
      let a = F.zipWith (-) xx (F.expand (*) x x) |* (one / c)
          b = F.zipWith (-) xy (x |* y) |* (one / c)
       in fromBox (inverseM (toBox a)) `F.mult` b
    step x (xs, y) = rsOnline r x (inject (xs, y))
    -- inject :: (F.Array Vector '[n] a, a) -> Averager (RegressionState n a) a
    inject (xs, y) =
      A (RegressionState (F.expand (*) xs xs) xs (xs |* y) y) one
{-# INLINEABLE beta #-}

rsOnline :: (Field a, KnownNat n) => a -> Averager (RegressionState n a) a -> Averager (RegressionState n a) a -> Averager (RegressionState n a) a
rsOnline r (A (RegressionState xx x xy y) c) (A (RegressionState xx' x' xy' y') c') =
  A (RegressionState (F.zipWith d xx xx') (F.zipWith d x x') (F.zipWith d xy xy') (d y y')) (d c c')
  where
    d s s' = r * s + s'

-- | alpha in a multiple regression
alpha :: (ExpField a, KnownNat n) => a -> MooreT (,) (->) (F.Array Vector '[n] a, a) a
alpha r =
  liftA3
    (\xs b y -> y - sum (F.zipWith (*) b xs))
    (before (arrayify (ma r)) fst)
    (beta r)
    (before (ma r) snd)
{-# INLINEABLE alpha #-}

arrayify :: (S.KnownNats s) => MooreT (,) (->) a b -> MooreT (,) (->) (F.Array Vector s a) (F.Array Vector s b)
arrayify (MooreT sInject (Channel sStep sEmit)) = moore inject step extract
  where
    inject = fmap sInject
    step = F.zipWith (curry sStep)
    extract = fmap (snd . sEmit)

-- | multiple regression
--
-- >>> let ys = zipWith3 (\x y z -> 0.1 * x + 0.5 * y + 1 * z) xs0 xs1 xs2
-- >>> let zs = zip (zipWith (\x y -> F.array @Vector @'[2] [x,y]) xs1 xs2) ys
-- >>> fold' (reg 0.99) zs
-- ([0.6228820021456606,0.8461936860075405],2.536775201287266e-2)
reg :: (ExpField a, KnownNat n) => a -> MooreT (,) (->) (F.Array Vector '[n] a, a) (F.Array Vector '[n] a, a)
reg r = liftA2 (,) (beta r) (alpha r)
{-# INLINEABLE reg #-}

-- | accumulated sum
asum :: (Additive a) => MooreT (,) (->) a a
asum = moore id (+) id

-- | constant Moore
aconst :: b -> MooreT (,) (->) a b
aconst b = moore (const ()) (\_ _ -> ()) (const b)

-- | most recent value
last :: MooreT (,) (->) a a
last = moore id (\_ a -> a) id

-- | most recent value if it exists, previous value otherwise.
maybeLast :: a -> MooreT (,) (->) (Maybe a) a
maybeLast def = moore (fromMaybe def) fromMaybe id

-- | delay input values by 1
delay1 :: a -> MooreT (,) (->) a a
delay1 x0 = moore (x0,) (\(_, x) a -> (x, a)) fst

-- | delays values by n steps
--
-- delay [0] == delay1 0
--
-- delay [] == id
--
-- delay [1,2] = delay1 2 . delay1 1
--
-- >>> scan (delay [-2,-1]) [0..3]
-- [-2,-1,0,1]
--
-- Autocorrelation example:
--
-- > scan (liftA2 (,) id (delay [0]) >>> beta (ma 0.99)) xs0
delay ::
  -- | initial statistical values, delay equals length
  [a] ->
  MooreT (,) (->) a a
delay x0 = moore inject step extract
  where
    inject a = Seq.fromList x0 Seq.|> a
    extract :: Seq a -> a
    extract Seq.Empty = throw (ProcessStatsError "empty seq")
    extract (x Seq.:<| _) = x
    step :: Seq a -> a -> Seq a
    step Seq.Empty _ = throw (ProcessStatsError "empty seq")
    step (_ Seq.:<| xs) a = xs Seq.|> a

-- | a moving window of a's, most recent at the front of the sequence
window :: Int -> MooreT (,) (->) a (Seq.Seq a)
window n = moore Seq.singleton (\xs x -> Seq.take n (x Seq.<| xs)) id
{-# INLINEABLE window #-}

-- | binomial operator applied to last and this value
--
-- >>> drop 1 (scan (diff (-)) [1,2,4,7 :: Int])
-- [1,2,3]
diff :: (a -> a -> b) -> MooreT (,) (->) a b
diff f = moore (\a -> (a, undefined)) (\(curr, _) a -> (a, curr)) (\(curr, prev) -> f curr prev)

-- | generalised diff function.
gdiff :: (a -> b) -> (a -> a -> b) -> MooreT (,) (->) a b
gdiff d0 d = moore (\a -> (d0 a, a)) (\(_, a') a -> (d a a', a)) fst

-- | Unchanged since last time.
same :: (Eq b) => (a -> b) -> MooreT (,) (->) a Bool
same b = moore (\a -> (True, b a)) (\(s, x) a -> (s && b a == x, x)) fst

-- | Count observed values
countM :: (Ord a) => MooreT (,) (->) a (Map.Map a Int)
countM = moore (`Map.singleton` 1) (\m k -> Map.insertWith (+) k 1 m) id

-- | Sum values of a key-value pair.
sumM :: (Ord a, Additive b) => MooreT (,) (->) (a, b) (Map.Map a b)
sumM = moore (uncurry Map.singleton) (\m (k, v) -> Map.insertWith (+) k v m) id

-- | A rough Median.
-- The average absolute value of the stat is used to callibrate estimate drift towards the median
data Medianer a b = Medianer
  { medAbsSum :: a,
    medCount :: b,
    medianEst :: a
  }

-- | onlineL1' takes a function and turns it into a `Moore` where the step is an incremental update of an (isomorphic) median statistic.
onlineL1 ::
  (Ord b, Field b, Absolute b) => b -> b -> (a -> b) -> (b -> b) -> MooreT (,) (->) a b
onlineL1 i d f g = moore inject step extract
  where
    inject a = let s = abs (f a) in Medianer s one (i * s)
    step (Medianer s c m) a =
      Medianer
        (g $ s + abs (f a))
        (g $ c + one)
        ((one - d) * (m + sign' a m * i * s / c') + d * f a)
      where
        c' =
          if c == zero
            then one
            else c
    extract (Medianer _ _ m) = m
    sign' a m
      | f a > m = one
      | f a < m = negate one
      | otherwise = zero
{-# INLINEABLE onlineL1 #-}

-- | moving median
maL1 :: (Ord a, Field a, Absolute a) => a -> a -> a -> MooreT (,) (->) a a
maL1 i d r = onlineL1 i d id (* r)
{-# INLINEABLE maL1 #-}
