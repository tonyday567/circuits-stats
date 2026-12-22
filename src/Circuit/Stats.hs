{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# OPTIONS_GHC -Wno-pattern-namespace-specifier #-}

-- | Streaming statistics over visible-channel 'Circuit.Channel.Channel' values.
--
-- Each process pairs a first-input channel computation with a recurrent 'Moore'
-- machine. The channel remains a visible type parameter; explicit combinators
-- replace the old sealed wrapper's Functor, Applicative, Category, and Tensor
-- instances. 'scan' emits one post-transition observation per input and returns
-- no observations for empty input. 'fold' returns the final observation, or
-- 'Nothing' for empty input.
module Circuit.Stats
  ( -- * Visible-channel processes and runners
    identity,
    pipe,
    alongside,
    before,
    after,
    parWith,
    arrayify,
    scan,
    fold,
    dipure,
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
import Control.Exception
import Data.List (foldl')
import Data.Map qualified as Map
import Data.Sequence (Seq)
import Data.Sequence qualified as Seq
import Data.Text (Text)
import Data.Vector (Vector)
import GHC.TypeLits
import NumHask.Array.Fixed qualified as Box
import NumHask.Array.Fixed.Generic qualified as F
import NumHask.Array.Shape qualified as S
import NumHask.Prelude hiding (asum, diff, fold, id, last, (.), (|*))

-- | The identity process. Its channel is the latest input.
identity :: (a -> a, Moore (,) a (->) a a)
identity = (id, Channel snd (\c -> (c, c)))

-- | Compose two processes serially. The second initial computation observes
-- the first process's initial channel; later ticks use the fresh first channel
-- before committing the second.
pipe ::
  (a -> s, Moore (,) s (->) a b) ->
  (b -> t, Moore (,) t (->) b c) ->
  (a -> (s, t), Moore (,) (s, t) (->) a c)
pipe (initial1, Channel commit1 emit1) (initial2, Channel commit2 emit2) =
  ( initial,
    Channel commit emit2'
  )
  where
    initial a =
      let s = initial1 a
       in (s, initial2 (snd (emit1 s)))
    commit ((s, t), a) =
      let s' = commit1 (s, a)
       in (s', commit2 (t, snd (emit1 s')))
    emit2' (s, t) = ((s, t), snd (emit2 t))

-- | Run two processes on independent components of a paired input.
alongside ::
  (a -> s, Moore (,) s (->) a b) ->
  (c -> t, Moore (,) t (->) c d) ->
  ((a, c) -> (s, t), Moore (,) (s, t) (->) (a, c) (b, d))
alongside (initial1, Channel commit1 emit1) (initial2, Channel commit2 emit2) =
  ( \(a, c) -> (initial1 a, initial2 c),
    Channel
      (\((s, t), (a, c)) -> (commit1 (s, a), commit2 (t, c)))
      (\ch@(s, t) -> (ch, (snd (emit1 s), snd (emit2 t))))
  )

-- | Precompose a process with a pure input map.
before ::
  (b -> s, Moore (,) s (->) b c) ->
  (a -> b) ->
  (a -> s, Moore (,) s (->) a c)
before (initial, Channel c e) f =
  (initial . f, Channel (\(s, a) -> c (s, f a)) e)

-- | Map a pure function over every observation.
after ::
  (b -> c) ->
  (a -> s, Moore (,) s (->) a b) ->
  (a -> s, Moore (,) s (->) a c)
after f (initial, Channel c e) =
  (initial, Channel c (fmap f . e))

-- | Run two processes on the same input and combine their observations. The
-- composite channel remains visible as the pair of component channels.
parWith ::
  (b -> c -> d) ->
  (a -> s, Moore (,) s (->) a b) ->
  (a -> t, Moore (,) t (->) a c) ->
  (a -> (s, t), Moore (,) (s, t) (->) a d)
parWith f (initial1, Channel c1 e1) (initial2, Channel c2 e2) =
  ( \a -> (initial1 a, initial2 a),
    Channel
      (\((s, t), a) -> (c1 (s, a), c2 (t, a)))
      (\ch@(s, t) -> (ch, f (snd (e1 s)) (snd (e2 t))))
  )

-- | Run three processes on the same input and combine their observations.
parWith3 ::
  (b -> c -> d -> e) ->
  (a -> s, Moore (,) s (->) a b) ->
  (a -> t, Moore (,) t (->) a c) ->
  (a -> u, Moore (,) u (->) a d) ->
  (a -> (s, t, u), Moore (,) (s, t, u) (->) a e)
parWith3 f (initial1, Channel c1 e1) (initial2, Channel c2 e2) (initial3, Channel c3 e3) =
  ( \a -> (initial1 a, initial2 a, initial3 a),
    Channel
      (\((s, t, u), a) -> (c1 (s, a), c2 (t, a), c3 (u, a)))
      (\ch@(s, t, u) -> (ch, f (snd (e1 s)) (snd (e2 t)) (snd (e3 u))))
  )

-- | Run four processes on the same input and combine their observations.
parWith4 ::
  (v -> w -> x -> y -> z) ->
  (a -> s, Moore (,) s (->) a v) ->
  (a -> t, Moore (,) t (->) a w) ->
  (a -> u, Moore (,) u (->) a x) ->
  (a -> v', Moore (,) v' (->) a y) ->
  (a -> (s, t, u, v'), Moore (,) (s, t, u, v') (->) a z)
parWith4 f (initial1, Channel c1 e1) (initial2, Channel c2 e2) (initial3, Channel c3 e3) (initial4, Channel c4 e4) =
  ( \a -> (initial1 a, initial2 a, initial3 a, initial4 a),
    Channel
      (\((s, t, u, v), a) -> (c1 (s, a), c2 (t, a), c3 (u, a), c4 (v, a)))
      (\ch@(s, t, u, v) -> (ch, f (snd (e1 s)) (snd (e2 t)) (snd (e3 u)) (snd (e4 v))))
  )

-- | Run the initial computation on the first input and ordinary commits
-- thereafter, observing each resulting channel.
scan :: (a -> s, Moore (,) s (->) a b) -> [a] -> [b]
scan (initial, Channel c e) = go Nothing
  where
    go _ [] = []
    go previous (a : as) =
      let s = case previous of
            Nothing -> initial a
            Just channel -> c (channel, a)
       in snd (e s) : go (Just s) as

-- | Return the final observation, or 'Nothing' for empty input.
fold :: (a -> s, Moore (,) s (->) a b) -> [a] -> Maybe b
fold (initial, Channel c e) = fmap (snd . e) . foldl' advance Nothing
  where
    advance previous input =
      Just $ case previous of
        Nothing -> initial input
        Just channel -> c (channel, input)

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
-- >>> import Data.List
-- >>> import Data.Maybe (fromMaybe)
-- >>> import Circuit.Stats.Simulate
-- >>> import Data.Vector (Vector)
-- >>> import NumHask.Array.Fixed.Generic qualified as F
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

-- | Create a process from a pure binary operation. The first input is both
-- channel and observation.
dipure :: (a -> a -> a) -> (a -> a, Moore (,) a (->) a a)
dipure f = (id, Channel (uncurry f) (\c -> (c, c)))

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

-- | @online f g@ transforms the first input with @f@ and thereafter combines
-- each transformed input with the decayed channel. Observations use 'av'.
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
-- > std r = parWith (\s ss -> sqrt (ss - s ** 2)) (ma r) (sqma r)
online :: (Divisive b, Additive b) => (a -> b) -> (b -> b) -> (a -> Averager b b, Moore (,) (Averager b b) (->) a b)
online f g =
  ( intract,
    Channel (uncurry step) (\ch -> (ch, av ch))
  )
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
ma :: (Divisive a, Additive a) => a -> (a -> Averager a a, Moore (,) (Averager a a) (->) a a)
ma r = online id (* r)
{-# INLINEABLE ma #-}

-- | absolute average
--
-- >>> fold' (absma 1) xs0
-- 0.8075705557429647
absma :: (Divisive a, Absolute a) => a -> (a -> Averager a a, Moore (,) (Averager a a) (->) a a)
absma r = online abs (* r)
{-# INLINEABLE absma #-}

-- | average square
--
-- > fold' (ma r) . fmap (**2) == fold' (sqma r)
sqma :: (Divisive a, Additive a) => a -> (a -> Averager a a, Moore (,) (Averager a a) (->) a a)
sqma r = online (\x -> x * x) (* r)
{-# INLINEABLE sqma #-}

-- | standard deviation
--
-- The construction of standard deviation, combining 'ma' and 'sqma' in parallel:
--
-- > std r = parWith (\s ss -> sqrt (ss - s ** (one+one))) (ma r) (sqma r)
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
std :: (ExpField a) => a -> (a -> (Averager a a, Averager a a), Moore (,) (Averager a a, Averager a a) (->) a a)
std r = parWith (\s ss -> sqrt (ss - s ** (one + one))) (ma r) (sqma r)
{-# INLINEABLE std #-}

-- | The covariance of a tuple given an underlying central tendency fold.
--
-- >>> fold' (cov (ma 1)) xsp
-- 0.7818936662586868
cov ::
  (Field a) =>
  (a -> s, Moore (,) s (->) a a) ->
  ((a, a) -> (s, s, s), Moore (,) (s, s, s) (->) (a, a) a)
cov m =
  parWith3
    (\xy x' y' -> xy - x' * y')
    (before m (uncurry (*)))
    (before m fst)
    (before m snd)
{-# INLINEABLE cov #-}

-- | correlation of a tuple, specialised to Guassian
--
-- >>> fold' (corrGauss 1) xsp
-- 0.7978347126677433
corrGauss ::
  (ExpField a) =>
  a ->
  ( (a, a) -> ((Averager a a, Averager a a, Averager a a), (Averager a a, Averager a a), (Averager a a, Averager a a)),
    Moore
      (,)
      ((Averager a a, Averager a a, Averager a a), (Averager a a, Averager a a), (Averager a a, Averager a a))
      (->)
      (a, a)
      a
  )
corrGauss r = corr (ma r) (std r)
{-# INLINEABLE corrGauss #-}

-- | a generalised version of correlation of a tuple
--
-- >>> fold' (corr (ma 1) (std 1)) xsp
-- 0.7978347126677433
--
-- > corr (ma r) (std r) == corrGauss r
corr ::
  (ExpField a) =>
  (a -> s, Moore (,) s (->) a a) ->
  (a -> t, Moore (,) t (->) a a) ->
  ((a, a) -> ((s, s, s), t, t), Moore (,) ((s, s, s), t, t) (->) (a, a) a)
corr central deviation =
  parWith3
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
beta1 ::
  (ExpField a) =>
  (a -> s, Moore (,) s (->) a a) ->
  ((a, a) -> (s, s, s, s), Moore (,) (s, s, s, s) (->) (a, a) a)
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
alpha1 ::
  (ExpField a) =>
  (a -> s, Moore (,) s (->) a a) ->
  ((a, a) -> (s, (s, s, s, s), s), Moore (,) (s, (s, s, s, s), s) (->) (a, a) a)
alpha1 m = parWith3 (\x b y -> y - b * x) (before m fst) (beta1 m) (before m snd)
{-# INLINEABLE alpha1 #-}

-- | The (alpha, beta) tuple in a simple linear regression of an (independent variable, single dependent variable) tuple given an underlying central tendency fold.
--
-- >>> fold' (reg1 (ma 1)) $ zipWith (\x y -> ((3+y), x + 0.5 * (3 + y))) xs0 xs1
-- (1.3680496627365146e-2,0.4997473212944953)
reg1 ::
  (ExpField a) =>
  (a -> s, Moore (,) s (->) a a) ->
  ( (a, a) -> ((s, (s, s, s, s), s), (s, s, s, s)),
    Moore (,) ((s, (s, s, s, s), s), (s, s, s, s)) (->) (a, a) (a, a)
  )
reg1 m = parWith (,) (alpha1 m) (beta1 m)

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
beta ::
  (ExpField a, KnownNat n) =>
  a ->
  ( (F.Array Vector '[n] a, a) -> Averager (RegressionState n a) a,
    Moore (,) (Averager (RegressionState n a) a) (->) (F.Array Vector '[n] a, a) (F.Array Vector '[n] a)
  )
beta r =
  ( inject,
    Channel (uncurry step) (\ch -> (ch, extract ch))
  )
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
alpha ::
  (ExpField a, KnownNat n) =>
  a ->
  ( (F.Array Vector '[n] a, a) ->
    (F.Array Vector '[n] (Averager a a), Averager (RegressionState n a) a, Averager a a),
    Moore
      (,)
      (F.Array Vector '[n] (Averager a a), Averager (RegressionState n a) a, Averager a a)
      (->)
      (F.Array Vector '[n] a, a)
      a
  )
alpha r =
  parWith3
    (\xs b y -> y - sum (F.zipWith (*) b xs))
    (before (arrayify (ma r)) fst)
    (beta r)
    (before (ma r) snd)
{-# INLINEABLE alpha #-}

-- | Lift a process to independent fixed-array lanes. Initialisation, commits,
-- and observations are all pointwise.
--
-- >>> let xs = [F.array @Vector @'[2] [1,10], F.array @Vector @'[2] [3,20]] :: [F.Array Vector '[2] Double]
-- >>> scan (arrayify (ma 1)) xs
-- [[1.0,10.0],[2.0,15.0]]
arrayify ::
  (S.KnownNats s) =>
  (a -> ch, Moore (,) ch (->) a b) ->
  (F.Array Vector s a -> F.Array Vector s ch, Moore (,) (F.Array Vector s ch) (->) (F.Array Vector s a) (F.Array Vector s b))
arrayify (sInject, Channel sStep sEmit) =
  ( fmap sInject,
    Channel
      (\(cs, as) -> F.zipWith (curry sStep) cs as)
      (\cs -> (cs, fmap (snd . sEmit) cs))
  )

-- | multiple regression
--
-- >>> let ys = zipWith3 (\x y z -> 0.1 * x + 0.5 * y + 1 * z) xs0 xs1 xs2
-- >>> let zs = zip (zipWith (\x y -> F.array @Vector @'[2] [x,y]) xs1 xs2) ys
-- >>> fold' (reg 0.99) zs
-- ([0.6228820021456606,0.8461936860075405],2.536775201287266e-2)
reg ::
  (ExpField a, KnownNat n) =>
  a ->
  ( (F.Array Vector '[n] a, a) ->
    ( Averager (RegressionState n a) a,
      (F.Array Vector '[n] (Averager a a), Averager (RegressionState n a) a, Averager a a)
    ),
    Moore
      (,)
      ( Averager (RegressionState n a) a,
        (F.Array Vector '[n] (Averager a a), Averager (RegressionState n a) a, Averager a a)
      )
      (->)
      (F.Array Vector '[n] a, a)
      (F.Array Vector '[n] a, a)
  )
reg r = parWith (,) (beta r) (alpha r)
{-# INLINEABLE reg #-}

-- | accumulated sum
asum :: (Additive a) => (a -> a, Moore (,) a (->) a a)
asum = dipure (+)

-- | constant process
aconst :: b -> (a -> (), Moore (,) () (->) a b)
aconst b = (const (), Channel (\((), _) -> ()) (\ch -> (ch, b)))

-- | most recent value
last :: (a -> a, Moore (,) a (->) a a)
last = identity

-- | most recent value if it exists, previous value otherwise.
maybeLast :: a -> (Maybe a -> a, Moore (,) a (->) (Maybe a) a)
maybeLast def = (fromMaybe def, Channel (uncurry fromMaybe) (\c -> (c, c)))

-- | delay input values by 1
delay1 :: a -> (a -> (a, a), Moore (,) (a, a) (->) a a)
delay1 x0 = ((x0,), Channel (\((_, x), a) -> (x, a)) (\ch -> (ch, fst ch)))

-- | delays values by n steps
--
-- delay [0] == delay1 0
--
-- delay [] == id
--
-- delay [1,2] = pipe (delay1 2) (delay1 1)
--
-- >>> scan (delay [-2,-1]) [0..3]
-- [-2,-1,0,1]
--
-- Autocorrelation example:
--
-- > scan (pipe (parWith (,) identity (delay [0])) (beta1 (ma 0.99))) xs0
delay ::
  -- | initial statistical values, delay equals length
  [a] ->
  (a -> Seq a, Moore (,) (Seq a) (->) a a)
delay x0 =
  ( inject,
    Channel (uncurry step) (\ch -> (ch, extract ch))
  )
  where
    inject a = Seq.fromList x0 Seq.|> a
    extract :: Seq a -> a
    extract Seq.Empty = throw (ProcessStatsError "empty seq")
    extract (x Seq.:<| _) = x
    step :: Seq a -> a -> Seq a
    step Seq.Empty _ = throw (ProcessStatsError "empty seq")
    step (_ Seq.:<| xs) a = xs Seq.|> a

-- | a moving window of a's, most recent at the front of the sequence
window :: Int -> (a -> Seq a, Moore (,) (Seq a) (->) a (Seq.Seq a))
window n = (Seq.singleton, Channel (uncurry step) (\c -> (c, c)))
  where
    step xs x = Seq.take n (x Seq.<| xs)
{-# INLINEABLE window #-}

-- | binomial operator applied to last and this value
--
-- >>> drop 1 (scan (diff (-)) [1,2,4,7 :: Int])
-- [1,2,3]
diff :: (a -> a -> b) -> (a -> (a, a), Moore (,) (a, a) (->) a b)
diff f =
  ( \a -> (a, undefined),
    Channel (\((curr, _), a) -> (a, curr)) (\ch@(curr, prev) -> (ch, f curr prev))
  )

-- | generalised diff function.
gdiff :: (a -> b) -> (a -> a -> b) -> (a -> (b, a), Moore (,) (b, a) (->) a b)
gdiff d0 d =
  ( \a -> (d0 a, a),
    Channel (\((_, a'), a) -> (d a a', a)) (\ch -> (ch, fst ch))
  )

-- | Unchanged since last time.
same :: (Eq b) => (a -> b) -> (a -> (Bool, b), Moore (,) (Bool, b) (->) a Bool)
same f =
  ( \a -> (True, f a),
    Channel (\((s, x), a) -> (s && f a == x, x)) (\ch -> (ch, fst ch))
  )

-- | Count observed values
countM :: (Ord a) => (a -> Map.Map a Int, Moore (,) (Map.Map a Int) (->) a (Map.Map a Int))
countM =
  ( (`Map.singleton` 1),
    Channel (\(m, k) -> Map.insertWith (+) k 1 m) (\c -> (c, c))
  )

-- | Sum values of a key-value pair.
sumM :: (Ord a, Additive b) => ((a, b) -> Map.Map a b, Moore (,) (Map.Map a b) (->) (a, b) (Map.Map a b))
sumM =
  ( uncurry Map.singleton,
    Channel (\(m, (k, v)) -> Map.insertWith (+) k v m) (\c -> (c, c))
  )

-- | A rough Median.
-- The average absolute value of the stat is used to callibrate estimate drift towards the median
data Medianer a b = Medianer
  { medAbsSum :: a,
    medCount :: b,
    medianEst :: a
  }

-- | onlineL1' takes a function and turns it into a process whose step is an
-- incremental update of an (isomorphic) median statistic.
onlineL1 ::
  (Ord b, Field b, Absolute b) =>
  b ->
  b ->
  (a -> b) ->
  (b -> b) ->
  (a -> Medianer b b, Moore (,) (Medianer b b) (->) a b)
onlineL1 i d f g =
  ( inject,
    Channel (uncurry step) (\ch -> (ch, extract ch))
  )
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
maL1 :: (Ord a, Field a, Absolute a) => a -> a -> a -> (a -> Medianer a a, Moore (,) (Medianer a a) (->) a a)
maL1 i d r = onlineL1 i d id (* r)
{-# INLINEABLE maL1 #-}
