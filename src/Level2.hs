-- | Упражнения с состоянием и вводом-выводом.
module Level2 where

import Control.SimpleMonad
import Data.Bool (bool)
import Data.Functor ((<&>))
import Data.IORef
import MetaUtils
import System.Random (StdGen, mkStdGen, uniform)
import System.IO.Error (modifyIOError)
import Control.Monad (when)


-- 2.1. Первая ошибка.
--
-- Допишите экземпляр Monad для вычислений с ошибкой.
-- При Err сохраните первую ошибку. При Ok продолжите с полученным значением.

data Res e a = Err e | Ok a
  deriving (Show, Eq, Functor)

instance Applicative (Res e) where
  pure = Ok
  functions <*> value = case functions of
    Err e -> Err e
    Ok f -> fmap f value

instance Monad (Res e) where
  a >>= f = case a of
    Err e -> Err e
    Ok x -> f x

-- 2.2. Локальное окружение через State.
--
-- Реализуйте local с помощью State. Вложенная программа начинается
-- с изменённым окружением; после её завершения продолжение должно видеть
-- прежнее окружение. Верните результат вложенной программы.

type StateReader e a = State e a

stateLocal :: (e -> e) -> StateReader e a -> StateReader e a
stateLocal f act = do
  ctx0 <- get
  put $ f ctx0
  act <* put ctx0

-- 2.3. Журнал вложенного действия.
--
-- Выход Writer хранится в ячейке State. Операция stateTell добавляет
-- запись к журналу. Реализуйте stateListen: верните результат вложенного
-- действия и только его записи. Во внешнем журнале должны сохраниться
-- все записи в исходном порядке. Моноид может быть некоммутативным.

type StateWriter w a = State w a

stateTell :: Monoid w => w -> StateWriter w ()
stateTell entry = modify (<> entry)

stateListen :: Monoid w => StateWriter w a -> StateWriter w (a, w)
stateListen act = do
  journal0 <- get
  put mempty
  res <- act
  j <- get
  put $ journal0 <> j
  pure (res, j)

-- 2.4. Числа Фибоначчи через IORef.
--
-- Дан код на Си:
--   int fib(int n) {
--       int prev = 0;
--       int curr = 1;
--       while (n > 0) {
--           int tmp = prev + curr;
--           prev = curr;
--           curr = tmp;
--           --n;
--       }
--       return prev;
--   }
-- Хотим его оттранслировать в Haskell напрямую. Для этого воспользуемся `IORef`.

-- Функция, которая выполняет указанное вычисление до тех пор, пока условие не
-- перестанет быть истинным.
whileM_
  :: Monad m
  => m Bool -- Вычисление, возвращающее условие цикла.
  -> m a    -- Тело цикла.
  -> m ()   -- Эффекты вычисления.
whileM_ condM actM = do
  cond <- condM
  when cond $ actM *> whileM_ condM actM

-- Функция, которая уменьшает значение в заданной ячейке памяти на единицу.
decrementIORef :: Num n => IORef n -> IO ()
decrementIORef = (`modifyIORef'` (\x -> x-1))

-- Функция, вычисляющая n-ое число Фибоначчи с использованием `IORef`.
fibIO :: Int -> IO Integer
fibIO n0 = do
  prev <- newIORef 0
  curr <- newIORef 1
  n <- newIORef n0
  whileM_ ((> 0) <$> readIORef n) do
    tmp <- (+) <$> readIORef prev <*> readIORef curr
    writeIORef prev =<< readIORef curr
    writeIORef curr tmp
    decrementIORef n
  readIORef prev

-- 2.5. Два шага генератора.
--
-- Генератор StdGen неизменяем. uniform g возвращает число и новый
-- генератор. Что произойдёт, если дважды передать один и тот же g?
-- Реализуйте nextInt и получите два последовательных числа в drawPair.
-- Оба числа должны принадлежать одной последовательности с данным зерном.

newtype MonadRandom a = MonadRandom (State StdGen a)
  deriving newtype (Functor, Applicative, Monad)

runMonadRandom :: MonadRandom a -> Int -> (a, StdGen)
runMonadRandom (MonadRandom action) seed = runState action (mkStdGen seed)

nextInt :: MonadRandom Int
nextInt = MonadRandom do
  (num, st) <- gets uniform
  put st
  pure num

drawPair :: MonadRandom (Int, Int)
drawPair = (,) <$> nextInt <*> nextInt
