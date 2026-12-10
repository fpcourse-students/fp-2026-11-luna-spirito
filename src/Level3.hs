-- | Челлендж. Состояние внешнего мира, окружение и ошибки.
module Level3 where

import Control.Monad (ap, void)
import MetaUtils
import System.Environment (getArgs)
import Level1 (catOptions)


-- 3.1. SuperMonad для cat.
--
-- Иногда для написания приложения требуется более могущественный язык, в котором
-- есть не только один эффект (e.g. состояние), а сразу куча разных эффектов.
-- Далее в курсе мы разберём способы инкрементального конструирования такого
-- языка из нескольких готовых языков. Однако пока мы можем пойти другим путём
-- и завести одну большую супер-монаду, которая умеет всё, что нужно!
--
-- Для данного типа SuperMonad напишите экземпляры Functor, Applicative и Monad
-- и реализуйте операции ниже. После superThrow оставшиеся действия пропускаются.
-- superLocal меняет окружение только на время вложенного действия.
-- Реализуйте на этом языке cat из задачи 1.4 с теми же аргументами и выводом.
-- Для ручной проверки запустите в GHCi, например:
--   withArgs ["-n", "app/Main.hs"] mainSuperCat

newtype SuperMonad env err a = SuperMonad
  { runSuperMonad :: env -> IO (Either err a)
  }

instance Functor (SuperMonad env err) where
  fmap f (SuperMonad x) = SuperMonad $ (fmap $ fmap $ fmap f) x

instance Applicative (SuperMonad env err) where
  pure x = SuperMonad $ pure $ pure $ pure x
  f <*> a = SuperMonad \env ->
    runSuperMonad f env >>= \case
      Left e -> pure $ Left e
      Right f' -> fmap f' <$> runSuperMonad a env

instance Monad (SuperMonad env err) where
  SuperMonad aM >>= f = SuperMonad \env -> do
    a <- aM env
    case a of
      Left e -> pure $ Left e
      Right x -> runSuperMonad (f x) env

liftIO :: IO a -> SuperMonad env err a
liftIO act = SuperMonad \_env -> Right <$> act

superAsks :: (env -> a) -> SuperMonad env err a
superAsks f = SuperMonad $ pure . Right . f

superLocal :: (env -> env') -> SuperMonad env' err a -> SuperMonad env err a
superLocal f act = SuperMonad $ runSuperMonad act . f

superThrow :: err -> SuperMonad env err a
superThrow err = SuperMonad \_env -> pure $ Left err

superCat :: SuperMonad [String] err ()
superCat = do
  (path, n) <- superAsks catOptions
  content <- liftIO $ maybe getContents readFile path
  liftIO $ if n
    then do
      let showline (i :: Int, x) = "\t" <> show i <> "\t" <> x
      putStr $ unlines $ fmap showline $ zip [1..] $ lines content
    else putStr content

mainSuperCat :: IO ()
mainSuperCat = getArgs >>= void . runSuperMonad superCat
