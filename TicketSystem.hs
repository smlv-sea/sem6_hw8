
-- Реализация префиксного дерева для хранения билетов

module TicketSystem (
    Ticket(..),        -- тип билета 
    TicketM,           -- монада для работы с деревом
    run,               -- запуск монады
    addLimitedM,       -- добавление билета на число поездок
    addTimedM,         -- добавление билета со сроком действия
    addUnlimitedM,     -- добавление бессрочного билета
    findM,             -- поиск билета по номеру
    countM,            -- количество билетов
    runTests           -- запуск тестов
) where

import Data.Char (isDigit)  

-- ============================================================
-- ТИПЫ ДАННЫХ
-- ============================================================

-- Тип билета: ограниченное число поездок / ограниченный срок / бессрочный
data TicketType = LimitedRides | Timed | Unlimited
    deriving (Show, Eq)

-- Билет содержит всю информацию о проездном документе
data Ticket = Ticket
    { number :: String      -- номер билета (12 цифр)
    , tType :: TicketType   -- тип билета
    , remaining :: Int      -- оставшееся количество поездок
    } deriving (Show, Eq)

--   Узел префиксного дерева 
--   Empty - пустой узел (нет билета, нет детей)
--   Node - узел, который может содержать билет и список детей
--   Дети хранятся как список пар (символ, ребенок-узел)
data Trie = Empty | Node (Maybe Ticket) [(Char, Trie)]
    deriving (Show)

-- ============================================================
-- ВСПОМОГАТЕЛЬНЫЕ ФУНКЦИИ 
-- ============================================================

--  Пустое дерево (начальное состояние)
empty :: Trie
empty = Empty

--  Проверка корректности номера билета (строка из 12 цифр)
valid :: String -> Bool
valid s = length s == 12 && all isDigit s

-- Вставка билета в дерево по номеру
--   Рекурсивно обходим дерево, создавая недостающие узлы
insert :: Trie -> String -> Ticket -> Trie
insert Empty [] ticket = Node (Just ticket) []   -- конец ключа: создаём узел с билетом
insert (Node v ch) [] _ = Node v ch              -- конец ключа: билет уже есть
insert trie (c:cs) ticket =
    case lookup c (children trie) of
        Just child ->                              -- ребёнок с таким символом существует
            let newChild = insert child cs ticket  -- рекурсивно вставляем в ребёнка
                newChildren = (c, newChild) : filter ((/= c) . fst) (children trie)
                -- обновляем список детей: заменяем старого ребёнка на нового
            in Node (value trie) newChildren
        Nothing ->                                   -- ребёнка нет - создаём
            Node (value trie) ((c, insert Empty cs ticket) : children trie)
  where
    -- Получить билет из узла
    value Empty = Nothing
    value (Node v _) = v
    -- Получить список детей узла
    children Empty = []
    children (Node _ ch) = ch

--  Поиск билета по номеру
--   Рекурсивно спускается по дереву, следуя символам номера
find :: Trie -> String -> Maybe Ticket
find Empty _ = Nothing                    -- пустое дерево - билета нет
find (Node v _) [] = v                    -- дошли до конца номера - возвращаем билет
find (Node _ ch) (c:cs) =
    case lookup c ch of
        Just child -> find child cs       -- идём дальше по дереву
        Nothing -> Nothing                -- нет пути - билета нет

-- Количество билетов в дереве
count :: Trie -> Int
count Empty = 0
count (Node v ch) = (if v == Nothing then 0 else 1) + sum (map (count . snd) ch)

-- ============================================================
-- МОНАДА 
-- ============================================================

newtype TicketM a = M { runM :: Trie -> (Maybe a, Trie) }

--  Functor: позволяет применить функцию к результату в контексте
--   fmap :: (a -> b) -> TicketM a -> TicketM b
instance Functor TicketM where
    fmap f (M g) = M $ \s -> case g s of
        (Just x, newS) -> (Just (f x), newS)  
        (Nothing, newS) -> (Nothing, newS)     


instance Applicative TicketM where
    pure x = M $ \s -> (Just x, s)           -- значение в контексте, состояние не меняется
    (M f) <*> (M x) = M $ \s -> case f s of
        (Just f', s1) -> case x s1 of
            (Just x', s2) -> (Just (f' x'), s2)  -- оба успешны
            (Nothing, s2) -> (Nothing, s2)       -- ошибка во втором
        (Nothing, s1) -> (Nothing, s1)           -- ошибка в первом


instance Monad TicketM where
    return = pure
    (M g) >>= f = M $ \s -> case g s of
        (Just x, newS) -> runM (f x) newS   
        (Nothing, newS) -> (Nothing, newS)  

--  Запуск монады с начальным пустым деревом
run :: TicketM a -> Maybe a
run m = fst (runM m empty)

--  Добавление билета типа LimitedRides 
addLimitedM :: String -> Int -> Int -> TicketM ()
addLimitedM num sale maxT = 
    if valid num && maxT > 0 && sale >= 0
        then M $ \trie -> (Just (), insert trie num (Ticket num LimitedRides maxT))
        else M $ \trie -> (Nothing, trie)  -- неверные параметры - ошибка

--  Добавление билета типа Timed 
addTimedM :: String -> Int -> Int -> TicketM ()
addTimedM num sale validity = 
    if valid num && validity > 0 && sale >= 0
        then M $ \trie -> (Just (), insert trie num (Ticket num Timed 1))
        else M $ \trie -> (Nothing, trie)

-- Добавление бессрочного билета
addUnlimitedM :: String -> String -> TicketM ()
addUnlimitedM num reason = 
    if valid num && not (null reason)
        then M $ \trie -> (Just (), insert trie num (Ticket num Unlimited 0))
        else M $ \trie -> (Nothing, trie)

--  Поиск билета по номеру в монаде
findM :: String -> TicketM (Maybe Ticket)
findM num = M $ \trie -> (Just (find trie num), trie)

-- Получение количества билетов в монаде
countM :: TicketM Int
countM = M $ \trie -> (Just (count trie), trie)

-- ============================================================
-- ТЕСТЫ (только для операции добавления)
-- ============================================================

-- | Запуск всех тестов
--   Проверяют: добавление билетов, поиск, работу с пустым деревом
runTests :: IO ()
runTests = do
    putStrLn "\n========== ТЕСТЫ ==========\n"
    
    -- Тест 1: добавление одного билета
    putStrLn "1. Добавление одного билета:"
    let test1 = do
            addLimitedM "111111111111" 1000 3
            countM
    case run test1 of
        Just 1 -> putStrLn " Успешно добавлен 1 билет"
        Just c -> putStrLn $ " Ожидалось 1, получено " ++ show c
        Nothing -> putStrLn " Ошибка при добавлении"
    
    -- Тест 2: добавление двух билетов
    putStrLn "\n2. Добавление двух билетов:"
    let test2 = do
            addLimitedM "222222222222" 1000 5
            addTimedM "333333333333" 2000 3600
            countM
    case run test2 of
        Just 2 -> putStrLn " Успешно добавлено 2 билета"
        Just c -> putStrLn $ " Ожидалось 2, получено " ++ show c
        Nothing -> putStrLn " Ошибка при добавлении"
    
    -- Тест 3: добавление трёх билетов разных типов
    putStrLn "\n3. Добавление трёх билетов разных типов:"
    let test3 = do
            addLimitedM "444444444444" 1000 5
            addTimedM "555555555555" 2000 3600
            addUnlimitedM "666666666666" "VIP"
            countM
    case run test3 of
        Just 3 -> putStrLn " Успешно добавлено 3 билета"
        Just c -> putStrLn $ " Ожидалось 3, получено " ++ show c
        Nothing -> putStrLn " Ошибка при добавлении"
    
    -- Тест 4: проверка поиска после добавления
    putStrLn "\n4. Поиск билета после добавления:"
    let test4 = do
            addLimitedM "677777777777" 1000 3
            findM "677777777777"
    case run test4 of
        Just (Just t) -> putStrLn $ " Билет найден: " ++ show t
        Just Nothing -> putStrLn " Билет не найден"
        Nothing -> putStrLn " Ошибка при выполнении"
    
    -- Тест 5: проверка поиска в пустом дереве
    putStrLn "\n5. Поиск в пустом дереве:"
    let test5 = findM "999999999999"
    case run test5 of
        Just Nothing -> putStrLn " Билет не найден "
        Just (Just _) -> putStrLn " Найден несуществующий билет"
        Nothing -> putStrLn " Ошибка при выполнении"
    
    putStrLn "\n========== ТЕСТЫ ЗАВЕРШЕНЫ ==========\n"