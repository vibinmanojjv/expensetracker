import System.IO
import System.Directory
import Data.List
import Control.Exception

fileName :: String
fileName = "expenses.txt"

-- Split helper
split :: Char -> String -> [String]
split _ [] = [""]
split c (x:xs)
 | x == c = "" : rest
 | otherwise = (x : head rest) : tail rest
 where rest = split c xs

-- Read entries safely
readEntries :: IO [String]
readEntries = do
 exists <- doesFileExist fileName
 if exists
    then fmap lines (readFile fileName)
    else return []

-- Add income
addIncome :: IO ()
addIncome = do
 putStr "Enter income amount: "
 amount <- getLine
 appendFile fileName ("INCOME," ++ amount ++ "\n")
 putStrLn "Income saved."

-- Add expense
addExpense :: IO ()
addExpense = do
 putStr "Enter category (Food/Travel/Bills/etc): "
 category <- getLine
 putStr "Enter expense amount: "
 amount <- getLine
 appendFile fileName ("EXPENSE," ++ category ++ "," ++ amount ++ "\n")
 putStrLn "Expense saved."

-- Add savings
addSavings :: IO ()
addSavings = do
 putStr "Enter savings amount: "
 amount <- getLine
 appendFile fileName ("SAVING," ++ amount ++ "\n")
 putStrLn "Savings recorded."

-- Monthly report
showReport :: IO ()
showReport = do
 entries <- readEntries

 let incomes = [read (p !! 1) :: Double
               | e <- entries,
               let p = split ',' e,
               head p == "INCOME"]

 let expenses = [read (p !! 2) :: Double
                | e <- entries,
                let p = split ',' e,
                head p == "EXPENSE"]

 let savings = [read (p !! 1) :: Double
               | e <- entries,
               let p = split ',' e,
               head p == "SAVING"]

 let totalIncome = sum incomes
 let totalExpense = sum expenses
 let totalSavings = sum savings
 let balance = totalIncome - totalExpense - totalSavings

 putStrLn "\n===== Monthly Report ====="
 putStrLn ("Total Income  : " ++ show totalIncome)
 putStrLn ("Total Expense : " ++ show totalExpense)
 putStrLn ("Total Savings : " ++ show totalSavings)
 putStrLn ("Balance       : " ++ show balance)

-- Category report
categoryReport :: IO ()
categoryReport = do
 entries <- readEntries

 let expenses = [(p !! 1, read (p !! 2) :: Double)
                | e <- entries,
                let p = split ',' e,
                head p == "EXPENSE"]

 let grouped =
       map (\xs -> (fst (head xs), sum (map snd xs)))
       (groupBy (\a b -> fst a == fst b) (sort expenses))

 putStrLn "\nExpense by Category:"
 mapM_ (\(c,v) -> putStrLn (c ++ " : " ++ show v)) grouped

-- Show transactions
showTransactions :: IO ()
showTransactions = do
 entries <- readEntries
 putStrLn "\nTransaction History:"
 mapM_ putStrLn (zipWith (\i e -> show i ++ ". " ++ e) [1..] entries)

-- Delete transaction
deleteTransaction :: IO ()
deleteTransaction = do
 entries <- readEntries
 showTransactions
 putStr "Enter transaction number to delete: "
 n <- readLn
 let updated = take (n-1) entries ++ drop n entries
 writeFile fileName (unlines updated)
 putStrLn "Transaction deleted."

-- Budget check
checkBudget :: IO ()
checkBudget = do
 putStr "Enter monthly budget: "
 budget <- readLn
 entries <- readEntries

 let expenses = [read (p !! 2) :: Double
                | e <- entries,
                let p = split ',' e,
                head p == "EXPENSE"]

 let total = sum expenses

 if total > budget
    then putStrLn "⚠ Budget exceeded!"
    else putStrLn "Budget within limit."

-- Menu
menu :: IO ()
menu = do
 putStrLn "\n==== Personal Expense Tracker ===="
 putStrLn "1. Add Income"
 putStrLn "2. Add Expense"
 putStrLn "3. Add Savings"
 putStrLn "4. Monthly Report"
 putStrLn "5. Category Report"
 putStrLn "6. Show Transactions"
 putStrLn "7. Delete Transaction"
 putStrLn "8. Budget Check"
 putStrLn "9. Exit"
 putStr "Choose option: "

 choice <- getLine

 case choice of
   "1" -> addIncome >> menu
   "2" -> addExpense >> menu
   "3" -> addSavings >> menu
   "4" -> showReport >> menu
   "5" -> categoryReport >> menu
   "6" -> showTransactions >> menu
   "7" -> deleteTransaction >> menu
   "8" -> checkBudget >> menu
   "9" -> putStrLn "Goodbye!"
   _   -> putStrLn "Invalid choice." >> menu

main :: IO ()
main = menu