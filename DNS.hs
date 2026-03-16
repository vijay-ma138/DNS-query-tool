module Main where

import Data.Char (ord)

data DNSHeader = DNSHeader Int Int Int Int

data DNSAnswer = DNSAnswer String String Int String

defaultHeader :: DNSHeader
defaultHeader = DNSHeader 0xABCD 0x0100 1 0

buildQuery :: String -> String
buildQuery domain =
  "DNS Query Packet for: " ++ domain ++ "\n" ++
  "Header  (hex): " ++ encodeHeader defaultHeader ++ "\n" ++
  "Question(hex): " ++ encodeQuestion domain ++ "\n" ++
  "Name Encoding: " ++ showNameEncoding domain

encodeHeader :: DNSHeader -> String
encodeHeader (DNSHeader did flg qd _an) =
  unwords
    [ toHex2 (did `div` 256), toHex2 (did `mod` 256)
    , toHex2 (flg `div` 256), toHex2 (flg `mod` 256)
    , toHex2 qd, "00"
    , "00", "00"
    , "00", "00"
    , "00", "00"
    ]

encodeQuestion :: String -> String
encodeQuestion domain =
  let labels    = splitOn '.' domain
      nameBytes = concatMap encodeLabel labels ++ [0]
      allBytes  = nameBytes ++ [0, 1, 0, 1]
  in  unwords (map toHex2 allBytes)

encodeLabel :: String -> [Int]
encodeLabel lbl = length lbl : map ord lbl

showNameEncoding :: String -> String
showNameEncoding domain =
  let labels = splitOn '.' domain
      showLabel l =
        "\\x" ++ toHex2 (length l) ++
        concatMap (\c -> "\\x" ++ toHex2 (ord c)) l
  in  concatMap showLabel labels ++ "\\x00"

dnsDatabase :: [(String, String, Int)]
dnsDatabase =
  [ ("google.com",        "142.250.195.46",  300)
  , ("youtube.com",       "142.250.72.142",  300)
  , ("haskell.org",       "173.230.145.138", 3600)
  , ("github.com",        "140.82.121.4",    60)
  , ("wikipedia.org",     "103.102.166.224", 600)
  , ("facebook.com",      "157.240.241.35",  300)
  , ("amazon.com",        "54.239.28.85",    60)
  , ("reddit.com",        "151.101.193.140", 300)
  , ("stackoverflow.com", "151.101.193.69",  300)
  , ("openai.com",        "104.18.32.47",    300)
  ]

simulateDNSQuery :: String -> Either String DNSAnswer
simulateDNSQuery domain =
  case lookupDomain domain dnsDatabase of
    Just (ip, ttl) -> Right (DNSAnswer domain "A" ttl ip)
    Nothing        -> Left ("NXDOMAIN: " ++ domain ++ " not found")

lookupDomain :: String -> [(String, String, Int)] -> Maybe (String, Int)
lookupDomain _ [] = Nothing
lookupDomain key ((k, v, t) : rest)
  | key == k  = Just (v, t)
  | otherwise = lookupDomain key rest

displayResponse :: DNSAnswer -> String
displayResponse (DNSAnswer name rtype ttl ip) =
  unlines
    [ "+-----------------------------------------+"
    , "|         DNS RESPONSE PACKET             |"
    , "+-----------------------------------------+"
    , "| Status  : NOERROR (rcode = 0)           |"
    , "| Answers : 1                             |"
    , "+-----------------------------------------+"
    , "| ANSWER SECTION:                         |"
    , "|  Name  : " ++ padRight 32 name                  ++ "|"
    , "|  Type  : " ++ padRight 32 rtype                 ++ "|"
    , "|  TTL   : " ++ padRight 32 (show ttl ++ "s")     ++ "|"
    , "|  IP    : " ++ padRight 32 ip                    ++ "|"
    , "+-----------------------------------------+"
    ]

splitOn :: Char -> String -> [String]
splitOn _ "" = []
splitOn c s  =
  let (w, rest) = break (== c) s
  in  w : case rest of
            []     -> []
            (_:xs) -> splitOn c xs

toHex2 :: Int -> String
toHex2 n =
  let h = "0123456789ABCDEF"
  in  [h !! ((n `div` 16) `mod` 16), h !! (n `mod` 16)]

padRight :: Int -> String -> String
padRight n s = take n (s ++ repeat ' ')

main :: IO ()
main = do
  putStrLn "+==========================================+"
  putStrLn "|      DNS QUERY TOOL  --  Haskell        |"
  putStrLn "| 23CSE212 Principles of Functional Lang  |"
  putStrLn "+==========================================+"
  putStrLn ""
  let testDomains = ["google.com", "haskell.org", "github.com", "unknown-xyz.com"]
  mapM_ runQuery testDomains

runQuery :: String -> IO ()
runQuery domain = do
  putStrLn (">> Querying 8.8.8.8 for: " ++ domain)
  putStrLn (buildQuery domain)
  case simulateDNSQuery domain of
    Left  err -> putStrLn ("!! " ++ err ++ "\n")
    Right ans -> putStr (displayResponse ans)
  putStrLn ""
