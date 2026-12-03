{-# LINE 1 "Literals.curly" #-}
{-# LANGUAGE BinaryLiterals, HexFloatLiterals, LexicalNegation, NumericUnderscores #-}{-# COLUMN 1 #-}{-# LANGUAGE NegativeLiterals #-}

module Main (main) where {

   ints :: [Integer];{-# COLUMN 4 #-}ints              = [
  0,
  42,
  0x1F,
  0XfF,
  0o17,
  0O17,
  0b101,
  0B11,
  1_000_000,
  0x_ff_ff,
  0b_1010,
  0o_7
];
   dbls :: [Double];{-# COLUMN 4 #-}dbls             = [1.5, 1e3, 1.5e-3, 2E+2, 1_000.000_1, 0x1.8p1, 0.0, -0.0];
   chs :: String;{-# COLUMN 4 #-}chs           = [
  'a',
  '\n',
  '\t',
  '\\',
  '\'',
  '"',
  '\65',
  '\x41',
  '\o101',
  '\NUL',
  '\SOH',
  '\^A',
  '\DEL',
  '\1234',
  'λ',
  '\SP',
  '\^@',
  '\^[',
  '\^\',
  '\^]',
  '\^^',
  '\^_'
];
   strs :: [String];{-# COLUMN 4 #-}strs             = [
  "",
  "a\"b",
  "tab\there",
  "\1234\&5",
  "\SOH\&H",
  "\SO\&H",
  "gap \
     \continues",
  "\x41\x42",
  "uni λ → ∀",
  "\^A\^Z",
  "// not a comment",
  "/* nor this */",
  "-- nor",
  "{- x -}",
  "a\
\b",
  "\\",
  "'",
  "\a\b\f\n\r\t\v"
];
    big::Integer;{-# COLUMN 5 #-}big          = 123456789012345678901234567890;
    neg::[Int];{-# COLUMN 5 #-}neg        = [-1, 3 - -1, -0x10];
    negd::Double;{-# COLUMN 5 #-}negd         = -1.5e2;

   main :: IO ();{-# COLUMN 4 #-}main       = do{
  print ints;
  print dbls;
  print chs;
  mapM_ print  strs;
  print big;
  print neg;
  print negd;
  print((minBound ::Int) == -9223372036854775808)
}
}
