module Interpreter (interpret) where

import Language

import Graphics.Rendering.Cairo hiding (x)

type Data = [PSExpr]
type Execution = [PSExpr]

data State = State {
    execution :: Execution,    
    value :: Data,    
    dictionary :: [Dictionary]  
} deriving (Show)

emptyState = State [] [] [[], sysdict]

interpret :: PSExpr -> Render (Result State)
interpret (PSProcedure p) = interpretHelper (State p [] [[], sysdict])
interpret _ = return $ Left ("Error", emptyState)

lookupHelper :: String -> [Dictionary] -> Maybe PSExpr
lookupHelper [] _ = Nothing
lookupHelper _ [] = Nothing
lookupHelper s (d:ds) = case (lookup s d) of
  Nothing -> lookupHelper s ds
  Just op -> Just op

interpretHelper :: State -> Render (Result State)
interpretHelper (State [] vs ds) = return $ Right (State [] vs ds)
interpretHelper (State ((PSInt i):xs) vs ds) = interpretHelper (State xs ((PSInt i):vs) ds)
interpretHelper (State ((PSReal r):xs) vs ds) = interpretHelper (State xs ((PSReal r):vs) ds)
interpretHelper (State ((PSBoolean b):xs) vs ds) = interpretHelper (State xs ((PSBoolean b):vs) ds)
interpretHelper (State ((PSArray arr):xs) vs ds) = interpretHelper (State xs ((PSArray arr):vs) ds)
interpretHelper (State ((PSProcedure p):xs) vs ds) = interpretHelper (State xs ((PSProcedure p):vs) ds)
interpretHelper (State ((PSLiteralName name):xs) vs ds) = interpretHelper (State xs ((PSLiteralName name):vs) ds)
-- PSdup
interpretHelper (State ((PSOp PSdup) : xs) [] ds) = return $ Left ("Error", State ((PSOp PSdup) : xs) [] ds)
interpretHelper (State ((PSOp PSdup) : xs) (y : ys) ds) = interpretHelper $ State xs (y : y : ys) ds
-- PSpop
interpretHelper (State ((PSOp PSpop) : xs) [] ds) = return $ Left ("Error", State ((PSOp PSpop) : xs) [] ds)
interpretHelper (State ((PSOp PSpop) : xs) (y : ys) ds) = interpretHelper $ State xs ys ds
-- PSexch
interpretHelper (State ((PSOp PSexch) : xs) [] ds) = return $ Left ("Error", State ((PSOp PSexch) : xs) [] ds)
interpretHelper (State ((PSOp PSexch) : xs) (y:[]) ds) = return $ Left ("Error", State ((PSOp PSexch) : xs) (y:[]) ds)
interpretHelper (State ((PSOp PSexch) : xs) (y1:y2:ys) ds) = interpretHelper $ State xs (y2:y1:ys) ds
-- PSadd
interpretHelper (State ((PSOp PSadd) : xs) [] ds) = return $ Left ("Error", State ((PSOp PSadd) : xs) [] ds)
interpretHelper (State ((PSOp PSadd) : xs) (y:[]) ds) = return $ Left ("Error", State ((PSOp PSadd) : xs) (y:[]) ds)
interpretHelper (State ((PSOp PSadd) : xs) (y1 : y2 : ys) ds) = case (toDouble y1, toDouble y2) of 
  (Just d1, Just d2) -> interpretHelper $ State xs (PSReal (d1 + d2) : ys) ds
  _ -> return $ Left ("Error", State ((PSOp PSadd) : xs) (y1 : y2 : ys) ds)
-- PSsub
interpretHelper (State ((PSOp PSsub) : xs) [] ds) = return $ Left ("Error", State ((PSOp PSsub) : xs) [] ds)
interpretHelper (State ((PSOp PSsub) : xs) (y:[]) ds) = return $ Left ("Error", State ((PSOp PSsub) : xs) (y:[]) ds)
interpretHelper (State ((PSOp PSsub) : xs) (y1 : y2 : ys) ds) = case (toDouble y1, toDouble y2) of 
  (Just d1, Just d2) -> interpretHelper $ State xs (PSReal (d2 - d1) : ys) ds
  _ -> return $ Left ("Error", State ((PSOp PSsub) : xs) (y1 : y2 : ys) ds)
-- PSmul
interpretHelper (State ((PSOp PSmul) : xs) [] ds) = return $ Left ("Error", State ((PSOp PSmul) : xs) [] ds)
interpretHelper (State ((PSOp PSmul) : xs) (y:[]) ds) = return $ Left ("Error", State ((PSOp PSmul) : xs) (y:[]) ds)
interpretHelper (State ((PSOp PSmul) : xs) (y1 : y2 : ys) ds) = case (y1, y2) of 
  (PSInt i1, PSInt i2) -> interpretHelper $ State xs (PSInt (i1 * i2) : ys) ds
  (PSReal d1, PSReal d2) -> interpretHelper $ State xs (PSReal (d1 * d2) : ys) ds
  (PSReal d1, PSInt d2) -> interpretHelper $ State xs (PSReal (d1 * fromIntegral d2) : ys) ds
  (PSInt d1, PSReal d2) -> interpretHelper $ State xs (PSReal (fromIntegral d1 * d2) : ys) ds
  _ -> return $ Left ("Error", State ((PSOp PSmul) : xs) (y1 : y2 : ys) ds)
-- PSdiv
interpretHelper (State ((PSOp PSdiv) : xs) [] ds) = return $ Left ("Error", State ((PSOp PSdiv) : xs) [] ds)
interpretHelper (State ((PSOp PSdiv) : xs) (y:[]) ds) = return $ Left ("Error", State ((PSOp PSdiv) : xs) (y:[]) ds)
interpretHelper (State ((PSOp PSdiv) : xs) (y1 : y2 : ys) ds) = case (y1, y2) of 
  (PSInt i1, PSInt i2) -> interpretHelper $ State xs (PSReal ((fromIntegral i2) / (fromIntegral i1)) : ys) ds
  (PSReal d1, PSReal d2) -> interpretHelper $ State xs (PSReal (d2 / d1) : ys) ds
  _ -> return $ Left ("Error", State ((PSOp PSdiv) : xs) (y1 : y2 : ys) ds)
-- PSneg
interpretHelper (State ((PSOp PSneg) : xs) [] ds) = return $ Left ("Error", State ((PSOp PSneg) : xs) [] ds)
interpretHelper (State ((PSOp PSneg) : xs) (y : ys) ds) = case y of
  (PSInt i) -> interpretHelper $ State xs (PSInt (negate i) : ys) ds 
  (PSReal i) -> interpretHelper $ State xs (PSReal (negate i) : ys) ds 
  _ -> return $ Left ("Error", State ((PSOp PSneg) : xs) (y : ys) ds)
-- PSeq
interpretHelper (State ((PSOp PSeq) : xs) [] ds) = return $ Left ("Error", State ((PSOp PSeq) : xs) [] ds)
interpretHelper (State ((PSOp PSeq) : xs) (y:[]) ds) = return $ Left ("Error", State ((PSOp PSeq) : xs) (y:[]) ds)
interpretHelper (State ((PSOp PSeq) : xs) (y1 : y2 : ys) ds) = case (y1, y2) of 
  (PSInt i1, PSInt i2) -> interpretHelper $ State xs (PSBoolean (i1 == i2) : ys) ds
  (PSReal d1, PSReal d2) -> interpretHelper $ State xs (PSBoolean (d1 == d2) : ys) ds
  _ -> return $ Left ("Error", State ((PSOp PSeq) : xs) (y1 : y2 : ys) ds)
-- PSne
interpretHelper (State ((PSOp PSne) : xs) [] ds) = return $ Left ("Error", State ((PSOp PSne) : xs) [] ds)
interpretHelper (State ((PSOp PSne) : xs) (y:[]) ds) = return $ Left ("Error", State ((PSOp PSne) : xs) (y:[]) ds)
interpretHelper (State ((PSOp PSne) : xs) (y1 : y2 : ys) ds) = case (y1, y2) of 
  (PSInt i1, PSInt i2) -> interpretHelper $ State xs (PSBoolean (i1 /= i2) : ys) ds
  (PSReal d1, PSReal d2) -> interpretHelper $ State xs (PSBoolean (d1 /= d2) : ys) ds
  _ -> return $ Left ("Error", State ((PSOp PSne) : xs) (y1 : y2 : ys) ds)
-- PSgt
interpretHelper (State ((PSOp PSgt) : xs) [] ds) = return $ Left ("Error", State ((PSOp PSgt) : xs) [] ds)
interpretHelper (State ((PSOp PSgt) : xs) (y:[]) ds) = return $ Left ("Error", State ((PSOp PSgt) : xs) (y:[]) ds)
interpretHelper (State ((PSOp PSgt) : xs) (y1 : y2 : ys) ds) = case (y1, y2) of 
  (PSInt i1, PSInt i2) -> interpretHelper $ State xs (PSBoolean (i2 > i1) : ys) ds
  (PSReal d1, PSReal d2) -> interpretHelper $ State xs (PSBoolean (d2 > d1) : ys) ds
  _ -> return $ Left ("Error", State ((PSOp PSgt) : xs) (y1 : y2 : ys) ds)
-- PSge
interpretHelper (State ((PSOp PSge) : xs) [] ds) = return $ Left ("Error", State ((PSOp PSge) : xs) [] ds)
interpretHelper (State ((PSOp PSge) : xs) (y:[]) ds) = return $ Left ("Error", State ((PSOp PSge) : xs) (y:[]) ds)
interpretHelper (State ((PSOp PSge) : xs) (y1 : y2 : ys) ds) = case (y1, y2) of 
  (PSInt i1, PSInt i2) -> interpretHelper $ State xs (PSBoolean (i2 >= i1) : ys) ds
  (PSReal d1, PSReal d2) -> interpretHelper $ State xs (PSBoolean (d2 >= d1) : ys) ds
  _ -> return $ Left ("Error", State ((PSOp PSge) : xs) (y1 : y2 : ys) ds)
-- PSlt
interpretHelper (State ((PSOp PSlt) : xs) [] ds) = return $ Left ("Error", State ((PSOp PSlt) : xs) [] ds)
interpretHelper (State ((PSOp PSlt) : xs) (y:[]) ds) = return $ Left ("Error", State ((PSOp PSlt) : xs) (y:[]) ds)
interpretHelper (State ((PSOp PSlt) : xs) (y1 : y2 : ys) ds) = case (y1, y2) of 
  (PSInt i1, PSInt i2) -> interpretHelper $ State xs (PSBoolean (i2 < i1) : ys) ds
  (PSReal d1, PSReal d2) -> interpretHelper $ State xs (PSBoolean (d2 < d1) : ys) ds
  _ -> return $ Left ("Error", State ((PSOp PSlt) : xs) (y1 : y2 : ys) ds)
-- PSle
interpretHelper (State ((PSOp PSle) : xs) [] ds) = return $ Left ("Error", State ((PSOp PSle) : xs) [] ds)
interpretHelper (State ((PSOp PSle) : xs) (y:[]) ds) = return $ Left ("Error", State ((PSOp PSle) : xs) (y:[]) ds)
interpretHelper (State ((PSOp PSle) : xs) (y1 : y2 : ys) ds) = case (y1, y2) of 
  (PSInt i1, PSInt i2) -> interpretHelper $ State xs (PSBoolean (i2 <= i1) : ys) ds
  (PSReal d1, PSReal d2) -> interpretHelper $ State xs (PSBoolean (d2 <= d1) : ys) ds
  _ -> return $ Left ("Error", State ((PSOp PSle) : xs) (y1 : y2 : ys) ds)
-- PSifelse
interpretHelper (State ((PSOp PSifelse) : xs) [] ds) = return $ Left ("Error", State ((PSOp PSifelse) : xs) [] ds)
interpretHelper (State ((PSOp PSifelse) : xs) (y:[]) ds) = return $ Left ("Error", State ((PSOp PSifelse) : xs) (y:[]) ds)
interpretHelper (State ((PSOp PSifelse) : xs) (y1:y2:[]) ds) = return $ Left ("Error", State ((PSOp PSifelse) : xs) (y1:y2:[]) ds)
interpretHelper (State ((PSOp PSifelse) : xs) (y1:y2:y3:ys) ds) = case (y3, y2, y1) of
  (PSBoolean True, PSProcedure p, _) -> interpretHelper $ State (p ++ xs) ys ds
  (PSBoolean True, e, _) -> interpretHelper $ State (e:xs) ys ds
  (PSBoolean False, _, PSProcedure p) -> interpretHelper $ State (p ++ xs) ys ds
  (PSBoolean False, _, e) -> interpretHelper $ State (e:xs) ys ds
  _ -> return $ Left ("Error", State ((PSOp PSifelse) : xs) (y1:y2:y3:ys) ds)
-- PSrepeat
interpretHelper (State ((PSOp PSrepeat) : xs) [] ds) = return $ Left ("Error", State ((PSOp PSrepeat) : xs) [] ds)
interpretHelper (State ((PSOp PSrepeat) : xs) (y:[]) ds) = return $ Left ("Error", State ((PSOp PSrepeat) : xs) (y:[]) ds)
interpretHelper (State ((PSOp PSrepeat) : xs) (y1:y2:ys) ds) = case (y2, y1) of
  (PSInt i, PSProcedure p) -> interpretHelper $ State ((concat (replicate i p) ++ xs)) ys ds
  _ -> return $ Left ("Error", State ((PSOp PSrepeat) : xs) (y1:y2:ys) ds)
-- PSfill
interpretHelper (State ((PSOp PSfill):xs) vs ds) = do
  fill
  interpretHelper $ State xs vs ds
-- PSstroke
interpretHelper (State ((PSOp PSstroke):xs) vs ds) = do
  stroke
  interpretHelper $ State xs vs ds
-- PSnewpath
interpretHelper (State ((PSOp PSnewpath):xs) vs ds) = do
  newPath
  interpretHelper $ State xs vs ds
-- PSmoveto
interpretHelper (State ((PSOp PSmoveto) : xs) [] ds) = return $ Left ("Error", State ((PSOp PSmoveto) : xs) [] ds)
interpretHelper (State ((PSOp PSmoveto) : xs) (y:[]) ds) = return $ Left ("Error", State ((PSOp PSmoveto) : xs) (y:[]) ds)
interpretHelper (State ((PSOp PSmoveto) : xs) (y1 : y2 : ys) ds) = case (y1, y2) of 
  (PSInt i1, PSInt i2) -> do 
    moveTo (fromIntegral i2) (fromIntegral i1)
    interpretHelper $ State xs ys ds
  (PSReal d1, PSReal d2) -> do
    moveTo d2 d1
    interpretHelper $ State xs ys ds
  (PSReal d1, PSInt i2) -> do
    moveTo (fromIntegral i2) d1
    interpretHelper $ State xs ys ds
  (PSInt i1, PSReal d2) -> do
    moveTo d2 (fromIntegral i1)
    interpretHelper $ State xs ys ds
  _ -> return $ Left ("Error", State ((PSOp PSmoveto) : xs) (y1 : y2 : ys) ds)
-- PSlineto
interpretHelper (State ((PSOp PSlineto) : xs) [] ds) = return $ Left ("Error", State ((PSOp PSlineto) : xs) [] ds)
interpretHelper (State ((PSOp PSlineto) : xs) (y:[]) ds) = return $ Left ("Error", State ((PSOp PSlineto) : xs) (y:[]) ds)
interpretHelper (State ((PSOp PSlineto) : xs) (y1 : y2 : ys) ds) = case (y1, y2) of 
  (PSInt i1, PSInt i2) -> do 
    lineTo (fromIntegral i2) (fromIntegral i1)
    interpretHelper $ State xs ys ds
  (PSReal d1, PSReal d2) -> do
    lineTo d2 d1
    interpretHelper $ State xs ys ds
  (PSInt d1, PSReal d2) -> do
    lineTo d2 (fromIntegral d1)
    interpretHelper $ State xs ys ds
  (PSReal d1, PSInt d2) -> do
    lineTo (fromIntegral d2) d1
    interpretHelper $ State xs ys ds
  _ -> return $ Left ("Error", State ((PSOp PSlineto) : xs) (y1 : y2 : ys) ds)
-- PSclosepath
interpretHelper (State ((PSOp PSclosepath):xs) vs ds) = do
  closePath
  interpretHelper $ State xs vs ds
-- PSsetlinewidth
interpretHelper (State ((PSOp PSsetlinewidth) : xs) [] ds) = return $ Left ("Error", State ((PSOp PSsetlinewidth) : xs) [] ds)
interpretHelper (State ((PSOp PSsetlinewidth) : xs) (y:ys) ds) = case y of
  PSInt i -> do 
    setLineWidth (fromIntegral i)
    interpretHelper $ State xs ys ds
  PSReal r -> do 
    setLineWidth r
    interpretHelper $ State xs ys ds
  _ -> return $ Left ("Error", State ((PSOp PSsetlinewidth) : xs) (y : ys) ds)
-- PSsetrgbcolor
interpretHelper (State ((PSOp PSsetrgbcolor) : xs) [] ds) =
  return $ Left ("Error: not enough arguments for setrgbcolor", State ((PSOp PSsetrgbcolor) : xs) [] ds)
interpretHelper (State ((PSOp PSsetrgbcolor) : xs) (y:[]) ds) =
  return $ Left ("Error: not enough arguments for setrgbcolor", State ((PSOp PSsetrgbcolor) : xs) (y:[]) ds)
interpretHelper (State ((PSOp PSsetrgbcolor) : xs) (y1:y2:[]) ds) =
  return $ Left ("Error: not enough arguments for setrgbcolor", State ((PSOp PSsetrgbcolor) : xs) (y1:y2:[]) ds)
interpretHelper (State ((PSOp PSsetrgbcolor) : xs) (y1 : y2 : y3 : ys) ds) =
  case (toDouble y1, toDouble y2, toDouble y3) of
    (Just d1, Just d2, Just d3) -> do
      setSourceRGB d3 d2 d1
      interpretHelper $ State xs ys ds
    _ -> return $ Left ("Error: invalid arguments for setrgbcolor", State ((PSOp PSsetrgbcolor) : xs) (y1 : y2 : y3 : ys) ds)

-- PSExecutableName
interpretHelper (State (PSExecutableName "dict":xs) (PSInt i : vs) ds) = interpretHelper $ State xs (PSDict [] : vs) ds
interpretHelper (State (PSExecutableName "dict":xs) vs ds) = return $ Left ("error", (State (PSExecutableName "dict":xs) vs ds))

interpretHelper (State (PSExecutableName "begin":xs) (PSDict dict:vs) ds) = interpretHelper $ State xs vs (dict:ds)
interpretHelper (State (PSExecutableName "begin":xs) vs ds) = return $ Left ("error", (State (PSExecutableName "begin":xs) vs ds))

interpretHelper (State (PSExecutableName "end":xs) vs []) = return $ Left ("error", (State (PSExecutableName "end":xs) vs []))
interpretHelper (State (PSExecutableName "end":xs) vs (d:ds)) = interpretHelper $ State xs vs ds

interpretHelper (State (PSExecutableName "def":xs) vs []) = return $ Left ("No dict", (State (PSExecutableName "def":xs) vs []))
interpretHelper (State (PSExecutableName "def":xs) (expr:PSLiteralName str:vs) (d:ds)) = interpretHelper $ State xs vs (([(str, expr)] ++ d):ds)
interpretHelper (State (PSExecutableName "def":xs) vs ds) = return $ Left ("Def cannot execute", (State (PSExecutableName "def":xs) vs ds))


interpretHelper (State ((PSDict d) : xs) vs ds) = interpretHelper $ State xs (PSDict d : vs) ds
interpretHelper (State ((PSExecutableName name) : xs) vs ds) = case (lookupHelper name ds) of 
  (Just (PSProcedure p)) -> interpretHelper $ State (p ++ xs) vs ds
  (Just e) -> interpretHelper $ State (e:xs) vs ds
  _ -> return $ Left ("Error", (State ((PSExecutableName name) : xs) vs ds))

-- PSsin
interpretHelper (State ((PSOp PSsin) : xs) [] ds) = return $ Left ("Error", State ((PSOp PSsin) : xs) [] ds)
interpretHelper (State ((PSOp PSsin) : xs) (angle : ys) ds) = case angle of 
  (PSInt i) -> 
    let radians = fromIntegral i * (pi / 180)
    in interpretHelper $ State xs (PSReal (sin radians) : ys) ds
  (PSReal r) -> 
    let radians = r * (pi / 180)
    in interpretHelper $ State xs (PSReal (sin radians) : ys) ds
  _ -> return $ Left ("Error", State ((PSOp PSsin) : xs) (angle : ys) ds)
--PScos
interpretHelper (State ((PSOp PScos) : xs) [] ds) = return $ Left ("Error", State ((PSOp PScos) : xs) [] ds)
interpretHelper (State ((PSOp PScos) : xs) (angle : ys) ds) = case angle of 
  (PSInt i) -> 
    let radians = fromIntegral i * (pi / 180)
    in interpretHelper $ State xs (PSReal (cos radians) : ys) ds
  (PSReal r) -> 
    let radians = r * (pi / 180)
    in interpretHelper $ State xs (PSReal (cos radians) : ys) ds
  _ -> return $ Left ("Error", State ((PSOp PScos) : xs) (angle : ys) ds)
--PSmod
interpretHelper (State ((PSOp PSmod) : xs) [] ds) = return $ Left ("Error", State ((PSOp PSmod) : xs) [] ds)
interpretHelper (State ((PSOp PSmod) : xs) (y:[]) ds) = return $ Left ("Error", State ((PSOp PSmod) : xs) (y:[]) ds)
interpretHelper (State ((PSOp PSmod) : xs) (y1 : y2 : ys) ds) = case (y1, y2) of
  (PSInt a, PSInt b) -> 
    if b == 0 
    then return $ Left ("Error", State ((PSOp PSmod) : xs) (y1 : y2 : ys) ds)
    else interpretHelper $ State xs (PSInt (b `mod` a) : ys) ds
  _ -> return $ Left ("Error", State ((PSOp PSmod) : xs) (y1 : y2 : ys) ds)
--PStruncate
interpretHelper (State ((PSOp PStruncate) : xs) [] ds) = return $ Left ("Error", State ((PSOp PStruncate) : xs) [] ds)
interpretHelper (State ((PSOp PStruncate) : xs) (y : ys) ds) = case y of
  (PSReal n) -> interpretHelper $ State xs (PSInt (truncate n) : ys) ds
  (PSInt n) -> interpretHelper $ State xs ((PSInt n) : ys) ds
  _ -> return $ Left ("Error", State ((PSOp PStruncate) : xs) (y : ys) ds)
--PSrotate
interpretHelper (State ((PSOp PSrotate) : xs) [] ds) = return $ Left ("Error", State ((PSOp PSrotate) : xs) [] ds)
interpretHelper (State ((PSOp PSrotate) : xs) (angle : vs) ds) = case angle of
  (PSReal deg) -> do
    let radians = deg * pi / 180
    rotate radians
    interpretHelper $ State xs vs ds
  (PSInt deg) -> do
    let radians = (fromIntegral deg) * (pi / 180)
    rotate radians
    interpretHelper $ State xs vs ds
  _ -> return $ Left ("Error", State ((PSOp PSrotate) : xs) (angle : vs) ds)
--PSgsave
interpretHelper (State ((PSOp PSgsave) : xs) vs ds) = do
  save
  interpretHelper $ State xs vs ds
--PSgrestore
interpretHelper (State ((PSOp PSgrestore) : xs) vs ds) = do
  restore
  interpretHelper $ State xs vs ds
--PStranslate
interpretHelper (State ((PSOp PStranslate) : xs) [] ds) = return $ Left ("Error", State ((PSOp PStranslate) : xs) [] ds)
interpretHelper (State ((PSOp PStranslate) : xs) (y:[]) ds) = return $ Left ("Error", State ((PSOp PStranslate) : xs) (y:[]) ds)
interpretHelper (State ((PSOp PStranslate) : xs) (dy : dx : vs) ds) = case (dy, dx) of
  (PSReal a, PSReal b) -> do
    translate b a
    interpretHelper $ State xs vs ds
  (PSInt a, PSInt b) -> do
    translate (fromIntegral b) (fromIntegral a)
    interpretHelper $ State xs vs ds
  (PSInt a, PSReal b) -> do
    translate b (fromIntegral a)
    interpretHelper $ State xs vs ds
  (PSReal a, PSInt b) -> do
    translate (fromIntegral b) a
    interpretHelper $ State xs vs ds
  _ -> return $ Left ("Error", State ((PSOp PStranslate) : xs) (dy : dx : vs) ds)
--PSscale
interpretHelper (State ((PSOp PSscale) : xs) [] ds) = return $ Left ("Error", State ((PSOp PSscale) : xs) [] ds)
interpretHelper (State ((PSOp PSscale) : xs) (y:[]) ds) = return $ Left ("Error", State ((PSOp PSscale) : xs) (y:[]) ds)
interpretHelper (State ((PSOp PSscale) : xs) (dy : dx : vs) ds) = case (dy, dx) of
  (PSReal a, PSReal b) -> do
    scale b a
    interpretHelper $ State xs vs ds
  (PSInt a, PSInt b) -> do
    scale (fromIntegral b) (fromIntegral a)
    interpretHelper $ State xs vs ds
  (PSInt a, PSReal b) -> do
    scale b (fromIntegral a)
    interpretHelper $ State xs vs ds
  (PSReal a, PSInt b) -> do
    scale (fromIntegral b) a
    interpretHelper $ State xs vs ds
  _ -> return $ Left ("Error", State ((PSOp PSscale) : xs) (dy : dx : vs) ds)
--PSsetdash
interpretHelper (State ((PSOp PSsetdash) : xs) [] ds) = return $ Left ("Error", State ((PSOp PSsetdash) : xs) [] ds)
interpretHelper (State ((PSOp PSsetdash) : xs) (y:[]) ds) = return $ Left ("Error", State ((PSOp PSsetdash) : xs) (y:[]) ds)
interpretHelper (State ((PSOp PSsetdash) : xs) (PSReal offset : PSArray dashPattern : ys) ds) = 
  case sequence [case v of
                   PSReal r -> Just r
                   PSInt i  -> Just (fromIntegral i)
                   _        -> Nothing | v <- dashPattern] of
    Just pattern -> do
      setDash pattern offset
      interpretHelper $ State xs ys ds
    Nothing -> return $ Left ("Error", State ((PSOp PSsetdash) : xs) (PSReal offset : PSArray dashPattern : ys) ds)
interpretHelper (State ((PSOp PSsetdash) : xs) (PSInt offset : PSArray dashPattern : ys) ds) = 
  interpretHelper $ State ((PSOp PSsetdash) : xs) (PSReal (fromIntegral offset) : PSArray dashPattern : ys) ds
interpretHelper (State ((PSOp PSsetdash) : xs) (y1:y2:ys) ds) = return $ Left ("Error", State ((PSOp PSsetdash) : xs) (y1:y2:ys) ds)
--PSarc
interpretHelper (State ((PSOp PSarc) : xs) [] ds) = return $ Left ("Error", State ((PSOp PSarc) : xs) [] ds)
interpretHelper (State ((PSOp PSarc) : xs) (y:[]) ds) = return $ Left ("Error", State ((PSOp PSarc) : xs) (y:[]) ds)
interpretHelper (State ((PSOp PSarc) : xs) (y1:y2:[]) ds) = return $ Left ("Error", State ((PSOp PSarc) : xs) (y1:y2:[]) ds)
interpretHelper (State ((PSOp PSarc) : xs) (y1:y2:y3:[]) ds) = return $ Left ("Error", State ((PSOp PSarc) : xs) (y1:y2:y3:[]) ds)
interpretHelper (State ((PSOp PSarc) : xs) (y1:y2:y3:y4:[]) ds) = return $ Left ("Error", State ((PSOp PSarc) : xs) (y1:y2:y3:y4:[]) ds)
interpretHelper (State ((PSOp PSarc) : xs) (v1:v2:v3:v4:v5:vs) ds) =
  case (toDouble v1, toDouble v2, toDouble v3, toDouble v4, toDouble v5) of
    (Just d1, Just d2, Just d3, Just d4, Just d5) -> do
      arc d5 d4 d3 (d2 * pi / 180) (d1 * pi / 180)
      interpretHelper $ State xs vs ds
    _ -> return $ Left ("Error", (State ((PSOp PSarc) : xs) (v1:v2:v3:v4:v5:vs) ds))
-- PSarcn
interpretHelper (State ((PSOp PSarcn) : xs) [] ds) = return $ Left ("Error", State ((PSOp PSarcn) : xs) [] ds)
interpretHelper (State ((PSOp PSarcn) : xs) (y:[]) ds) = return $ Left ("Error", State ((PSOp PSarcn) : xs) (y:[]) ds)
interpretHelper (State ((PSOp PSarcn) : xs) (y1:y2:[]) ds) = return $ Left ("Error", State ((PSOp PSarcn) : xs) (y1:y2:[]) ds)
interpretHelper (State ((PSOp PSarcn) : xs) (y1:y2:y3:[]) ds) = return $ Left ("Error", State ((PSOp PSarcn) : xs) (y1:y2:y3:[]) ds)
interpretHelper (State ((PSOp PSarcn) : xs) (y1:y2:y3:y4:[]) ds) = return $ Left ("Error", State ((PSOp PSarcn) : xs) (y1:y2:y3:y4:[]) ds)
interpretHelper (State ((PSOp PSarcn) : xs) (v1:v2:v3:v4:v5:vs) ds) =
  case (toDouble v1, toDouble v2, toDouble v3, toDouble v4, toDouble v5) of
    (Just d1, Just d2, Just d3, Just d4, Just d5) -> do
      arcNegative d5 d4 d3 (d2 * pi / 180) (d1 * pi / 180)
      interpretHelper $ State xs vs ds
    _ -> return $ Left ("Error", (State ((PSOp PSarcn) : xs) (v1:v2:v3:v4:v5:vs) ds))
--PScurveto
interpretHelper (State ((PSOp PScurveto) : xs) [] ds) = return $ Left ("Error", State ((PSOp PScurveto) : xs) [] ds)
interpretHelper (State ((PSOp PScurveto) : xs) (y:[]) ds) = return $ Left ("Error", State ((PSOp PScurveto) : xs) (y:[]) ds)
interpretHelper (State ((PSOp PScurveto) : xs) (y1:y2:[]) ds) = return $ Left ("Error", State ((PSOp PScurveto) : xs) (y1:y2:[]) ds)
interpretHelper (State ((PSOp PScurveto) : xs) (y1:y2:y3:[]) ds) = return $ Left ("Error", State ((PSOp PScurveto) : xs) (y1:y2:y3:[]) ds)
interpretHelper (State ((PSOp PScurveto) : xs) (y1:y2:y3:y4:[]) ds) = return $ Left ("Error", State ((PSOp PScurveto) : xs) (y1:y2:y3:y4:[]) ds)
interpretHelper (State ((PSOp PScurveto) : xs) (y1:y2:y3:y4:y5:[]) ds) = return $ Left ("Error", State ((PSOp PScurveto) : xs) (y1:y2:y3:y4:y5:[]) ds)
interpretHelper (State (PSOp curveto : xs) (y1:y2:y3:y4:y5:y6:ys) ds) = do
  let convertToDouble :: PSExpr -> Maybe Double
      convertToDouble (PSReal r) = Just r
      convertToDouble (PSInt i)  = Just (fromIntegral i)
      convertToDouble _          = Nothing
  let converted = map convertToDouble [y1, y2, y3, y4, y5, y6]
  case sequence converted of
    Just [x1, y1', x2, y2', x3, y3'] -> do
      curveTo y3' x3 y2' x2 y1' x1
      interpretHelper $ State xs ys ds

    _ -> return $ Left ("Error", State ((PSOp PScurveto) : xs) (y1:y2:y3:y4:y5:y6:ys) ds)

--PSsetlinecap
interpretHelper (State ((PSOp PSsetlinecap) : xs) [] ds) = return $ Left ("Error", State ((PSOp PSscale) : xs) [] ds)
interpretHelper (State ((PSOp PSsetlinecap) : xs) (v:vs) ds) = case (v) of
  PSInt 0 -> do
    setLineCap LineCapButt
    interpretHelper $ State xs vs ds
  PSInt 1 -> do
    setLineCap LineCapRound
    interpretHelper $ State xs vs ds
  PSInt 2 -> do
    setLineCap LineCapSquare
    interpretHelper $ State xs vs ds
  _ -> return $ Left ("Error", State ((PSOp PSsetlinecap) : xs) (v:vs) ds)
--PSsetlinejoin
interpretHelper (State ((PSOp PSsetlinejoin) : xs) [] ds) = return $ Left ("Error", State ((PSOp PSscale) : xs) [] ds)
interpretHelper (State ((PSOp PSsetlinejoin) : xs) (v:vs) ds) = case (v) of
  PSInt 0 -> do
    setLineJoin LineJoinMiter
    interpretHelper $ State xs vs ds
  PSInt 1 -> do
    setLineJoin LineJoinRound
    interpretHelper $ State xs vs ds
  PSInt 2 -> do
    setLineJoin LineJoinBevel
    interpretHelper $ State xs vs ds
  _ -> return $ Left ("Error", State ((PSOp PSsetlinejoin) : xs) (v:vs) ds)

toDouble :: PSExpr -> Maybe Double
toDouble (PSReal d) = Just d
toDouble (PSInt i)  = Just (fromIntegral i)
toDouble _          = Nothing