module Main (main) where

import Scanner
import Text.Parsec
import Control.Monad.IO.Class
import Text.Parsec.Pos
import Text.Read (readMaybe)
import System.Environment
import qualified Data.Map as Map
import Data.List
import System.Exit
import System.IO
import Data.Ord (Ordering(LT, EQ))
import GHC.IO.Handle (hSetEncoding)

data Param = Param {
  paramId :: String,
  paramType :: IMType,
  isRef :: Bool
}
  deriving(Eq, Show)

data Arg = Arg{
  argVar :: Maybe String, -- nome de var (para possivel ref)
  argVal :: IMValue,
  argPos :: SourcePos
}
  deriving(Eq, Show)

data Symbol = Symbol{
  symbType :: IMType,
  symbValue :: IMValue,
  symbKind :: IMKind,
  symbDeclPos :: SourcePos
  -- trocar value por endereço? 
  -- symbScopeName :: String
}
  deriving(Eq, Show)

data Scope = Scope{
  scopeName :: String, 
  isSubProgCall :: Bool,
  symbolTable :: Map.Map String Symbol
}
  deriving(Eq, Show)

data Subprogram = Subprogram{
  subName :: String,
  subType :: Maybe IMType,
  subParams :: [Param],
  subBody :: [Token],
  subDeclPos :: SourcePos,
  subBodyPos :: SourcePos
}
  deriving(Eq, Show)


data IMKind = KVar | KParam 
  deriving (Eq, Show)
-- vamos armazenar o body de subprogs?

data UserDefType = UserDefType{
  structName :: String,
  structFields :: [(String, IMType)],
  structDeclPos :: SourcePos -- ADICIONEI ISSO AQ PRA OUTAR O ERRO
}
  deriving (Eq, Show)

data IMType = TInt | TBool | TFloat | TString | TU8 | TComplex | TKernel | TImage | TSignal | TList IMType | TMatrix IMType | TUserDefType String
  deriving (Eq, Show)

data IMValue = VInt Int | VBool Bool | VFloat Double | VString String | VList IMType[IMValue] | VUserDefType String [(String, IMValue)]
  deriving (Eq, Show)
--                         stringtype.stringfield = value
--                          a.x = 1, a.y=2
-- a: tipo=ponto, valor= ponto [(x, 1), (x, 2)] linha=7 coluna=11
-- a.x: tipo=int, valor= 1 

data IMState = IMState{
  scopes :: [Scope],
  subprograms :: [Subprogram],
  userDefinedTypes :: [UserDefType],
  buffer :: [String],
  executing :: Bool -- para executar ou apenas parsear
}

type P res = ParsecT [Token] IMState IO res

-- parsers p/ tokens
-- palavra reservada para int
kw_intToken :: P Token
kw_intToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ KW_INT) = Just token
  get_token _ = Nothing

-- int propriamente dito
intToken :: P Token
intToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ (Int _)) = Just token
  get_token _  = Nothing

kw_boolToken :: P Token
kw_boolToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ KW_BOOL) = Just token
  get_token _ = Nothing

-- palavra reservada para float
kw_floatToken :: P Token
kw_floatToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ KW_FLOAT) = Just token
  get_token _ = Nothing

-- float propriamente dito
floatToken :: P Token
floatToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ (Float _)) = Just token
  get_token _  = Nothing

-- palavra reservada para string
kw_stringToken :: P Token
kw_stringToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ KW_STRING) = Just token
  get_token _ = Nothing

-- a string propriamente dita
stringToken :: P Token
stringToken = tokenPrim show update_pos get_token where 
  get_token token@(Token _ (String _)) = Just token
  get_token _ = Nothing

kw_u8Token :: P Token
kw_u8Token = tokenPrim show update_pos get_token where
  get_token token@(Token _ KW_U8) = Just token
  get_token _ = Nothing

kw_complexToken :: P Token
kw_complexToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ KW_COMPLEX) = Just token
  get_token _ = Nothing

kw_kernelToken :: P Token
kw_kernelToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ KW_KERNEL) = Just token
  get_token _ = Nothing

kw_imageToken :: P Token
kw_imageToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ KW_IMAGE) = Just token
  get_token _ = Nothing

kw_signalToken :: P Token
kw_signalToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ KW_SIGNAL) = Just token
  get_token _ = Nothing

kw_typeToken :: P Token
kw_typeToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ KW_TYPE) = Just token
  get_token _ = Nothing
  
kw_enumToken :: P Token
kw_enumToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ KW_ENUM) = Just token
  get_token _ = Nothing

kw_structToken :: P Token
kw_structToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ KW_STRUCT) = Just token
  get_token _ = Nothing

kw_listToken :: P Token
kw_listToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ KW_LIST) = Just token
  get_token _ = Nothing

kw_matrixToken :: P Token
kw_matrixToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ KW_MATRIX) = Just token
  get_token _ = Nothing

kw_trueToken :: P Token
kw_trueToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ KW_TRUE) = Just token
  get_token _ = Nothing

kw_falseToken :: P Token
kw_falseToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ KW_FALSE) = Just token
  get_token _ = Nothing


-- subprogramas
kw_procedureToken :: P Token
kw_procedureToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ KW_PROCEDURE) = Just token
  get_token _ = Nothing

kw_functionToken :: P Token
kw_functionToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ KW_FUNCTION) = Just token
  get_token _ = Nothing

kw_mainToken :: P Token
kw_mainToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ KW_MAIN) = Just token
  get_token _ = Nothing

kw_returnToken :: P Token
kw_returnToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ KW_RETURN) = Just token
  get_token _ = Nothing


-- controle & comandos
kw_ifToken :: P Token
kw_ifToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ KW_IF) = Just token
  get_token _ = Nothing

kw_endifToken :: P Token
kw_endifToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ KW_ENDIF) = Just token
  get_token _ = Nothing

kw_elseToken :: P Token
kw_elseToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ KW_ELSE) = Just token
  get_token _ = Nothing

kw_whileToken :: P Token
kw_whileToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ KW_WHILE) = Just token
  get_token _ = Nothing

kw_performToken :: P Token
kw_performToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ KW_PERFORM) = Just token
  get_token _ = Nothing

kw_forToken :: P Token
kw_forToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ KW_FOR) = Just token
  get_token _ = Nothing

kw_shoutToken :: P Token
kw_shoutToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ KW_SHOUT) = Just token
  get_token _ = Nothing

kw_SHOUTToken :: P Token
kw_SHOUTToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ KW_SHOUT') = Just token
  get_token _ = Nothing

kw_listenToken :: P Token
kw_listenToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ KW_LISTEN) = Just token
  get_token _ = Nothing

idToken :: P Token
idToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ (Id _)) = Just token
  get_token _  = Nothing


-- operadores 
op_assignToken :: P Token
op_assignToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ OP_ASSIGN) = Just token
  get_token _ = Nothing

op_iteratorToken :: P Token
op_iteratorToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ OP_ITERATOR) = Just token
  get_token _ = Nothing

op_comprehensionToken :: P Token
op_comprehensionToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ OP_COMPREHENSION) = Just token
  get_token _ = Nothing

op_plusToken :: P Token
op_plusToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ OP_PLUS) = Just token
  get_token _ = Nothing

op_minusToken :: P Token
op_minusToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ OP_MINUS) = Just token
  get_token _ = Nothing

op_asteriskToken :: P Token
op_asteriskToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ OP_ASTERISK) = Just token
  get_token _ = Nothing

op_slashToken :: P Token
op_slashToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ OP_SLASH) = Just token
  get_token _ = Nothing

op_eqToken :: P Token
op_eqToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ OP_EQ) = Just token
  get_token _ = Nothing

op_neqToken :: P Token
op_neqToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ OP_NEQ) = Just token
  get_token _ = Nothing

op_greaterToken :: P Token
op_greaterToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ OP_GREATER) = Just token
  get_token _ = Nothing

op_lesserToken :: P Token
op_lesserToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ OP_LESSER) = Just token
  get_token _ = Nothing

op_geqToken :: P Token
op_geqToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ OP_GEQ) = Just token
  get_token _ = Nothing

op_leqToken :: P Token
op_leqToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ OP_LEQ) = Just token
  get_token _ = Nothing

op_andToken :: P Token
op_andToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ OP_AND) = Just token
  get_token _ = Nothing

op_orToken :: P Token
op_orToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ OP_OR) = Just token
  get_token _ = Nothing

op_notToken :: P Token
op_notToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ OP_NOT) = Just token
  get_token _ = Nothing

op_moduloToken :: P Token
op_moduloToken = tokenPrim show update_pos get_token where
    get_token token@(Token _ OP_MODULO) = Just token
    get_token _ = Nothing

op_referenceToken :: P Token
op_referenceToken = tokenPrim show update_pos get_token where
    get_token token@(Token _ OP_REFERENCE) = Just token
    get_token _ = Nothing

-- pontuacao
punc_lparenToken :: P Token
punc_lparenToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ PUNC_LPAREN) = Just token
  get_token _ = Nothing

punc_rparenToken :: P Token
punc_rparenToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ PUNC_RPAREN) = Just token
  get_token _ = Nothing

punc_lbraceToken :: P Token
punc_lbraceToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ PUNC_LBRACE) = Just token
  get_token _ = Nothing

punc_rbraceToken :: P Token
punc_rbraceToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ PUNC_RBRACE) = Just token
  get_token _ = Nothing

punc_lbracketToken :: P Token
punc_lbracketToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ PUNC_LBRACKET) = Just token
  get_token _ = Nothing

punc_rbracketToken :: P Token
punc_rbracketToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ PUNC_RBRACKET) = Just token
  get_token _ = Nothing

punc_semicolonToken :: P Token
punc_semicolonToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ PUNC_SEMICOLON) = Just token
  get_token _ = Nothing

punc_colonToken :: P Token
punc_colonToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ PUNC_COLON) = Just token
  get_token _ = Nothing

punc_commaToken :: P Token
punc_commaToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ PUNC_COMMA) = Just token
  get_token _ = Nothing

punc_dotToken :: P Token
punc_dotToken = tokenPrim show update_pos get_token where
  get_token token@(Token _ PUNC_DOT) = Just token
  get_token _ = Nothing
  
  

-- posicoes dos tokens (linha, coluna)
update_pos :: SourcePos -> Token -> [Token] -> SourcePos
update_pos sp _ (Token (AlexPn _ line col) _ : _) = newPos (sourceName sp) line col
update_pos pos _ [] = pos


--- parsers p nao terminais
-- DefProgram → DefSub DefMain
defProgram :: P ()
defProgram = do
  defTypes
  printUserDefTypeList
  defSub
  --printSubprogramList
  defMain
  eof
  


-- DefTypes → 'struct' Id '{' Params '}' DefTypes | ε
defTypes :: P ()
defTypes = 
  do 
    _ <- kw_structToken
    pos <- getPosition
    a <- idToken
    _ <- punc_lbraceToken
    ps <- params
    _ <- punc_rbraceToken
    let name = idName a

    -- vai poder referencia na declaraçao? se nao vo proibir aq embaixo
    mapM_ (\p -> if isRef p 
                  then throwError pos ("campo " ++ paramId p ++ " de struct " ++ name ++ " nao pode ser &") 
                  else return ()) ps

    let campos = map paramId ps 
    -- como saber se to passando campos iguais? 
    if length campos /= length (nub campos) -- genia
      then throwError pos ("campos duplicados no struct " ++ name)
      else return ()
    
    -- se n tenho campos
    if null ps 
      then throwError pos ("zero campos em " ++ name)
      else return ()
    --                              [(String, IMType)]
    let udtype = UserDefType name [(paramId p, paramType p) | p <- ps] pos

    userDefType_insert udtype
    defTypes
  <|>
    return ()


-- DefMain → 'main' '{' '}' '(' Stmts ')'
defMain :: P ()
defMain = do
  a <- kw_mainToken
  b <- punc_lbraceToken
  c <- punc_rbraceToken
  d <- punc_lparenToken
  enterScope "main" True
  stmts
  printSymbolTable
  -- printScopeStack "fim main"
  exitScope
  e <- punc_rparenToken
  return()

-- DefSub → 'procedure' DefProc DefSub | 'function' DefFunc DefSub | ε
defSub :: P ()
defSub = 
  do
    a <- kw_procedureToken
    -- inserir novo procedure CASO nao esteja em execucao
    b <- defProc
    c <- defSub
    return ()
  <|>
  do
    a <- kw_functionToken
    -- inserir novo function CASO nao esteja em execucao
    b <- defFunc
    c <- defSub
    return ()
  <|>
    return ()

-- DefFunc → Type Id '{' Params '}' '(' Stmts 'return' Expr ';' ')'
defFunc :: P ()
defFunc = do
  a <- defType
  funcDeclPos <- getPosition
  b <- idToken
  c <- punc_lbraceToken
  d <- params
  e <- punc_rbraceToken
  bodyInput <- getInput
  bodyPos <- getPosition
  let subp = Subprogram (idName b) (Just a) d bodyInput funcDeclPos bodyPos
  subprog_insert subp -- (Subprogram (idName b) a d bodyInput funcDeclPos bodyPos)

  withExec False (do
    f <- punc_lparenToken
    g <- stmts
    h <- kw_returnToken
    i <- expr
    j <- punc_semicolonToken
    k <- punc_rparenToken
    return ()
    )
  -- return(a++[b,c]++d++[e,f]++g++[h]++i++[j,k])

-- DefProc → Id '{' Params '}' '(' Stmts ')'
  -- subName :: String,
  -- subType :: Maybe IMType,
  -- subParams :: [Param],
  -- subBody :: [Token],
  -- subDeclPos :: SourcePos,
  -- subBodyPos :: SourcePos

defProc :: P ()
defProc = do
  procDeclPos <- getPosition
  a <- idToken
  b <- punc_lbraceToken
  c <- params
  d <- punc_rbraceToken
  bodyInput <- getInput
  bodyPos <- getPosition
  let subp = Subprogram (idName a) Nothing c bodyInput procDeclPos bodyPos  
  subprog_insert subp --(Subprogram (idName a) (Nothing) (subParams c) (subBody bodyInput) (subDeclPos procDeclPos) (subBodyPos bodyPos))
  
  withExec False (do
    e <- punc_lparenToken
    f <- stmts
    g <- punc_rparenToken
    return ()
    )
  
-- Ref → '&' | ε
ref :: P Bool 
ref = 
  do
    _ <- op_referenceToken
    return True 
  <|>
    return False


-- Params → Type Ref Id Params' | ε
params :: P [Param]
params = 
  do
    a <- defType
    r <- ref 
    b <- idToken
    c <- params'
    return (Param (idName b) a r : c)
  <|>
    return []

-- Params' → ',' Type Ref Id Params' | ε
params' :: P [Param]
params' = 
  do
    a <- punc_commaToken
    b <- defType
    r <- ref 
    c <- idToken
    d <- params'
    return (Param(idName c) b r : d)
  <|>
    return []

-- Args → Id Args' | Expr Args' | ε 
args :: P [Arg]
args = 
  do
    -- preciso consumir pos e id e VER se ter , ou }
    (pos, name) <- try (do
      pos <- getPosition
      a <- idToken 
      _ <- lookAhead (punc_commaToken <|> punc_rbraceToken)
      return (pos, (idName a)))

    -- se der bom eu vejo se executo
    val <- ifExec (VBool False) (do
      (_, v) <- symbtable_lookup pos name
      return v
      ) 
    -- ai passo args' pra lidar com , pq se o try passou ele n consumiu...
    b <- args'
    -- e retorno o arg
    return ((Arg (Just name) val pos):b)
  <|>
  do
    pos <- getPosition
    v <- expr
    b <- args'
    return ((Arg Nothing v pos):b)
  <|>
  return []
  
-- Args' → ',' Args Args' | ε
args' :: P [Arg]
args' =
  do
    _ <- punc_commaToken
    args
  <|>
    return []

-- { Args }
subprogramCall :: P [Arg]
subprogramCall = do
  _ <- punc_lbraceToken
  b <- args
  _ <- punc_rbraceToken
  return b

-- pareando todos os argumentos (se pode fazer coercao, faz e insere no novo escopo)
pairParamArg :: (Param, Arg) -> P IMValue
pairParamArg (p, a)
  | isRef p = case argVar a of 
    Nothing -> throwError (argPos a) ("o param &"++ paramId p ++ " precisa receber uma variavel")
    Just nameV -> do
      (typ, val) <- symbtable_lookup (argPos a) nameV
      if typ == paramType p 
        then return val
        else throwError (argPos a) ("o param &"++ paramId p ++ " espera " ++ typeName (paramType p) ++ " mas recebeu " ++ typeName typ) 
  | otherwise = coerce (argPos a) (paramType p) (argVal a) -- lowkey serase eh isso

pairParamArgUserDefType :: ((String, IMType), Arg) -> P IMValue
pairParamArgUserDefType ((fieldName, fieldType), a) =
  -- | isRef p = case argVar a of 
  --   Nothing -> throwError (argPos a) ("o param &"++ paramId p ++ " precisa receber uma variavel") -- eh um valor
  --   Just variableName -> do
  --     (typ, val) <- symbtable_lookup (argPos a) variableName
  --     if typ == fieldType 
  --       then return val
  --       else throwError (argPos a) ("o field "++ fieldName ++ " espera " ++ typeName (fieldType) ++ " mas recebeu " ++ typeName typ) 
  -- | otherwise = 
    coerce (argPos a) (fieldType) (argVal a) -- lowkey serase eh isso


-- de fato executar !
-- percorreremos cada elemento de params e args concomitantemente para tentar parea-los mapM_ (\s -> açlsdkklças )
runSubprogramCall :: SourcePos -> Subprogram -> [Arg] -> P (Maybe IMValue)
runSubprogramCall pos subps arrrgs = 
  do
    let sps = subParams subps

    if length arrrgs < length sps then throwError pos ("faltando args no subprog... esperava " ++ show (length sps) ++ ", recebeu " ++ show (length arrrgs))
    else return ()

    if length arrrgs > length sps then throwError pos ("args em excesso no subprog... esperava " ++ show (length sps) ++ ", recebeu " ++ show (length arrrgs))
    else return ()

    valores <- mapM pairParamArg (zip sps arrrgs)

    -- tentando percorrer a lista de params em busca dos params que sao referencias
    -- resultado | obtenção <- via gerador , condicões de geração
    let refs =  [(paramId p, nomeArgVar) | (p, a) <- (zip sps arrrgs), Just nomeArgVar <- [argVar a], isRef p]

    prevState <- getInput
    prevPos <- getPosition

    let name = subName subps
    enterScope name True 
    
    mapM_ (\(p, a, v) -> symbtable_insert (argPos a) (paramId p) (Symbol (paramType p) v KParam (argPos a))) (zip3 sps arrrgs valores)
    --printSymbolTable
    
    setInput (subBody subps)
    setPosition (subBodyPos subps)

    ret <- withExec True (do
      _ <- punc_lparenToken
      -- fazer lowk uma recursao como um try aqui pra receber ou
      stmts
      r <- case subType subps of
        Nothing -> return Nothing 
        Just typ -> (do
          _ <- kw_returnToken
          rpos <- getPosition
          val <- expr 
          _ <- punc_semicolonToken
          val' <- coerce rpos typ val 
          return (Just val'))
      _ <- punc_rparenToken
      return r)
    --printSymbolTable
    --  ler para passar por ref precisa guardar resultado ent mapM
    -- preciso pegar nome do param e nome de argVar procurar na tabela de simbolos e retornar o (t,v)
    valoresFim <- mapM (\(nomeParam, nomeArgVar) -> do 
      (_, val) <- symbtable_lookup pos nomeParam
      return (nomeArgVar, val)
      ) refs

    let nome = subName subps
    --printScopeStack nome
    -- printSymbolTable

    exitScope

    -- escrever o que foi lido nao precisa guardar nada ent mapM_
    -- att tabela de simbolos?
    mapM_ (\(nomeArgVar, val) -> symbtable_update pos nomeArgVar val) valoresFim

    

    setInput prevState 
    setPosition prevPos


    return ret


-- functionStatement :: P()
-- functionStatement =
--   do
--     a <- st 
--     b <- functionStatement

--     return b
--     -- return (a++b)
--   <|>
--   do
--     a <- kw_returnToken
--     b <- st
--     c <- punc_semicolonToken
--     return Just b

-- Type → PrimType | CollectionType | UserDefType
defType :: P IMType
defType =
  do
    primType
  <|>
  do
    collectionType
  <|>
  do
    defUserDefType -- struct Ponto {int x, int y} | MAIN: Ponto p1 {1, 2}


-- PrimType → 'int' | 'bool' | 'float' | 'string' | 'u8' | 'complex' | 'kernel' | 'image' | 'signal'
primType :: P IMType
primType =
  do
    _ <- kw_intToken
    return TInt
  <|>
  do
    _ <- kw_boolToken
    return TBool
  <|>
  do
    _ <- kw_floatToken
    return TFloat
  <|>
  do
    _ <- kw_stringToken
    return TString
  <|>
  do
    _ <- kw_u8Token
    return TU8
  <|>
  do
    _ <- kw_complexToken
    return TComplex
  <|>
  do
    _ <- kw_kernelToken
    return TKernel
  <|>
  do
    _ <- kw_imageToken
    return TImage
  <|>
  do
    _ <- kw_signalToken
    return TSignal


-- CollectionType → 'list' '<' Type '>' | 'matrix' '<' PrimType '>'
collectionType :: P IMType
collectionType = 
  do
    _ <- kw_listToken
    _ <- op_lesserToken
    c <- defType
    _ <- op_greaterToken
    return (TList c)
  <|>
  do
    _ <- kw_matrixToken
    _ <- op_lesserToken
    c <- primType
    _ <- op_greaterToken
    return (TMatrix c)

-- UserDefType → Id 
defUserDefType :: P IMType
defUserDefType =    
  -- do
  --   (udId, pos, typ) <- 
      try ( do
        pos <- getPosition
        a <- idToken
        st <- getState 

        -- find :: condition -> list -> Maybe element
        -- se o nome do struct que vai ta na lista for igual ao que derivei em a <- idToken entao maybe
        -- NAO ENTENDI ISSO AQ :crying_face: :crying_face: :crying_face: :crying_face:
        case find (\ut -> structName ut == idName a) (userDefinedTypes st) of  -- talvez isso precise ser um type? mas tecnicamente essa eh a ultima derivacao entao talvex nao de bo...?????
          Nothing -> parserZero -- throwError pos ("Tipo " ++ idName a ++" nao foi definido pelo usuario!!!!") -- MELHORAR ESSE ERRO AQUI
          -- Just _-> return (a, pos, (TStruct (idName a)))
          Just _-> return (TUserDefType (idName a))
      -- adiciona todos os argumentos passados na tabela de simbolos
      )


    -- b <- punc_lbraceToken
    -- argumentos <- args
    -- c <- punc_rbraceToken
    -- udtype <- userDefType_lookup pos (idName udId)

    -- addUserDefTypeFields pos udtype argumentos

    -- return (TUserDefType (idName udId))

-- caso a gnt passe dentro de subprogramas algo como (Ponto p, Ponto c); a gente nao pode exigir que nao haja ponto p <- {1,2,3};
defUserDefTypeInit :: P (Maybe [Arg])
defUserDefTypeInit = 
  do
    _ <- op_assignToken
    _ <- punc_lbraceToken
    argumentos <- args 
    _ <- punc_rbraceToken
    return (Just argumentos)
  <|> 
    return Nothing;

-- resolver os valores dos args caso tenha args e caso n tenha retorna padrao padrao 
defUserDefTypeValue :: SourcePos -> IMType -> Maybe [Arg] -> P IMValue
defUserDefTypeValue pos typ initval = case (typ, initval) of 
  (_, Nothing) -> get_default_value pos typ 
  (TUserDefType nome, Just argumentos) -> do
    udtype <- userDefType_lookup pos nome 
    addUserDefTypeFields pos udtype argumentos
  _ -> throwError pos ("inicializaçao com {...} apenas para structs")


-- aqui eh pra funcionar a inserçao na tabela de simbolos 
insertUDTFields :: SourcePos -> String -> Symbol -> P ()
insertUDTFields pos nomeinstancia symb = do 
  case symbValue symb of 
    VUserDefType nome campos -> do
      udtype <- userDefType_lookup pos nome 
      let fields = structFields udtype
      let valores = map snd campos 
      mapM_ (\((fieldName, fieldType), finalvalue) -> symbtable_insert pos (nomeinstancia ++ "." ++ fieldName) (Symbol (fieldType) finalvalue KVar (symbDeclPos symb))) (zip fields valores) -- ta engualzinho a addUserDefTypeFields so que essa func ta apenas MONTANDO em vez de inserir
      -- pq eu precisva do retorno com os valores e tava retornando ()
    _ -> return ()

-- acho que a gente vai precisar resolver a busca na tabela de simbolos assim... 
checkFieldPath :: SourcePos -> String -> [String] -> P ()
checkFieldPath _ _ [] = return ()
checkFieldPath pos udtPrefix (field:rest) = do
  symb <- symbtable_find pos udtPrefix
  case symbType symb of
    TUserDefType nUDT -> do
      udtype <- userDefType_lookup pos nUDT 
      _ <- checkFieldType pos udtype field 
      checkFieldPath pos (udtPrefix ++ "." ++ field) rest 
    
    _ -> throwError pos (udtPrefix ++ " nao eh um tipo def pelo user")

checkFieldType :: SourcePos -> UserDefType -> String -> P IMType
checkFieldType pos udtype f = case lookup f (structFields udtype) of
  Just t -> return t
  Nothing -> throwError pos ("struct " ++ structName udtype ++ " nao tem o campo " ++ f) 

addUserDefTypeFields :: SourcePos -> UserDefType -> [Arg] -> P IMValue
addUserDefTypeFields pos udtype arrrgs = 
  do
    let fields = structFields udtype -- isso aq eh um array de tuplas nome, tipo
    let nome = structName udtype

    -- se o tipo bater, eu posso inserir na tabela de simbolos!!! o nome sera structname ++ structfield.first lol


    if length arrrgs < length fields 
      then throwError pos ("faltando args na chamada do objeto definido pelo usuario... esperava " ++ show (length fields) ++ ", recebeu " ++ show (length arrrgs))
      else return ()

    if length arrrgs > length fields 
      then throwError pos ("args em excesso na chamada do objeto definido pelo usuario... esperava " ++ show (length fields) ++ ", recebeu " ++ show (length arrrgs))
      else return ()

    valores <- mapM pairParamArgUserDefType (zip fields arrrgs) -- isso aqui eh literalmente so pra checar se os tipos sao compativeis

    -- tentando percorrer a lista de params em busca dos params que sao referencias
    -- resultado | obtenção <- via gerador , condicões de geração
    -- let refs =  [(paramId p, nomeArgVar) | (p, a) <- (zip sps arrrgs), Just nomeArgVar <- [argVar a], isRef p]
    -- mapM_ (\((fieldName, fieldType), argument, finalvalue) -> symbtable_insert (argPos argument) (nome ++ "." ++ nomeinstancia ++ "." ++ fieldName) (Symbol (fieldType) finalvalue KVar (argPos argument))) (zip3 fields arrrgs valores)
    -- mapM_ (\((fieldName, fieldType), argument, finalvalue) -> symbtable_insert (argPos argument) (nomeinstancia ++ "." ++ fieldName) (Symbol (fieldType) finalvalue KVar (argPos argument))) (zip3 fields arrrgs valores)
    return (VUserDefType nome (zip (map fst fields) valores))
    
  

-- Stmts → St Stmts | ε
stmts :: P ()
stmts = 
  do
    a <- st 
    b <- stmts
    return ()
    -- return (a++b)
  <|>
    return ()

-- St → SimpleStmt ';' | BlockStmt
st :: P ()
st =
  do
    a <- simpleStmt
    b <- punc_semicolonToken
    return ()
    -- return(a++[b])
  <|>
  do
    a <- blockStmt
    return ()

-- PARA DEBUGAR ST
-- st = do
--   pos <- getPosition
--   liftIO (putStrLn ("comando na linha " ++ show (sourceLine pos) ++ ", coluna " ++ show (sourceColumn pos)))
--   (do
--       a <- simpleStmt
--       b <- punc_semicolonToken
--       return ()
--       -- return(a++[b])
--     <|>
--     do
--       a <- blockStmt
--       return ())

-- SimpleStmt → DeclStmt | Id StTail | ShoutStmt | ListenStmt
simpleStmt :: P ()
simpleStmt = 
  declStmt
  <|>
  do
    pos <- getPosition
    a <- idToken
    stTail pos (idName a)
  <|>
  do
    shoutStmt
  <|>
  do
    listenStmt

-- Block Stmt → CondStmt | WhileStmt | ForStmt
blockStmt :: P ()
blockStmt =
  condStmt
  <|>
  whileStmt
  <|>
  forStmt

-- [TO-DO] StTail → AttrStmt | '[' Expr ']' StTail' | '(' ListExpr ')' | '.' Id '(' ListExpr ')' | ε
stTail :: SourcePos -> String -> P ()
stTail pos name = 
  do
    a <- attrStmt
    ifExec () (do -- so atribui se tiver executing = True
      (typ, _) <- symbtable_lookup pos name
      b <- coerce pos typ a
      symbtable_update pos name b 
      )  
  <|>
  do
    _ <- punc_lbracketToken
    ipos <- getPosition
    i <- expr
    _ <- punc_rbracketToken
    v <- attrStmt
    ifExec () (do -- so atribui se tiver executing = True
      (_, val) <- symbtable_lookup pos name
      novaLista <- writeIndex ipos name val i v
      symbtable_update pos name novaLista
      )
  <|>
  do
    as <- subprogramCall
    ifExec () (do
      subp <- subprog_lookup pos name
      _ <- runSubprogramCall pos subp as 
      return ()
      )
  <|>
  do
    fieldPos <- getPosition
    fields <- many1 (do -- eh tipo um regex fecho positivo da vida
      _ <- punc_dotToken
      a <- idToken
      return (idName a)
      )
    
    v <- attrStmt
    
    ifExec () (do -- pra att na tabela de simbolos resolvendo do jeito que ta a.x.x1 etc 
      checkFieldPath fieldPos name fields 
      let nomefinal = intercalate "." (name:fields)
      (fieldTyp, _) <- symbtable_lookup fieldPos nomefinal
      v' <- coerce fieldPos fieldTyp v

      symbtable_update fieldPos nomefinal v'
      )
  <|>
    return ()
    
-- [TO-DO] StTail' → AttrStmt | '.' Id '(' ListExpr ')'
stTail' :: P ()
stTail' = 
  do
    a <- attrStmt
    return ()
    -- return (a)
  <|>
  do
    a <- punc_dotToken
    b <- idToken
    c <- punc_lparenToken
    d <- listExpr
    e <- punc_rparenToken
    return ()
    -- return ([a,b,c]++d++[e])

-- CondStmt → 'if' '{' Expr '}' '(' Stmts ')' ElseStmt 'endif'
condStmt :: P ()
condStmt = do
  a <- kw_ifToken
  b <- punc_lbraceToken
  pos <- getPosition -- posiçao para caso de erro
  c <- expr -- valor da condicao
  d <- punc_rbraceToken
  exc <- isExec -- "o if esta numa parte do codigo com executing=True?"
  cond <- if exc then isBool pos c else return False -- se sim, verifica e usa a condiçao, senao falso
  runBlock "BLOCOOOCOND" (exc && cond) -- se estiver numa parte executavel e a condiçao for verdadeira, executa o bloco do if
  elseStmt (exc && not cond) -- se o bloco do if nao foi executado propaga para elseStmt
  e <- kw_endifToken
  return ()

-- ElseStmt → 'else' elseIfStmt | ε
elseStmt :: Bool -> P () 
elseStmt pending =
  do
    a <- kw_elseToken
    elseIfStmt pending -- propaga essa info pros elseifs...else
    return ()
  <|>
    return ()

-- elseIfStmt → 'if' '{' Expr '}' '(' Stmts ')' ElseStmt | '(' Stmts ')'
elseIfStmt :: Bool -> P ()
elseIfStmt pending = 
  --elseif
  do
    a <- kw_ifToken
    b <- punc_lbraceToken
    pos <- getPosition
    c <- withExec pending expr -- executando e avaliando condição
    d <- punc_rbraceToken
    cond <- if pending then isBool pos c else return False -- se tivermos "pendencias" a serem executadas, vamos verificar e usar a condiçao, senao falso
    runBlock "BLOCOOOELSEIF" (pending && cond) -- executa o bloco se tiver numa parte executavel e a condiçao for verdadeira
    elseStmt (pending && not cond) -- senao propaga a info
  <|>
  --ultimo else
  do
    runBlock "BLOCOOOELSE" pending

-- ShoutStmt → 'shout' '{' Expr '}' | 'SHOUT' '{' Expr '}'
shoutStmt :: P ()
shoutStmt = 
  do
    a <- kw_shoutToken
    b <- punc_lbraceToken
    c <- expr
    d <- punc_rbraceToken
    ifExec () (liftIO (putStr (showValue c))) -- so imprime se tiver executing=true
  <|>
  do
    a <- kw_SHOUTToken
    b <- punc_lbraceToken
    c <- expr
    d <- punc_rbraceToken
    ifExec () (liftIO (putStrLn (showValue c))) -- so imprime se tiver executing=true

-- [TO-DO] ListenStmt → 'listen' '{' Var VarList '}'
listenStmt :: P ()
listenStmt = do
  a <- kw_listenToken
  b <- punc_lbraceToken
  (pos, name) <- var
  storeWord pos name 
  varList
  c <- punc_rbraceToken
  return ()

-- WhileStmt → 'while' '{' Expr '}' 'perform' '(' Stmts ')'
whileStmt :: P ()
whileStmt = do
  a <- kw_whileToken
  startInput <- getInput  -- dados do começo de {}
  startPos <- getPosition -- dados do começo de {}
  whileLoop startInput startPos
  where
    -- cada whileloop eh uma execucao do laço
    whileLoop startInput startPos = do
      setInput startInput     -- volta p começo
      setPosition startPos    -- volta p começo
      b <- punc_lbraceToken   
      pos <- getPosition      -- posiçao da condiçao
      c <- expr               -- reavaliacao da condiçao
      d <- punc_rbraceToken   
      e <- kw_performToken
      exc <- isExec           -- verifica se esta numa parte executavel do codigo
      continue <- if exc then isBool pos c else return False   -- condiçao foi atingida?
      runBlock "BLOCOOOWHILE" continue -- se nao foi atingida, roda o bloco
      if continue then whileLoop startInput startPos else return () -- se foi atingida, sai do loop, se nao foi repete o laço

-- ForStmt → 'for' '{' ForStmt' '}' '(' stmts ')'
forStmt :: P ()
forStmt = do
  a <- kw_forToken
  b <- punc_lbraceToken  
  enterScope "BLOCOOOFOR" False -- COLOCAR O NOME AQUIIIIIIIIII
  forStmt' 
  exitScope

-- ForStmt' → Id ForDistinguish | DeclStmt ForRegular
forStmt' :: P ()
forStmt' = 
  do
    pos <- getPosition
    a <- idToken
    forDistinguish pos (idName a)
  <|>
  do
    a <- singleDecl
    forRegular

-- ForDistinguish → '->' Expr '}' '(' Stmts ')' | Var' DeclStmt' ForRegular
forDistinguish :: SourcePos -> String -> P ()
forDistinguish pos name = 
  do
    a <- op_iteratorToken
    forEach pos name
  <|>
  do
    var' pos
    a <- declStmt'
    -- caso declstmt' tenha atribuiçao, atribui se executing=true
    case a of 
      Nothing -> return ()
      Just val -> ifExec () (do 
        (typ, _) <- symbtable_lookup pos name
        v <- coerce pos typ val 
        symbtable_update pos name v
        )

    forRegular

-- ForRegular → ',' Expr ',' Var AttrStmt '}' '(' Stmts ')'
-- for{inicio, condicao, passo} (bloco de stmt) essa eh a ordem de escrita
-- contudo a ordem de execuçao é condicao, bloco, passo ... e vai repetindo
-- ent precisamos guardar duas posicoes (condicao e passo)
forRegular :: P ()
forRegular = do
  a <- punc_commaToken
  startInput <- getInput  -- dados do começo da condição
  startPos <- getPosition -- dados do começo da condição
  forLoop startInput startPos
  where
    -- cada forLoop eh uma execucao daqui
    forLoop startInput startPos = do
      -- [CONDIÇÃO]
      setInput startInput   -- vai p condição
      setPosition startPos  -- vai p condição
      pos <- getPosition -- pos da condiçao para print de erro
      b <- expr -- avalia a condiçao
      c <- punc_commaToken
      -- [PASSO]
      stepStartInput <- getInput
      stepStartPos <- getPosition
      -- [RECONHECIMENTO DO PASSO DO FOR]
      -- o passo do for roda depois do bloco de stmt mas aparece antes no codigo
      withExec False (do
        (pos, name) <- var 
        val <- attrStmt
        ifExec () (do -- so atribui se executing=True
          (typ, _) <- symbtable_lookup pos name
          v <- coerce pos typ val 
          symbtable_update pos name v
          )
        )
      d <- punc_rbraceToken
      -- [AVALIAÇÃO DE CONDIÇÃO && EXECUTING]
      exc <- isExec 
      continue <- if exc then isBool pos b else return False   -- condiçao foi atingida?
      runBlock "BLOCOOOFOR" continue -- se nao foi atingida, roda o bloco
      if not continue then return () else (do
        -- [EXECUÇÃO DO PASSO]
        setInput stepStartInput 
        setPosition stepStartPos
        (pos, name) <- var 
        val <- attrStmt
        ifExec () (do --so atribui se executing=True
          (typ, _) <- symbtable_lookup pos name
          v <- coerce pos typ val
          symbtable_update pos name v
          )
        forLoop startInput startPos -- e termina voltando p condiçao
        )

--
forEach :: SourcePos -> String -> P ()
forEach pos name = do
  edb <- expr -- estrutura de dado basica q vamos percorrer (fiquei sem ideia de nome)
  a <- punc_rbraceToken
  exc <- isExec
  (itemsType, items) <- if not exc then return (TInt, []) else
    case edb of -- retorna o tipo dos itens da lista + a lista caso ela nao seja vazia
      VList itemsType lista -> return (itemsType, lista) 
      _ -> throwError pos ("no forEach nao lidamos com " ++ showValue edb)
  
  startInput <- getInput
  startPos <- getPosition
  case items of 
    [] -> runBlock "BLOCOOOFOREACH" False -- lista vazia
    (first:_) -> do 
      let symb = Symbol itemsType first KVar pos
      symbtable_insert pos name symb -- inicializo uma variavel e vou att ela ao percorrer a lista
      -- symbtable_insert pos (idName name) (typ val KVar pos)
      mapM_ (\item -> do -- mapeando cada item + açoes associadas a lista de itens
        setInput startInput 
        setPosition startPos
        symbtable_update pos name item
        runBlock "BLOCOOOFOREACH" True
        ) items

-- AttrStmt → '<-' Expr
attrStmt :: P IMValue
attrStmt =
  do
    _ <- op_assignToken
    b <- expr
    return b

-- DeclStmt → SingleDecl DeclList
declStmt :: P ()
declStmt = do
  typ <- singleDecl
  b <- declList typ
  return b

-- SingleDecl → Type Id DeclStmt'
singleDecl :: P IMType
singleDecl = do
  typ <- defType -- PrimType CollectionType UserDefType IMType
  pos <- getPosition
  name <- idToken -- ponto a <- {1, 2}, b, c <- {0, 5}  sttail e exprprim 
  -- ponto b <- {0,0}, c <- {0, 5}, 
  -- {1,3}
  -- a , valor -  
  -- a.x  <- {1, 2
  

  -- na minha cabeca se o proximo eh idtoken, temos um tipo def pelo usuario
  -- ai eh so criar um declUserDefType que segue o que eu ja tinha feito punto 

  case typ of -- insercao na tabela de simbolos separada por casos userDefType e qualquer outro
    TUserDefType nome -> (do 
      initUDT <- defUserDefTypeInit
      ifExec () (do
        val <- defUserDefTypeValue pos typ initUDT 
        symbtable_insert pos (idName name) (Symbol typ val KVar pos) 
        ))

    _ -> (do 
      c <- declStmt'
      ifExec () (do -- so declara se tiver executing = True
        val <- case c of 
          Nothing -> get_default_value pos typ
          Just v -> coerce pos typ v

        let symb = Symbol typ val KVar pos
        symbtable_insert pos (idName name) symb
        ))

    
  


  return typ


--   symbType :: IMType,
--   symbValue :: IMValue,
--   symbKind :: IMKind,
--   symbDeclPos :: SourcePos


-- DeclList → ',' Id DeclStmt' DeclList | ε
declList :: IMType -> P ()
declList typ =
  do
    _ <- punc_commaToken
    pos <- getPosition
    name <- idToken

    case typ of -- insercao na tabela de simbolos separada por casos userDefType e qualquer outro
    -- copiei de singleDecl
      TUserDefType nome -> (do 
        initUDT <- defUserDefTypeInit
        ifExec () (do
          val <- defUserDefTypeValue pos typ initUDT 
          symbtable_insert pos (idName name) (Symbol typ val KVar pos) 
          ))

      _ -> do
        c <- declStmt'
        ifExec ()(do -- so declara se tiver executing = True
          val <- case c of 
            Nothing -> get_default_value pos typ
            Just v -> coerce pos typ v

          let symb = Symbol typ val KVar pos
          symbtable_insert pos (idName name) symb
          )

    d <- declList typ
    return d
  <|>
    return ()

-- DeclStmt' → AttrStmt | ε
declStmt' :: P (Maybe IMValue) 
declStmt' = 
  do
    a <- attrStmt
    return (Just a)
    -- ponto a <- {1, 2}
  <|>
  do
    return Nothing

-- Var → Id Var'
var :: P (SourcePos, String)
var = do
  pos <- getPosition
  a <- idToken
  b <- var' pos
  return (pos, idName a)

-- [TO-DO] Var' → '[' Expr ']' | ε
var' :: SourcePos -> P ()
var' pos = 
  do
    a <- punc_lbracketToken
    throwError pos ("regra var' → [Expr] ainda n implemenetada")
    -- b <- expr
    -- c <- punc_rbracketToken
    -- return ()
    -- return([a]++b++[c])
  <|>
    return ()

-- VarList → ',' Var VarList | ε
varList :: P ()
varList = 
  do
    a <- punc_commaToken
    (pos, name) <- var
    storeWord pos name
    varList
  <|>
    return ()

-- Expr → ExprOr
expr :: P IMValue
expr = exprOr

-- ExprOr → ExprAnd ExprOr'
exprOr :: P IMValue
exprOr = do
  a <- exprAnd
  b <- exprOr' a

  return b

-- ExprOr' → '||' ExprAnd ExprOr' | ε
exprOr' :: IMValue -> P IMValue
exprOr' esq = 
  do
    pos <- getPosition
    a <- op_orToken
    b <- exprAnd 
    c <- ifExec esq (logical pos "||" (||) esq b)
    d <- exprOr' c
    return d
  <|>
    return esq

-- ExprAnd → ExprNot ExprAnd'
exprAnd :: P IMValue
exprAnd = do
  a <- exprNot
  b <- exprAnd' a
  
  return b

-- ExprAnd' → '&&' ExprNot ExprAnd' | ε
exprAnd' :: IMValue -> P IMValue
exprAnd' esq = 
  do
    pos <- getPosition
    a <- op_andToken
    b <- exprNot
    c <- ifExec esq (logical pos "&&" (&&) esq b)
    d <- exprAnd' c
    return d
  <|>
    return esq

-- ExprNot  → '!' ExprNot | ExprRel
exprNot :: P IMValue
exprNot = 
  do
    pos <- getPosition
    a <- op_notToken
    b <- exprNot
    ifExec b (case b of 
      VBool v -> return (VBool (not v))
      _ -> throwError pos ("!(not) exige booleano: " ++ showValue b))
  <|>
  do
    a <- exprRel
    return a

-- ExprRel → ExprAdd ExprRel'
exprRel :: P IMValue
exprRel = do
  a <- exprAdd
  b <- exprRel' a

  return b

-- ExprRel' → Op ExprAdd | ε
exprRel' :: IMValue -> P IMValue
exprRel' esq = 
  do
    pos <- getPosition
    a <- op
    b <- exprAdd
    c <- ifExec esq (compareVals pos a esq b)
    return c
  <|>
    return esq

-- ExprAdd → ExprMul ExprAdd'
exprAdd :: P IMValue
exprAdd = do
  a <- exprMul
  b <- exprAdd' a
  
  return b

-- ExprAdd' → '+' ExprMul ExprAdd' | '-' ExprMul ExprAdd' | ε
exprAdd' :: IMValue -> P IMValue
exprAdd' esq = 
  do
    pos <- getPosition
    a <- op_plusToken
    b <- exprMul
    c <- ifExec esq (arithmetic pos "+" (+) (+) esq b)
    d <- exprAdd' c
    return d
  <|>
  do
    pos <- getPosition
    a <- op_minusToken
    b <- exprMul
    c <- ifExec esq (arithmetic pos "-" (-) (-) esq b)
    d <- exprAdd' c
    return d
  <|>
    return esq

-- ExprMul → ExprUna ExprMul'
exprMul :: P IMValue
exprMul = do
  a <- exprUna
  b <- exprMul' a

  return b

-- ExprMul' → '*' ExprUna ExprMul' | '/' ExprUna ExprMul' | '%' ExprUna ExprMul' | ε
exprMul' :: IMValue -> P IMValue
exprMul' esq = 
  do
    pos <- getPosition
    a <- op_asteriskToken
    b <- exprUna
    c <- ifExec esq (arithmetic pos "*" (*) (*) esq b)
    d <- exprMul' c
    return d
  <|>
  do
    pos <- getPosition
    a <- op_slashToken
    b <- exprUna
    c <- ifExec esq (divide pos esq b)
    d <- exprMul' c
    return d
  <|>
  do
    pos <- getPosition
    a <- op_moduloToken
    b <- exprUna
    c <- ifExec esq (modulo pos esq b)
    d <- exprMul' c
    return d
  <|>
    return esq

-- ExprUna → '-' ExprUna | ExprPrim
exprUna :: P IMValue
exprUna = 
  do
    pos <- getPosition
    a <- op_minusToken
    b <- exprUna
    c <- ifExec b (unaryNegative pos b) 
    return c
  <|>
  do 
    a <- exprPrim
    return a

-- ExprPrim → '{' Args '}' | '[' ListTail | Id ExprPrim' | 'true' | 'false' | Int | Float | String



exprPrim :: P IMValue
exprPrim = 
  do
    a <- punc_lparenToken
    b <- expr
    c <- punc_rparenToken
    return b
  <|>
  do
    a <- punc_lbracketToken
    b <- listTail
    return b
  <|>
  do
    pos <- getPosition
    a <- idToken
    b <- exprPrim' pos (idName a)
    return b
  <|>
  do
    a <- kw_trueToken
    return (VBool True)
  <|>
  do
    a <- kw_falseToken
    return(VBool False)
  <|>
  do
    Token _ (Int n) <- intToken
    return (VInt n)
  <|>
  do
    Token _ (Float f) <- floatToken
    return (VFloat f)
  <|>
  do
    Token _ (String s) <- stringToken
    return (VString s)

    -- as <- subprogramCall
--     ifExec () (do
--       subp <- subprog_lookup pos name
--       _ <- runSubprogramCall pos subp as 
--       return ()
--       )

-- ExprPrim' → '[' Expr ']' | '{' Args '}' ExprPrim' | '.' Id ExprPrim' | ε
exprPrim' :: SourcePos -> String -> P IMValue
exprPrim' pos name = 
  do
    _ <- punc_lbracketToken
    ipos <- getPosition
    i <- expr
    _ <- punc_rbracketToken
    ifExec (VBool False) (do -- so le o elemento se tiver executing = True
      (_, val) <- symbtable_lookup pos name
      readIndex ipos name val i
      )
  <|>
  do
    as <- subprogramCall
    ifExec (VBool False) (do
      subp <- subprog_lookup pos name 
      case subType subp of
        Nothing -> throwError pos ("proc " ++ name ++ "  nao pode retornar val!!!!!1")
        Just _ -> do
          ret <- runSubprogramCall pos subp as
          case ret of 
            Just r -> return r
            Nothing -> throwError pos ("func " ++ name ++ "  nao retornou val :(")
      )
    
  <|>
  do
    -- agora a leitura eh por campos ja que na tabela de simbolos ta assim
    -- a <- punc_dotToken
    -- b <- idToken
    -- let nome = idName b
    -- let nomefinal = name++"."++nome
    -- se o prox eh ponto
    -- c <- exprPrim' pos name++"."++nome
    -- return c
    -- lookahead


    -- try (do
    --   _ <- lookAhead (punc_dotToken)
    --   c <- exprPrim' pos nomefinal
    --   return c)

    -- se nao
  
    fieldPos <- getPosition
    fields <- many1 (do
      _ <- punc_dotToken
      a <- idToken
      return (idName a)
      )
    
    ifExec (VBool False) (do
      checkFieldPath fieldPos name fields 
      let nomefinal = intercalate "." (name:fields)
      (_,val) <- symbtable_lookup fieldPos nomefinal 
      return val
      )

    -- printName nomefinal
    -- (typ, val) <- symbtable_lookup pos nomefinal
    -- (typ, val) <- calma
    -- return val
    -- return ([a]++[b]++c)
    -- throwError pos ("Kkkkkkkk ainda n implementamos ExpPrim' -> .Id ExprPrim'")
  <|>
  do
    ifExec (VBool False) (do
      (typ, val) <- symbtable_lookup pos name
      return val)
  -- <|>
  -- do
  --   return 

-- ListExpr → Expr ListExpr' | ε
listExpr :: P [IMValue]
listExpr = 
  do
    a <- expr
    b <- listExpr'
    return ([a]++b)
  <|>
    return []

-- ListExpr' → ',' ListExpr | ε
listExpr' :: P [IMValue]
listExpr' = 
  do
    a <- punc_commaToken
    b <- listExpr
    return b
  <|>
    return []

-- ListTail → Id '->' Expr '|' Expr ']' | ListExpr ']'
listTail :: P IMValue
listTail = 
  try
    (do
      pos <- getPosition
      a <- idToken
      b <- op_iteratorToken
      throwError pos ("ainda n implementamos ListTail -> Id '->' Expr")
      -- c <- expr
      -- d <- op_comprehensionToken
      -- e <- expr
      -- f <- punc_rbracketToken
      -- return ([a,b]++c++[d]++e++[f])
    )
  <|>
  do -- verifica se todos os itens da lista sao do msm tipo
    pos <- getPosition
    lista <- listExpr
    a <- punc_rbracketToken
    case lista of
      [] -> return (VList TInt [])
      (first:_) -> do
        let t = valueType first 
        if all (\v -> valueType v == t) lista then return (VList t lista) else throwError pos ("tipos diferentes na msm lista")

-- Op → '<=' | '>=' | '<' | '>' | '==' | '!='
op :: P Token
op = op_leqToken
  <|> op_geqToken
  <|> op_lesserToken
  <|> op_greaterToken
  <|> op_eqToken
  <|> op_neqToken
  

-----------------------------------------------------------------------------
-- FUNÇÕES AUXILIARES E AFINS
-----------------------------------------------------------------------------
-- token para string
idName :: Token -> String
idName (Token _ (Id s)) = s
idName t = show t

-- tipo para string
typeName :: IMType -> String
typeName tn = case tn of
  TInt -> "int"
  TBool -> "bool"
  TFloat -> "float"
  TString -> "string"
  TU8 -> "u8"
  TComplex -> "complex"
  TKernel -> "kernel"-- id simbolo.valor
  TImage -> "image"
  TSignal -> "signal"
  TList t -> "list<" ++ typeName t ++ ">"
  TMatrix t -> "matrix<" ++ typeName t ++ ">"
  TUserDefType name -> name
  __ -> "ainda nao definido"
-- valor para string
showValue :: IMValue -> String
showValue (VInt n) = show n 
showValue (VFloat f) = show f
showValue (VBool b) = if b then "true" else "false"
showValue (VString s) = s
showValue (VList _ vals) = "[" ++ intercalate ", " (map showValue vals) ++ "]"
showValue (VUserDefType udtName udtFields) = show udtName
  --mapM (\a -> showValue)-- pra cada field imprimir um showvalue 🧒🐦‍⬛
-- (\(_, t) -> get_default_value pos t) (structFields udtype)
showValue __ = "ERRO"
-- valor para tipo
valueType :: IMValue -> IMType 
valueType (VInt _) = TInt
valueType (VFloat _) = TFloat
valueType (VBool _) = TBool
valueType (VString _) = TString
valueType (VList t _) = TList t

throwError :: SourcePos -> String -> P e
throwError pos msg = liftIO (die ("[ERRO SEMÂNTICO (?)] na linha " ++ show (sourceLine pos) ++ ", coluna " ++ show (sourceColumn pos) ++ ": " ++ msg))


-- TABELA DE SÍMBOLOS
symbtable_insert :: SourcePos -> String -> Symbol -> P () -- n retorna valor
symbtable_insert pos name symb = do -- na posição pos...
  st <- getState
  -- state = scopes buffer executing
  -- map string symbol
  case scopes st of
    (Scope scName isSubProg symbTab : tail)
      -- member verifica se chave existe no mapa e retorna o bool da resposta
      | Map.member name symbTab ->  throwError pos ("'" ++ name ++ "' ja declarada neste escopo!!!" ) -- n deu certo...
      | otherwise -> do
        let symb' = case symbValue symb of -- diferenciando struct do resto
              VUserDefType n _ -> symb {symbValue = VUserDefType n []}
              _ -> symb
        putState st {scopes = Scope scName isSubProg (Map.insert name symb' symbTab):tail} -- ... insira var com tipo typ e valor val
        insertUDTFields pos name symb
    [] -> throwError pos ("pilha de escopos vazia") -- 

symbtable_find :: SourcePos -> String -> P Symbol
symbtable_find pos name = do
  st <- getState
  search (scopes st)
  where
    search [] = throwError pos ("var " ++ name ++ " nao declarada")
    search (sc:rest) = case Map.lookup name (symbolTable sc) of
      Just symb -> return symb
      Nothing -> if isSubProgCall sc then throwError pos ("var " ++ name ++ " nao declarada") else search rest 
    
symbtable_update :: SourcePos -> String -> IMValue -> P () -- n retorna valor
symbtable_update pos name (VUserDefType nUDT campos) = do -- na posição pos...
  symbtable_singleUpdate pos name (VUserDefType nUDT [])
  mapM_ (\(field, value) -> symbtable_update pos (name ++ "." ++ field) value) campos
  
symbtable_update pos name val = symbtable_singleUpdate pos name val -- pattern matching se for struct vai usar symbtable_update e se for qualquer outro vai usar symbtable_SingleUpdate 

symbtable_singleUpdate :: SourcePos -> String -> IMValue -> P () -- n retorna valor
symbtable_singleUpdate pos name val = do -- na posição pos...
  st <- getState
  newScopes <- update (scopes st)
  putState st {scopes = newScopes}
  where
    update [] = throwError pos ("'" ++ name ++ "' n declarado" ) -- n deu certo...
    update (sc : tail) = case Map.lookup name (symbolTable sc) of 
        Just symb -> return (sc {symbolTable = Map.insert name symb {symbValue = val} (symbolTable sc)} : tail) -- ... atualize o valor de var para val, o tipo continua
        Nothing
          | isSubProgCall sc -> throwError pos ("'" ++ name ++ "' n declarado" ) 
          | otherwise -> do
            tail' <- update tail
            return (sc : tail')

-- symbtable_remove :: SourcePos -> String -> P () -- n retorna valor
-- symbtable_remove pos var = do -- na posição pos...
--   st <- getState
--   newScopes <- remove (scopes st)
--   putState st {scopes = newScopes}
--   where
--     remove [] = throwError pos ("'" ++ var ++ "' n declarada" ) -- n deu certo...
--     remove (sc : tail) =
--       case Map.lookup var sc of
--         Just _ -> return (Map.delete var sc:tail) --  -- ... apague var !
--         Nothing -> do
--           tail' <- remove tail
--           return (sc : tail')

symbtable_lookup :: SourcePos -> String -> P (IMType, IMValue) -- retorno typ val
symbtable_lookup pos var = do -- na posição pos...
  symb <- symbtable_find pos var 
  case symbType symb of 
    TUserDefType name -> do -- remontagem dos valores de struct 
      udtype <- userDefType_lookup pos name -- pois so temos acesso ao nome do struct
      vals <- mapM (\(field, _) -> do
          (_, val) <- symbtable_lookup pos (var ++ "." ++ field)
          return (field, val)) (structFields udtype)
      
      return (symbType symb, VUserDefType name vals)
    _ -> return (symbType symb, symbValue symb)


-- TABELA DE SUBPROGRAMAS
-- state = escopo subprogs buffer exec
subprog_insert :: Subprogram -> P ()
subprog_insert sp = do
  st <- getState
  -- se encontrar, da merda
  -- se nao, insere 
  case find(\s -> subName s == subName sp) (subprograms st) of
    Just sp -> throwError (subDeclPos sp) ("subprograma " ++ subName sp ++ "ja foi definido anteriormente")
    Nothing -> putState st{subprograms = [sp] ++ subprograms st}
    
subprog_lookup :: SourcePos -> String -> P Subprogram
subprog_lookup pos name = do
  st <- getState 
  case find (\s -> subName s == name) (subprograms st) of
    Just sp -> return sp
    Nothing -> throwError pos ("subprograma " ++ name ++ " nao declarado")  

userDefType_insert :: UserDefType -> P()
userDefType_insert udtype = do
  st <- getState
  case find (\s -> structName s == structName udtype) (userDefinedTypes st) of 
    Just udt -> throwError (structDeclPos udtype) ("tipo " ++ structName udtype ++ " nao definido pelo usuario") 
    Nothing -> putState st{userDefinedTypes = [udtype] ++ userDefinedTypes st}


userDefType_lookup :: SourcePos -> String -> P UserDefType
userDefType_lookup pos name = do
  st <- getState
  case find (\s -> structName s == name) (userDefinedTypes st) of 
    Just udtype -> return udtype
    Nothing ->throwError pos ("tipo " ++ name ++ " nao definido pelo usuario")  


-- AVALIAÇÃO E VERIFICAÇÃO

get_default_value :: SourcePos -> IMType -> P IMValue
get_default_value _ TInt = return (VInt 0)
get_default_value _ TU8 = return (VInt 0)
get_default_value _ TFloat = return (VFloat 0.0)
get_default_value _ TBool = return (VBool False)
get_default_value _ TString = return (VString "")
get_default_value _ (TList t) = return (VList t [])
-- VUserDefType String [(String, IMValue)]
--structFields :: [(String, IMType)]
get_default_value pos (TUserDefType ud) = do
  udtype <- userDefType_lookup pos ud
  vals <- mapM (\(_, t) -> get_default_value pos t) (structFields udtype)
  return (VUserDefType ud (zip (map fst (structFields udtype)) vals))
get_default_value pos t = throwError pos ("tipo " ++ typeName t ++ " n implementado (ainda!)")
         
-- ACESSO INDEXADO A LISTAS
-- nome[i]: devolve o i-esimo elemento (indices comecam em 0)
readIndex :: SourcePos -> String -> IMValue -> IMValue -> P IMValue
readIndex pos name (VList _ vs) (VInt n)
  | n >= 0 && n < length vs = return (vs !! n)
  | otherwise = throwError pos ("indice " ++ show n ++ " fora dos limites de " ++ name ++ " (tamanho " ++ show (length vs) ++ ")")
readIndex pos _ (VList _ _) i = throwError pos ("o indice precisa ser int, recebeu " ++ showValue i)
readIndex pos name _ _ = throwError pos (name ++ " nao eh uma lista, nao pode ser indexada")

-- nome[i] <- v: devolve a lista com o i-esimo elemento trocado (apos coerce para o tipo dos elementos)
writeIndex :: SourcePos -> String -> IMValue -> IMValue -> IMValue -> P IMValue
writeIndex pos name (VList t vs) (VInt n) v
  | n >= 0 && n < length vs = do
      v' <- coerce pos t v
      return (VList t (take n vs ++ [v'] ++ drop (n + 1) vs))
  | otherwise = throwError pos ("indice " ++ show n ++ " fora dos limites de " ++ name ++ " (tamanho " ++ show (length vs) ++ ")")
writeIndex pos _ (VList _ _) i _ = throwError pos ("o indice precisa ser int, recebeu " ++ showValue i)
writeIndex pos name _ _ _ = throwError pos (name ++ " nao eh uma lista, nao pode ser indexada")

compatible :: IMType -> IMValue -> Bool
compatible TInt (VInt _) = True
compatible TFloat (VFloat _) = True

compatible TInt (VFloat _) = True -- float p int trunca
compatible TFloat (VInt _) = True -- int p float transforma em FLOAT
compatible TU8 (VInt _) = True 
compatible TU8 (VFloat _) = True -- float p u8 trunca
-- teremos compatibilidade entre inteiros e booleanos?
-- compatible TInt (VBool _) = True
-- compatible TBool (VInt _) = True
compatible TBool (VBool _) = True
compatible TString (VString _) = True
compatible (TUserDefType udt) (VUserDefType udt' _) = udt == udt' 
compatible (TList t) (VList _ vs) = all (compatible t) vs -- cada elemento precisa caber no tipo da lista ([] cabe em qualquer lista)
compatible _ _ = False



convert :: IMType -> IMValue -> IMValue
convert TInt (VFloat f) = VInt (truncate f)
convert TU8 (VFloat f) = VInt (truncate f)
convert TFloat (VInt n) = VFloat (fromIntegral n)
convert (TList t) (VList _ vs) = VList t (map (convert t) vs) -- converte elemento a elemento
convert _ v = v

-- isso aq eh mais pra U8 
checkRange :: SourcePos -> IMType -> IMValue -> P IMValue
checkRange pos TU8 (VInt n)
  | n < 0 || n > 255 = throwError pos ("valor n=" ++ show n ++ " fora da faixa [0,255]")
checkRange _ _ v = return v

coerce :: SourcePos -> IMType -> IMValue -> P IMValue
coerce pos typ val
  | not (compatible typ val) = throwError pos ("valor " ++ showValue val ++ " incompativel com tipo " ++ typeName typ)
  | otherwise = checkRange pos typ (convert typ val)

-- OPERAÇÕES !
-- adiçao subtraçao e multiplicaçao
-- código fonte -> string do operador -> inteiros -> float caso haja -> operando esquerdo -> operando direito -> resposta !
-- queria aproveitar o convert no retorno dessa funçao mas nao entendo mto de assinatura das funçoes 
arithmetic :: SourcePos -> String -> (Int -> Int -> Int) -> (Double -> Double -> Double) -> IMValue -> IMValue -> P IMValue
arithmetic _ _ opI _ (VInt a) (VInt b) = return (VInt (opI a b))
arithmetic _ _ _ opF (VFloat a) (VFloat b) = return (VFloat (opF a b))
arithmetic _ _ _ opF (VInt a) (VFloat b) = return (VFloat (opF (fromIntegral a) b))
arithmetic _ _ _ opF (VFloat a) (VInt b) = return (VFloat (opF a (fromIntegral b)))
arithmetic pos op _ _ a b = throwError pos ("operandos incompativeis na operacao " ++ op ++ " ---> "  ++ showValue a ++ " e " ++ showValue b)

--contudo temos a divisao por zero 
divide :: SourcePos -> IMValue -> IMValue -> P IMValue
divide pos _ (VInt 0) = throwError pos ("divisao por zero")
divide pos _ (VFloat 0.0) = throwError pos ("divisao por zero")
-- return pos, char da divisao, caso inteiro a operaçao eh div, caso float eh /, operando a e operando b
divide pos a b = arithmetic pos "/" div (/) a b

-- modulo !
modulo :: SourcePos -> IMValue -> IMValue -> P IMValue
modulo pos _ (VInt 0) = throwError pos ("erro !! modulo zero")
modulo _ (VInt a) (VInt b) = return (VInt (a `mod` b))
modulo pos a b = throwError pos ("% espera inteiros, recebeu " ++ showValue a ++ " e " ++ showValue b)

-- op unaria de valor negativo
unaryNegative :: SourcePos -> IMValue -> P IMValue
unaryNegative _ (VInt n) = return (VInt (negate n))
unaryNegative _ (VFloat f) = return (VFloat (negate f))
unaryNegative pos val = throwError pos ("operaçao unaria '-' espera int/float, recebeu " ++ showValue val)

-- ops booleanas
logical :: SourcePos -> String -> (Bool -> Bool -> Bool) -> IMValue -> IMValue -> P IMValue
logical _ _ opL (VBool a) (VBool b) = return (VBool (opL a b))
logical pos op _ a b = throwError pos (op ++ " espera bool, recebeu " ++ showValue a ++ " e " ++ showValue b)

-- COMPARAÇÕES !
compareVals :: SourcePos -> Token -> IMValue -> IMValue -> P IMValue
compareVals pos (Token _ opTkn) a b = do
  order <- case (a, b) of -- comparando os valores 
    (VInt x, VInt y) -> return (compare x y)
    (VFloat x, VFloat y) -> return (compare x y)
    (VInt x, VFloat y) -> return (compare (fromIntegral x) y)
    (VFloat x, VInt y) -> return (compare x (fromIntegral y))
    (VString x, VString y) -> return (compare x y)
    (VBool x, VBool y) 
      | opTkn == OP_EQ || opTkn == OP_NEQ -> return (compare x y)
    _ -> throwError pos ("comparacao entre valores incompativeis: " ++ showValue a ++ " e " ++ showValue b)
  
  return (VBool (case opTkn of
    OP_LESSER -> order == LT
    OP_GREATER -> order == GT
    OP_LEQ -> order /= GT
    OP_GEQ -> order /= LT
    OP_EQ -> order == EQ
    OP_NEQ -> order /= EQ
    ))


-- EXECUÇÕES E AFINS
-- p saber se a flag de execuçao esta V ou F
isExec :: P Bool
isExec = do
  st <- getState
  return (executing st)

-- rodando trecho independente da flag
withExec :: Bool -> P algo -> P algo
withExec run action = do
  st <- getState    
  let currExecVal = executing st          -- estado atual do executing
  putState st {executing = run}           -- estado que recebi em withExec
  r <- action                             -- trecho rodando
  st' <- getState                         -- releitura do estado
  putState st' {executing = currExecVal}  -- restauraçao da flag 
  return r

-- o que precisa ser feito caso executing == True
ifExec :: algo -> P algo -> P algo
ifExec defaultVal action = do
  exec <- isExec
  if exec then action else return defaultVal -- se executando faz a acao senao retorna defaultval
  
isBool :: SourcePos -> IMValue -> P Bool
isBool _ (VBool b) = return b 
isBool pos val = throwError pos ("condicao deve ser booleana, recebeu" ++ showValue val)

-- bloco de stmts ( Stmts )
-- possivelmente passaremos enterscope com o booleano falso porque todos os blocks nao sao subprogramas
runBlock :: String -> Bool -> P ()
runBlock str run = do
  a <- punc_lparenToken
  withExec run (do
    enterScope str False
    stmts
    exitScope
    )
  b <- punc_rparenToken

  return ()

-- AÇÕES DE ESCOPOS
-- ou eh um subprograma e o numero eh novo (possivelmente o numero passado +1)
-- ou nao eh um subprograma e o numero eh o mesmo do escopo anterior
-- 

--scopeName, scopeMaxDepth, symbolTable
-- ScopeKind STMT CALL 
-- parou? 
-- [(main, 1), (if, 0), (for, 0), (func1, 1), (func2, 1) (if, 0)]
-- subprograms
-- ideia genuina: manter todos os subprograms em uma tabela separada
-- nao afetaria os lookups normais na tabela porque eles so sao pesquisados durante as derivacoes de funcao!!!

enterScope :: String -> Bool -> P ()
enterScope scopeName isSubProgCall = do
  st <- getState
  putState st {scopes = Scope scopeName isSubProgCall Map.empty : scopes st} -- empilhar escopo !

exitScope :: P ()
exitScope = do
  st <- getState 
  case scopes st of
    [_] -> return () -- aqui seria o cenario de ter apenas as declaracoes de subprogs
    (_:tail) -> putState st {scopes = tail} -- desempilhar escopo descartando o começo (_)
    []  -> return () -- pilha de escopos vazia


-- [BUFFER]
listenWord :: SourcePos -> P String
listenWord pos = do
  st <- getState 
  case buffer st of 
    -- se tiver coisa no buffer
    (w:ws) -> do -- primeira palavra : palavras restantes
      putState st {buffer = ws} -- tirei palavra atual do buffer
      return w 
    -- se NAO tiver coisa no buffer
    [] -> do 
      end <- liftIO isEOF 
      if end -- se acabou antes da hora deu errado
        then throwError pos ("fim da entrada antes do esperado") 
        else do -- senao leia as novas entradas do terminal
          newLine <- liftIO getLine
          putState st {buffer = words newLine} -- words :: String -> [String] do Prelude
          listenWord pos 

parseAs :: SourcePos -> IMType -> String -> P IMValue
parseAs pos typ w = case typ of
  TInt -> case readMaybe w of 
    Just n -> return (VInt n)
    Nothing -> throwError pos ("'"++ w ++ "' nao eh int")
  TFloat -> case readMaybe w of 
    Just f -> return (VFloat f)
    Nothing -> throwError pos ("'"++ w ++ "' nao eh float")
  TU8 -> case readMaybe w of 
    Just u -> checkRange pos TU8 (VInt u)
    Nothing -> throwError pos ("'"++ w ++ "' nao eh u8")
  TBool -> case w of
    "true" -> return (VBool True) 
    "false" -> return (VBool False)
    _ -> throwError pos ("'"++ w ++ "' nao eh bool")
  -- string trivial ne
  TString -> return (VString w)
  -- tipo n implementado
  _ -> throwError pos ("listen de " ++ typeName typ ++ " ainda n implementado")
  
storeWord :: SourcePos -> String -> P ()
storeWord pos name = ifExec() (do -- se tiver exec
  (typ, _) <- symbtable_lookup pos name 
  w <- listenWord pos             -- leia a palavra
  val <- parseAs pos typ w        -- transforme de string p tipo dela
  symbtable_update pos name val   -- att o valor
  )
-----------------------------------------------------------------------------

printSubrogram :: Subprogram -> P ()
printSubrogram sub = do
  let name = subName sub
  liftIO (putStrLn ("NOME DO SUBPROGRAMA: " ++ name))
  liftIO (putStrLn "")
  
  tipo <- case subType sub of
          Nothing -> return "Procedure"
          Just typ -> return "Function"

  liftIO (putStr ("TIPO DO SUBPROGRAMA: " ++ tipo))
  liftIO (putStrLn "")
  
  let params = [typeName (paramType p) ++ (if isRef p then " &" else " ") ++ paramId p | p <- subParams sub]
  liftIO (putStr "PARAMETROS DO SUBPROGRAMA: {")
  liftIO ( putStrLn (intercalate ", " params ++ "}"))
  liftIO (putStrLn "")

  let lineDeclPos = sourceLine (subDeclPos sub)
  let colDeclPos = sourceColumn (subDeclPos sub)
  let lineBodyPos = sourceLine (subBodyPos sub)
  let colBodyPos = sourceColumn (subBodyPos sub)
  liftIO (putStrLn ("POSICAO DA DECLARACAO DO SUBPROGRAMA: " ++ show lineDeclPos ++ " " ++ show colDeclPos))
  liftIO (putStrLn ("POSICAO DO BODY DO SUBPROGRAMA: " ++ show lineBodyPos ++ " " ++ show colBodyPos))
  
printSubprogramList :: P ()
printSubprogramList = do
  st <- getState
  liftIO (putStrLn "---------------[SUBPROGRAMAS]---------------")
  case reverse (subprograms st) of
    [] -> liftIO (putStrLn "nenhum subprograma declarado")
    subprogs -> mapM_ printSubrogram (subprogs)

  -- symbType :: IMType,
  -- symbValue :: IMValue,
  -- symbKind :: IMKind,
  -- symbDeclPos :: SourcePos
--   data UserDefType = StructDef{
--   structName :: String,
--   structFields :: [(String, IMType)],
--   structDeclPos :: SourcePos -- ADICIONEI ISSO AQ PRA OUTAR O ERRO
-- }

printUserDefType :: UserDefType -> P ()
printUserDefType udtype = do
  let name = structName udtype

  liftIO (putStrLn ("NOME DO TIPO DEF PELO USUARIO: " ++ name))
  -- liftIO (putStrLn "")
  
  let fields = [fn ++ ": " ++ typeName(ft) | (fn, ft) <- structFields udtype]
  liftIO (putStr "FIELDS DO TIPO: {")
  liftIO ( putStrLn (intercalate ", " fields ++ "}"))
  -- liftIO (putStrLn "")

  let lineDeclPos = sourceLine (structDeclPos udtype)
  let colDeclPos = sourceColumn (structDeclPos udtype)
  liftIO (putStrLn ("POSICAO DA DECLARACAO DO USER DEF TYPE: (" ++ show lineDeclPos ++ "," ++ show colDeclPos ++ ")"))
  liftIO (putStrLn "\n\n")


printUserDefTypeList :: P ()
printUserDefTypeList = do
  st <- getState
  liftIO (putStrLn "---------------[USER DEFINED TYPES]---------------")
  case reverse (userDefinedTypes st) of
    [] -> liftIO (putStrLn "nenhum tipo definido pelo usuario")
    udtypes -> mapM_ printUserDefType (udtypes)

  -- symbType :: IMType,
  -- symbValue :: IMValue,
  -- symbKind :: IMKind,
  -- symbDeclPos :: SourcePos


printSymbol :: (String, Symbol) -> P ()
printSymbol (symbName, symb) = do
  liftIO (putStrLn (symbName ++ ": tipo=" ++ typeName (symbType symb) ++ ", valor=" ++ showValue (symbValue symb) ++ " linha=" ++ show (sourceLine (symbDeclPos symb))  ++ " coluna=" ++ show (sourceColumn (symbDeclPos symb))))


printSymbolTable :: P ()
printSymbolTable = do
  st <- getState
  case scopes st of
    [] -> liftIO (putStrLn "sem escopos na pilha para poder printar tabela de simbolos")
    (currScope:_) -> do
      liftIO (putStrLn ("---------------[TABELA DE SÍMBOLOS "++  scopeName currScope ++ "]---------------"))
      case Map.toList (symbolTable currScope) of
        []-> liftIO (putStrLn "tabela de simbolos vazia")
        symbtable -> mapM_ printSymbol symbtable
  -- liftIO (putStrLn "\n\n")


printScope :: Scope -> P ()
printScope sc = do
  let isSPCall = if isSubProgCall sc then " (chamada de subprog ou main)" else ""
  liftIO (putStrLn ("\n["++ scopeName sc ++"]" ++ isSPCall))
  mapM_ printSymbol (Map.toList (symbolTable sc))

printScopeStack :: String -> P () -- p sinalizar um nome especifico na pilha
printScopeStack label = do
  st <- getState 
  liftIO (putStrLn ("---------------[PILHA "++  label ++ "]---------------"))
  mapM_ printScope (scopes st)
  liftIO (putStrLn "\n\n")


printName :: String -> P ()
printName nome = do
  
  liftIO (putStrLn nome)

------------------------------------------------------------------------------

parser :: String -> [Token] -> IO (Either ParseError ())
parser fn tokens = runParserT defProgram (IMState [] [] [] [] True) fn tokens

main :: IO ()
main = do
        mapM_ (`hSetEncoding` utf8) [stdin, stdout, stderr] -- só pra printar na codificação 
        args <- getArgs
        case args of 
          [fn] -> do
            tokens <- getTokens fn
            result <- parser fn tokens
            case result of
            { Left err -> do {hPutStrLn stderr "🚨 Erro sintático !!!"; print err};
              Right () -> return () 
            }
          _ -> putStrLn "Please inform the input filename. Closing application..." 