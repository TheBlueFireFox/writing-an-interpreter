module Evaluator (evalProgram) where

import Ast qualified
import Control.Monad (foldM)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (runExceptT)
import Data.HashMap.Strict (HashMap, fromList, (!?))
import Data.Int (Int64)
import Data.List (genericIndex)
import Data.Maybe (fromMaybe)
import Environment qualified as Env
import Object (Result, failWith, returnWith)
import Object qualified
import Text.Printf (printf)

evalProgram :: Object.Env -> Ast.Program -> IO (Either String (Object.Object, Object.Env))
evalProgram env prog = do
    res <- evalProgramHelper env prog
    case res of
        Left (Object.Error err) -> pure $ Left err
        Left (Object.Return ret) -> pure $ Right ret
        Right ret -> pure $ Right ret

evalProgramHelper :: Object.Env -> Ast.Program -> IO (Either Object.Unwind (Object.Object, Object.Env))
evalProgramHelper env (Ast.Program statements) = runExceptT $ inner env Object.Null statements
  where
    inner env' lst [] = pure (lst, env')
    inner env' _ (curr : cs) = do
        (next, env'') <- evalStatement env' curr
        inner env'' next cs

evalStatement :: Object.Env -> Ast.Statement -> Result (Object.Object, Object.Env)
evalStatement env statement = case statement of
    Ast.LetStatement ident expr -> (Object.Null,) <$> evalLetStatement env ident expr
    Ast.ReturnStatement expr -> returnWith =<< inner evalExpression expr
    Ast.ExpressionStatement expr -> inner evalExpression expr
  where
    inner fn param = (,env) <$> fn env param

evalLetStatement :: Object.Env -> Ast.Identifier -> Ast.Expression -> Result Object.Env
evalLetStatement env (Ast.Identifier ident) expr = do
    res <- evalExpression env expr
    liftIO $ Env.setEnv env ident res

evalBlock :: Object.Env -> Ast.Block -> Result Object.Object
evalBlock env (Ast.Block statements) = inner env Object.Null statements
  where
    inner _ acc [] = pure acc
    inner env' _ (c : cs) = do
        (curr, env'') <- evalStatement env' c
        inner env'' curr cs

evalExpression :: Object.Env -> Ast.Expression -> Result Object.Object
evalExpression env expr =
    case expr of
        Ast.IdentExpr (Ast.Identifier v) -> evalIdent env v
        Ast.IntegerExpr v -> pure $ Object.IntObj v
        Ast.BooleanExpr v -> pure $ Object.BoolObj v
        Ast.StrExpr v -> pure $ Object.StrObj v
        Ast.PrefixExpr op e -> evalOneM env (evalPrefix op) e
        Ast.InfixExpr op l r -> evalTwoExpr (evalInfix op) env l r
        Ast.IfExpr cond cons alt -> evalIfExpr env cond cons alt
        Ast.FnExpr params blk -> pure $ Object.FnObj params blk env
        Ast.CallExpr fn args -> evalCallExpr fn args env
        Ast.ArrExpr objs -> Object.ArrObj <$> evalExpressions env objs
        Ast.IndExpr left index -> evalIndexExpr env left index
        Ast.HashExpr m -> evalHashExpr env m

evalIndexExpr :: Object.Env -> Ast.Expression -> Ast.Expression -> Result Object.Object
evalIndexExpr = evalTwoExpr fn
  where
    fn l' r' =
        case (l', r') of
            (Object.ArrObj objs, Object.IntObj v) -> pure $ evalArrayIndexExpr objs v
            (Object.HashObj objs, v) -> evalHashIndexExpr objs v
            (l, _) -> failWith $ "index operator not supported: " ++ Object.typeObject l

evalArrayIndexExpr :: (Integral a) => [Object.Object] -> a -> Object.Object
evalArrayIndexExpr objs index
    | index < 0 || length objs <= fromIntegral index = Object.Null
    | otherwise = genericIndex objs index

evalHashIndexExpr :: HashMap Object.HashableObject Object.Object -> Object.Object -> Result Object.Object
evalHashIndexExpr m key = case Object.toHashKey key of
    Left err -> failWith err
    Right hashableKey -> pure $ fromMaybe Object.Null $ m !? hashableKey

unknownOperator :: String
unknownOperator = "unknown operator: "

evalPrefix :: Ast.UniOp -> Object.Object -> Result Object.Object
evalPrefix op obj = case obj of
    Object.BoolObj b -> process evalBoolPrefix b
    Object.IntObj i -> process evalIntPrefix i
    _ -> unknownOps
  where
    unknownOps = failWith $ unknownOperator ++ (Ast.dprint op) ++ (Object.typeObject obj)
    process f v = maybe unknownOps pure =<< f op v

evalBoolPrefix :: (Applicative f) => Ast.UniOp -> Bool -> f (Maybe Object.Object)
evalBoolPrefix op v = case op of
    Ast.Not -> pure $ Just $ Object.BoolObj (not v)
    _ -> pure $ Nothing

evalIntPrefix :: (Applicative f) => Ast.UniOp -> Int64 -> f (Maybe Object.Object)
evalIntPrefix op v = case op of
    Ast.Neg -> pure $ Just $ Object.IntObj (negate v)
    _ -> pure $ Nothing

evalInfix :: Ast.BinOp -> Object.Object -> Object.Object -> Result Object.Object
evalInfix op ll rr = case (ll, rr) of
    (Object.IntObj l, Object.IntObj r) -> process evalIntInfix l r
    (Object.StrObj l, Object.StrObj r) -> process evalStrInfix l r
    (Object.BoolObj l, Object.BoolObj r) -> process evalBoolInfix l r
    _ -> unknownOps
  where
    unknownOps = checkOps ll rr (Ast.dprint op)

    process f l r = maybe unknownOps pure =<< f op l r

checkOps :: Object.Object -> Object.Object -> [Char] -> Result Object.Object
checkOps l r s = failWith $ pref ++ ls ++ " " ++ s ++ " " ++ rs
  where
    ls = Object.typeObject l
    rs = Object.typeObject r
    pref
        | ls == rs = unknownOperator
        | otherwise = "type mismatch: "

evalIntInfix :: Ast.BinOp -> Int64 -> Int64 -> Result (Maybe Object.Object)
evalIntInfix op l r =
    case op of
        Ast.Add -> process (+)
        Ast.Subtract -> process (-)
        Ast.Multiply -> process (*)
        Ast.Divide -> Just <$> evalTwoDiv l r
        Ast.Equals -> process (==)
        Ast.NotEquals -> process (/=)
        Ast.Less -> process (<)
        Ast.Greater -> process (>)
  where
    process f = pure $ Just $ Object.toObj $ f l r

evalTwoDiv :: Int64 -> Int64 -> Result Object.Object
evalTwoDiv l r
    | r == 0 = failWith "division by zero"
    | l == minBound && r == (-1) = failWith "arithmetic overflow"
    | otherwise = pure $ Object.IntObj $ quot l r

evalStrInfix :: Ast.BinOp -> String -> String -> Result (Maybe Object.Object)
evalStrInfix op l r = case op of
    Ast.Add -> process (++)
    Ast.Equals -> process (==)
    Ast.NotEquals -> process (/=)
    Ast.Less -> process (<)
    Ast.Greater -> process (>)
    _ -> pure Nothing
  where
    process f = pure $ Just $ Object.toObj $ f l r

evalBoolInfix :: Ast.BinOp -> Bool -> Bool -> Result (Maybe Object.Object)
evalBoolInfix op l r = case op of
    Ast.Equals -> process (==)
    Ast.NotEquals -> process (/=)
    Ast.Less -> process (<)
    Ast.Greater -> process (>)
    _ -> pure Nothing
  where
    process f = pure $ Just $ Object.toObj $ f l r

evalTwoExpr ::
    (Object.Object -> Object.Object -> Result b) ->
    Object.Env ->
    Ast.Expression ->
    Ast.Expression ->
    Result b
evalTwoExpr fn env left right = do
    l' <- evalExpression env left
    r' <- evalExpression env right
    fn l' r'

evalOneM ::
    Object.Env ->
    (Object.Object -> Result b) ->
    Ast.Expression ->
    Result b
evalOneM env fun val = fun =<< evalExpression env val

evalIdent :: Object.Env -> String -> Result Object.Object
evalIdent env name = do
    res <- liftIO (Env.getEnv env name)
    case res of
        Just has -> pure has
        Nothing -> failWith $ "identifier not found: " ++ name

evalIfExpr :: Object.Env -> Ast.Expression -> Ast.Block -> Maybe Ast.Block -> Result Object.Object
evalIfExpr env cond cons alt = handleIf =<< evalExpression env cond
  where
    handleIf c
        | evalTruthy c = evalBlock env cons
        | otherwise = handleAlt alt

    handleAlt = maybe (pure Object.Null) (evalBlock env)

evalTruthy :: Object.Object -> Bool
evalTruthy o = case o of
    Object.BoolObj b -> b
    Object.Null -> False
    _ -> True

evalCallExpr :: Ast.Expression -> [Ast.Expression] -> Object.Env -> Result Object.Object
evalCallExpr fn args env = do
    l' <- evalExpression env fn
    r' <- evalExpressions env args
    case (l', r') of
        (Object.FnObj params body fnEnv, args') -> applyFn params body fnEnv args'
        (Object.BuiObj fn', args') -> fn' args'
        (l, _) -> failWith $ "not a function: " ++ Object.typeObject l

evalExpressions :: Env.Env Object.Object -> [Ast.Expression] -> Result [Object.Object]
evalExpressions env = mapM (evalExpression env)

applyFn :: [Ast.Identifier] -> Ast.Block -> Object.Env -> [Object.Object] -> Result Object.Object
applyFn params body fnEnv args
    | lenParams /= lenArgs = failWith $ printf "wrong number of arguments. got=%d, want=%d" lenArgs lenParams
    | otherwise = do
        efn <- extendFnEnv params fnEnv args
        Object.catchReturn $ evalBlock efn body
  where
    lenParams = length params
    lenArgs = length args

extendFnEnv :: [Ast.Identifier] -> Object.Env -> [Object.Object] -> Result Object.Env
extendFnEnv params fnEnv args = do
    fenv <- liftIO $ Env.newEnclosedEnv fnEnv
    -- zip is okay here as we ensure on applyFn that params and args are of equal length
    foldM apply fenv (zip params args)
  where
    apply env (Ast.Identifier param, arg) = liftIO $ Env.setEnv env param arg

evalHashExpr :: Object.Env -> [(Ast.Expression, Ast.Expression)] -> Result Object.Object
evalHashExpr env = fmap (Object.HashObj . fromList) . traverse handleExpr
  where
    handleExpr (k, v) = do
        k' <- evalExpression env k
        keyHash <- either failWith pure $ Object.toHashKey k'
        value <- evalExpression env v
        pure (keyHash, value)
