{-# LANGUAGE GHC2021 #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

module Main where

import Data.Kind

type family Sql92DeleteExpressionSyntax (a :: Type) :: Type

type family Sql92DeleteSyntax (a :: Type) :: Type

type family Sql92ExpressionFieldNameSyntax (a :: Type) :: Type

type family Sql92ExpressionSelectSyntax (a :: Type) :: Type

type family Sql92ExpressionValueSyntax (a :: Type) :: Type

type family Sql92FromExpressionSyntax (a :: Type) :: Type

type family Sql92FromTableSourceSyntax (a :: Type) :: Type

type family Sql92InsertExpressionSyntax (a :: Type) :: Type

type family Sql92InsertSyntax (a :: Type) :: Type

type family Sql92InsertValuesExpressionSyntax (a :: Type) :: Type

type family Sql92InsertValuesSelectSyntax (a :: Type) :: Type

type family Sql92InsertValuesSyntax (a :: Type) :: Type

type family Sql92OrderingExpressionSyntax (a :: Type) :: Type

type family Sql92ProjectionExpressionSyntax (a :: Type) :: Type

type family Sql92SelectOrderingSyntax (a :: Type) :: Type

type family Sql92SelectSelectTableSyntax (a :: Type) :: Type

type family Sql92SelectSyntax (a :: Type) :: Type

type family Sql92SelectTableExpressionSyntax (a :: Type) :: Type

type family Sql92SelectTableFromSyntax (a :: Type) :: Type

type family Sql92SelectTableProjectionSyntax (a :: Type) :: Type

type family Sql92TableSourceExpressionSyntax (a :: Type) :: Type

type family Sql92TableSourceSelectSyntax (a :: Type) :: Type

type family Sql92UpdateExpressionSyntax (a :: Type) :: Type

type family Sql92UpdateFieldNameSyntax (a :: Type) :: Type

type family Sql92UpdateSyntax (a :: Type) :: Type

type family Sql92ValueSyntax (a :: Type) :: Type

type Sql92SelectSanityCheck select =
  ( Sql92FromExpressionSyntax (Sql92SelectTableFromSyntax (Sql92SelectSelectTableSyntax select))
      ~ Sql92SelectTableExpressionSyntax (Sql92SelectSelectTableSyntax select),
    Sql92TableSourceSelectSyntax (Sql92FromTableSourceSyntax (Sql92SelectTableFromSyntax (Sql92SelectSelectTableSyntax select))) ~ select,
    Sql92ProjectionExpressionSyntax (Sql92SelectTableProjectionSyntax (Sql92SelectSelectTableSyntax select))
      ~ Sql92SelectTableExpressionSyntax (Sql92SelectSelectTableSyntax select),
    Sql92OrderingExpressionSyntax (Sql92SelectOrderingSyntax select)
      ~ Sql92SelectTableExpressionSyntax (Sql92SelectSelectTableSyntax select),
    Sql92TableSourceExpressionSyntax (Sql92FromTableSourceSyntax (Sql92SelectTableFromSyntax (Sql92SelectSelectTableSyntax select)))
      ~ Sql92SelectTableExpressionSyntax (Sql92SelectSelectTableSyntax select)
  )

type Sql92SanityCheck cmd =
  ( Sql92SelectSanityCheck (Sql92SelectSyntax cmd),
    Sql92ExpressionValueSyntax (Sql92InsertValuesExpressionSyntax (Sql92InsertValuesSyntax (Sql92InsertSyntax cmd))) ~ Sql92ValueSyntax cmd,
    Sql92ExpressionValueSyntax (Sql92UpdateExpressionSyntax (Sql92UpdateSyntax cmd)) ~ Sql92ValueSyntax cmd,
    Sql92ExpressionValueSyntax (Sql92DeleteExpressionSyntax (Sql92DeleteSyntax cmd)) ~ Sql92ValueSyntax cmd,
    Sql92SelectTableExpressionSyntax (Sql92SelectSelectTableSyntax (Sql92SelectSyntax cmd))
      ~ Sql92InsertValuesExpressionSyntax (Sql92InsertValuesSyntax (Sql92InsertSyntax cmd)),
    Sql92SelectTableExpressionSyntax (Sql92SelectSelectTableSyntax (Sql92SelectSyntax cmd))
      ~ Sql92UpdateExpressionSyntax (Sql92UpdateSyntax cmd),
    Sql92DeleteExpressionSyntax (Sql92DeleteSyntax cmd)
      ~ Sql92UpdateExpressionSyntax (Sql92UpdateSyntax cmd),
    Sql92ExpressionSelectSyntax (Sql92InsertExpressionSyntax (Sql92InsertSyntax cmd))
      ~ Sql92SelectSyntax cmd,
    Sql92InsertValuesSelectSyntax (Sql92InsertValuesSyntax (Sql92InsertSyntax cmd))
      ~ Sql92SelectSyntax cmd,
    Sql92UpdateFieldNameSyntax (Sql92UpdateSyntax cmd)
      ~ Sql92ExpressionFieldNameSyntax (Sql92InsertValuesExpressionSyntax (Sql92InsertValuesSyntax (Sql92InsertSyntax cmd)))
  )

type family BS be :: Type

class (Sql92SanityCheck (BS be)) => K be

data M s

type instance BS (M s) = s

instance (Sql92SanityCheck s) => K (M s)

main :: IO ()
main = print 1
