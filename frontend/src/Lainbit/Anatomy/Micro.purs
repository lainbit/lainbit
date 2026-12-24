module Lainbit.Anatomy.Micro (Micro, micro) where

foreign import data Micro :: Type

foreign import microImpl :: Micro

micro :: Micro
micro = microImpl
