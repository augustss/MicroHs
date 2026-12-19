-- Re-export a class and a same-named plain value: the method
-- AssocCls.m must not swallow AssocVal.m in the export list.
-- Keep AssocCls.m in assocTable via a qualified import so gatherAssoc is exercised.
module AssocRe(C, m) where

import qualified AssocCls
import AssocCls hiding (m)
import AssocVal
