-- Re-export a class and a same-named plain value: the method
-- AssocCls.m must not swallow AssocVal.m in the export list.
module AssocRe(C, m) where

import AssocCls hiding (m)
import AssocVal
