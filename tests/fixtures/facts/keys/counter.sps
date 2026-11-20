(import (chezscheme) (datum))
(def-counter hits)
(display (list (next-hits) hits))
