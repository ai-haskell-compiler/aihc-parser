{- ORACLE_TEST pass -}
module StringEscapeAllNames where

x = "\NUL\SOH\STX\ETX\EOT\ENQ\ACK\BEL\BS\HT\LF\VT\FF\CR\SO\SI\DLE"

y = "\DC1\DC2\DC3\DC4\NAK\SYN\ETB\CAN\EM\SUB\ESC\FS\GS\RS\US\SP\DEL"

z = ['\NUL', '\SOH', '\SO', '\SI', '\EM', '\SP', '\DEL']

w = "\SO\&H\SOHO\SO"
