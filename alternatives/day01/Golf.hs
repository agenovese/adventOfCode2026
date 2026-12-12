import Data.List
main=readFile"input.txt">>= \s->let f g=product.map snd.take 3.sort$[(g$length x,head x)|x<-group$sort[x|[(x,"")]<-reads<$>lines s]] in putStrLn.unwords$map(show.f)[id,negate]
