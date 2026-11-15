LD V5, 0

repeat:
    ADD V5, 1
    SE V5, 3
    JP repeat

stop:
    JP stop
