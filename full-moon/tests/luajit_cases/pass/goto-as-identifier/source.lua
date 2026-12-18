-- goto is only a keyword in luajit when it is followed by a label name
t = { goto = 1 }
t.goto = t.goto + 1
self.goto("foo")
self:goto("foo")

goto = 1
print(goto)
goto("foo")

goto done
::done::
