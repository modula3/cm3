set pagination off
handle SIGUSR2 nostop noprint pass
handle SIGXCPU nostop noprint pass
handle SIGPWR nostop noprint pass
break Main.m3:18
run
bt 3
print n
print t
print p
print p.x
print r
print r^
print r.name
print r.next^
print sum
print Main.gList^
print Main.gName
finish
continue
