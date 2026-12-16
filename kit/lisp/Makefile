.l.o:
	echo $<
all : newload.dump

newload.dump : newjoint.o mincho.o center.o limit.o unit.o gothic.o disp.o pack.o transform.o lib.o yokosort.o type1.o naal.o hiranew.o all.l hiramin.l prim-hira.l prim-kata.l prim-sym.l prim-gothic.l server.l outline.o

window.o : window.c
	gcc -c -I/usr/local/lib/utilisp/ -fwritable-strings -O $<

