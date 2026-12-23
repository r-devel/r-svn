MKHIDE = ../mkhide.exe
include ../MkRules

CPPFLAGS=-DWin32 -I. -I../../include
LINKFLAGS=-s

gl.a: getline.o wc_history.o

hides: getline.hide wc_history.hide

test: testgl.exe
	$(ECHO) starting testgl. Hit CRTL+BREAK to stop it.
	testgl.exe

testgl.exe: testgl.o getline.o	


clean:
	$(RM) *.o *~ *.exe *.exp *.hide gl.a
