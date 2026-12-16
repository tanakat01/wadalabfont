
.SUFFIXES:	.l .o

OBJS	=	init.o etc.o addprim.o dist.o draw.o drag-line.o \
		skel-lib.o edprim.o nolink.o delprim.o primdisp.o edhira.o \
		addhira.o primdef.o movebox.o resizebox.o slider.o \
		message.o aplyknj.o han2zen.o whichprim.o affinprim.o \
		hirapoint.o edjoint.o loop.o kinput.o delhirapnt.o \
		xyunit.o 

%.o : %.l
	echo '(' compfile '"'$<'"' '"'$@'"' ')' >> COMPFILE

all : $(OBJS)
