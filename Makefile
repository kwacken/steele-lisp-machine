OBJS = registers.o controllers.o interbus.o util.o external.o
CSC = csc
CFLAGS = -c
LFLAGS = 

main : $(OBJS) main.scm
	$(CSC) $(LFLAGS) $(OBJS) main.scm -o main

clean:
	\rm *.o main

registers.o : registers.scm
	$(CSC) $(CFLAGS) registers.scm

controllers.o : controllers.scm
	$(CSC) $(CFLAGS) controllers.scm

interbus.o : interbus.scm
	$(CSC) $(CFLAGS) interbus.scm

util.o : util.scm
	$(CSC) $(CFLAGS) util.scm

external.o : external.scm
	$(CSC) $(CFLAGS) external.scm
