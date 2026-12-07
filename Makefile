TARGET=xmonad
SRCS=xmonad.hs lib/*.hs

check: 
	if [ -e ${TARGET} ] ;\
	then ./${TARGET} --recompile ;\
	else ./build ;\
	fi


${TARGET} : build ${SRCS}
	./build
	
	
install:
	install -m 755 /home/haskell/.config/xmonad/xmonad /usr/local/bin/xmonad
