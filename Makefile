TARGET = xmonad
SRCS = xmonad.hs $(wildcard lib/*.hs)

.PHONY: all check pull

all: $(TARGET)

$(TARGET): $(SRCS)
	@if [ -x "./$(TARGET)" ]; then \
		./$(TARGET) --recompile; \
	else \
		./build; \
	fi

pull:
	git pull --ff-only
	$(MAKE) $(TARGET)
