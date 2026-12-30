MODULE_big = imboy_verify_ed25519
OBJS = imboy_verify_ed25519.o
PG_CONFIG ?= pg_config
PG_CPPFLAGS += $(shell pkg-config --cflags libcrypto)
SHLIB_LINK += $(shell pkg-config --libs libcrypto)
PGXS := $(shell $(PG_CONFIG) --pgxs)
include $(PGXS)
