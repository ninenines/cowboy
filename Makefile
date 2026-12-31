# See LICENSE for licensing information.

PROJECT = cowboy
PROJECT_DESCRIPTION = Small, fast, modern HTTP server.
PROJECT_VERSION = 2.23.0
PROJECT_REGISTERED = cowboy_clock

# Options.

PLT_APPS = public_key ssl # ct_helper gun common_test inets
CT_OPTS += -ct_hooks cowboy_ct_hook [] # -boot start_sasl
#CT_OPTS += +JPperf true +S 1

# Dependencies.

LOCAL_DEPS = crypto

DEPS = cowlib ranch
dep_cowlib = git https://github.com/ninenines/cowlib h3-max-headers
dep_ranch = git https://github.com/ninenines/ranch 1.8.1

ifneq ($(strip $(CORRAL_DEPS)),)
DEPS += corral
dep_corral = git https://github.com/ninenines/corral master
endif

DOC_DEPS = asciideck

TEST_DEPS = $(if $(CI_ERLANG_MK),ci.erlang.mk) ct_helper gun
dep_ct_helper = git https://github.com/ninenines/ct_helper master
dep_gun = git https://github.com/ninenines/gun master

# CI configuration.

dep_ci.erlang.mk = git https://github.com/ninenines/ci.erlang.mk master
DEP_EARLY_PLUGINS = ci.erlang.mk

AUTO_CI_OTP ?= OTP-LATEST-27+
AUTO_CI_WINDOWS ?= OTP-LATEST-27+

# Hex configuration.

define HEX_TARBALL_EXTRA_METADATA
#{
	licenses => [<<"ISC">>],
	links => #{
		<<"User guide">> => <<"https://ninenines.eu/docs/en/cowboy/latest/guide/">>,
		<<"Function reference">> => <<"https://ninenines.eu/docs/en/cowboy/latest/manual/">>,
		<<"GitHub">> => <<"https://github.com/ninenines/cowboy">>,
		<<"Sponsor">> => <<"https://github.com/sponsors/essen">>
	}
}
endef

hex_req_ranch = >= 1.8.0 and < 3.0.0
hex_req_cowlib = >= 2.24.0 and < 3.0.0

# Standard targets.

include erlang.mk

# Extra files to include in Hex package.

HEX_TARBALL_FILES += doc/src/guide/security_model.asciidoc \
	doc/src/guide/security_checklist.asciidoc

# Don't run the examples and performance test suites by default.

ifndef FULL
CT_SUITES := $(filter-out examples http_perf ws_perf,$(CT_SUITES))
endif

# Don't run HTTP/3 test suites on Windows or FreeBSD.
# quicer does not build there. The client tests include
# quicer.hrl, and test-build compiles every suite, so the
# test compile does not define CORRAL on these platforms.

ifneq ($(filter $(PLATFORM),msys2 freebsd),)
CT_SUITES := $(filter-out draft_h3_webtransport http3 rfc9114 rfc9204 rfc9220,$(CT_SUITES))
endif

# Compile options.

ERLC_OPTS += +warn_missing_spec +warn_untyped_record # +bin_opt_info
TEST_ERLC_OPTS += +'{parse_transform, eunit_autoexport}'

ifneq ($(strip $(CORRAL_DEPS)),)
ERLC_OPTS += -D CORRAL=1
ifeq ($(filter $(PLATFORM),msys2 freebsd),)
TEST_ERLC_OPTS += -D CORRAL=1
endif
endif

# Generate rebar.config on build.

app:: rebar.config

# Dialyze the tests.

#DIALYZER_OPTS += --src -r test

# Prepare for the release.

prepare_tag:
	$(verbose) $(warning Hex metadata: $(HEX_TARBALL_EXTRA_METADATA))
	$(verbose) echo
	$(verbose) echo -n "Most recent tag:            "
	$(verbose) git tag --sort taggerdate | tail -n1
	$(verbose) git verify-tag `git tag --sort taggerdate | tail -n1`
	$(verbose) echo -n "MAKEFILE: "
	$(verbose) grep -m1 PROJECT_VERSION Makefile
	$(verbose) echo -n "APP:                 "
	$(verbose) grep -m1 vsn ebin/$(PROJECT).app | sed 's/	//g'
	$(verbose) echo -n "GUIDE:  "
	$(verbose) grep -h dep_$(PROJECT)_commit doc/src/guide/*.asciidoc || true
	$(verbose) echo
	$(verbose) echo "Links in the README:"
	$(verbose) grep http.*:// README.asciidoc
	$(verbose) echo
	$(verbose) echo "Titles in most recent CHANGELOG:"
	$(verbose) for f in `ls -rv doc/src/guide/migrating_from_*.asciidoc | head -n1`; do \
		echo $$f:; \
		grep == $$f; \
	done
	$(verbose) echo
	$(verbose) echo -n "LICENSE: " ; head -n1 LICENSE
	$(verbose) echo -n "Guide:   " ; grep Copyright doc/src/guide/introduction.asciidoc
	$(verbose) echo
	$(verbose) echo "Dependencies:"
	$(verbose) grep ^DEPS Makefile || echo "DEPS ="
	$(verbose) grep ^dep_ Makefile || true
	$(verbose) grep ^hex_req_ Makefile || true
	$(verbose) echo
	$(verbose) echo "rebar.config:"
	$(verbose) cat rebar.config || true
