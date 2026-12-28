.PHONY: deps test compile-clean

# ASDF looks only in this tree (the design system and vendored/), never in ~/common-lisp/.
SBCL = sbcl --noinform --non-interactive --no-sysinit --no-userinit
REGISTRY = --eval '(require :asdf)' \
	--eval '(asdf:initialize-source-registry (list :source-registry (list :tree (uiop:getcwd)) :ignore-inherited-configuration))'

# almighty-bolt in vendored/: the checkout beside this one, if there is one, so that a change to the
# library is seen here at once, or else a clone. Then what the library needs, if it has not got it.
deps:
	mkdir -p vendored
	@[ -e vendored/almighty-bolt ] || if [ -d ../almighty-bolt ]; \
	then ln -s ../../almighty-bolt vendored/almighty-bolt; \
	else git clone https://github.com/killianarts/almighty-bolt.git vendored/almighty-bolt; fi
	@[ -e vendored/almighty-bolt/vendored/lisp-unit2 ] || $(MAKE) -C vendored/almighty-bolt third-party

# Apps drawn in the themes and worked with no window, after compiling the design system without a
# warning.
test: compile-clean
	$(SBCL) $(REGISTRY) --eval '(asdf:test-system "almighty-bolt-almighty")'

compile-clean:
	$(SBCL) --load scripts/compile-clean.lisp
