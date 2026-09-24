.PHONY: run app open clean deps

deps:
	vend get

run:
	sbcl --dynamic-space-size 4096 --disable-debugger --load run.lisp

app:
	sbcl --dynamic-space-size 4096 --disable-debugger --load build.lisp
	codesign --force --deep -s - Converter.app

open: app
	open Converter.app

clean:
	rm -rf Converter.app
