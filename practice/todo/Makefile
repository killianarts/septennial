.PHONY: run app open clean deps

deps:
	vend get

run:
	sbcl --dynamic-space-size 4096 --disable-debugger --load run.lisp

app:
	sbcl --dynamic-space-size 4096 --disable-debugger --load build.lisp
	codesign --force --deep -s - Todo.app

open: app
	open Todo.app

clean:
	rm -rf Todo.app
