.PHONY: run app open clean

run:
	sbcl --dynamic-space-size 4096 --disable-debugger --load run.lisp

app:
	sbcl --dynamic-space-size 4096 --disable-debugger --load build.lisp
	codesign --force --deep -s - Window.app

open: app
	open Window.app

clean:
	rm -rf Window.app
