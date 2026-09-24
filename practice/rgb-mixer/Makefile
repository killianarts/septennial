.PHONY: run app open clean deps

deps:
	vend get

run:
	sbcl --dynamic-space-size 4096 --disable-debugger --load run.lisp

app:
	sbcl --dynamic-space-size 4096 --disable-debugger --load build.lisp
	codesign --force --deep -s - RGBMixer.app

open: app
	open RGBMixer.app

clean:
	rm -rf RGBMixer.app
