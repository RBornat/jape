How to build Jape on MacOS 
==========================

     April 2018
     updated January 2023
     updated November 2026


2023 (RB) Currently I build MacOS Jape on Catalina (10.15) and Ventura (13.0), using OCaml
4.12.0 and Java 16.0.  I build Linux Jape with the same Ocaml and Java, but on
VirtualBox with a Linux emulator; likewise Windows Jape.

2026 (BS) I built MacOS Jape on my M2 laptop today for OS/X Golden Gate (27.2.1). I started with neither an Ocaml installation nor Xcode.

Additional steps to build the engine before following the 
recipe below were:

a. Install opam
```
    brew install opam
    opam init
```

b. Install ocaml 4.x
```
    opam install 4.14.5
```

c. Install ant
```
    brew install opam
```

d. Install ocamlbuild (Dune predecessor)
```
    opam install ocamlbuild
```

e. Compile (and test) the engine itself (= step 5 below)
```
    make local
    make run
```


    

To build Jape for MacOS
-----------------------

1.  Install the developer tools (get them from Apple; these days I think you
    have to get them by installing Xcode and then asking Xcode to install them).
    You will also need git, if it isn't in the developer tools.

2.  Make sure ant (installed by the developer tools) is known to the shell. 
    If it isn't, install it with homebrew.
    
3.  You will need OCaml to build the jape ‘engine’ (at time of writing I use 4.12.0)

4.  You will need a lateish Java, because the Jape build mechanism uses jlink and jmod and jre.

5.  In the directory where you found this file (...../distrib/MacOSX):  
        `make local`  
    builds the engine and the GUI interface, bundles them together and puts them
    in ./build/Jape.app;  
        `make run`  
    lets you try it out. If it works, move build/Jape.app where you like.

Contact
-------

Build originally documented by Richard Bornat.
Subsequently edited by Richard and by Bernard Sufrin (\@ cs ox ac uk) (\@ icloud com).
