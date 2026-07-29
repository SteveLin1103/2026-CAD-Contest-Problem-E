ICCAD 2026 Contest - Problem E
Beta Trial Submission README
================================

1. Submission Contents
----------------------

This submission uses the source-code + Makefile method.

Included files:

    main_beta.cpp
    Makefile
    README.txt

The executable is not included. It will be generated on the Linux system
by running the Makefile.


2. Build Environment
--------------------

Required environment:

    Operating system: Linux x86-64
    Compiler: g++ with C++17 support
    Build tool: make

No third-party libraries are required.


3. Build Instructions
---------------------

Open a terminal in the submission directory and run:

    make

After compilation, the following executable will be generated:

    solver

To remove the generated executable, run:

    make clean


4. Execution Format
-------------------

Run the solver with an explicit input and output path:

    ./solver <input.csv> <output.cfg>

Example:

    ./solver "testcase/2026 ICCAD_case.case0.csv" "result/case0.cfg"

The input CSV filename should be surrounded by quotation marks when the
path or filename contains spaces.


5. Automatic Output Filename
----------------------------

The output argument may be omitted:

    ./solver <input.csv>

Example:

    ./solver "testcase/2026 ICCAD_case.case0.csv"

In this mode, the solver creates the CFG file beside the input file by
replacing the .csv extension with .cfg:

    testcase/2026 ICCAD_case.case0.cfg


6. Verification Mode
--------------------

For development and debugging, the internal validity report can be enabled:

    ./solver --verify <input.csv> <output.cfg>

Example:

    ./solver --verify "testcase/2026 ICCAD_case.case0.csv" "result/case0.cfg"

Verification mode prints additional format, placement, routing, feedthrough,
and channel-capacity information. Normal execution is quiet when successful.


7. Input Format
---------------

The input must be a Problem E testcase CSV containing:

    - block definitions
    - block area and fixed dimensions
    - soft-block aspect-ratio ranges
    - block type and edge-location constraints
    - port-edge constraints
    - feedthrough conversion data
    - maximum outline width and height
    - alpha value
    - on-chip connection matrix


8. Output Format
----------------

The generated .cfg file contains:

    - Outline
    - BLOCK section
    - CHANNEL section
    - PATH section

The solver performs an internal strict-validity check before accepting the
generated output.


9. Exit Codes
-------------

    0   Successful execution and valid CFG output
    1   Invalid command-line arguments
    2   Solver, placement, routing, or strict-validity failure

Check the exit code:

    echo $?

A successful run returns:

    0