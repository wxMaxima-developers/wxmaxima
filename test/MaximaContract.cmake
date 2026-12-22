# Contract tests: what wxMaxima assumes about Maxima itself.
#
# wxMaxima depends on far more of Maxima than its documented interface:
# wxMathML.lisp calls Maxima's internal Lisp functions, replaces some of them
# (retrieve, mredef-check, $load), hooks its display through
# *alt-display2d*, and the C++ side recognises prompts, questions and error
# messages by the text Maxima prints. None of that is visible from Maxima's
# side, so Maxima's development can change any of it without knowing
# wxMaxima cares -- which happened with retrieve's new third argument
# (GH #2659) and with GCL's system() losing its shell on Ubuntu 26.04.
#
# Each test below pins one such assumption and says which part of wxMaxima
# relies on it, so that when one fails the question "what did we assume?"
# is already answered. They run on every CI build against the distribution's
# Maxima, and weekly against Maxima's development branch
# (.github/workflows/maxima_master.yml), which is where they are meant to
# turn red first. `ctest -L maxima_contract` runs only these.
#
# A test that needs a feature older Maxima versions don't have yet prints
# CONTRACT-SKIP, which ctest reports as skipped rather than passed.
#
# Most tests talk to Maxima without wxMathML.lisp loaded (RAW): they are
# about Maxima, and loading wxMathML.lisp would hide what it replaces.
#
# When adding an assumption to wxMathML.lisp or to the code reading Maxima's
# output, add it here too. When one of these fails against Maxima's master,
# the fix belongs in wxMaxima (if Maxima's change is intended) or in a
# Maxima bug report (if it isn't) -- never in loosening the test.

# wxm_add_maxima_contract_test(<name> RAW|WXMATHML <input> <regex> [TIMEOUT <s>])
#
# TIMEOUT (default 120 s) is ctest's limit. check-wxMathML.cmake kills
# Maxima itself 20 s earlier, so that the test fails with Maxima's output
# instead of being killed without any. Both limits must come from this one
# value: when only ctest's was raised (set_tests_properties ... TIMEOUT 300),
# the script still killed Maxima after 100 s, and draw_default_options failed
# on Ubuntu 26.04, where loading draw alone takes about 90 s (2026-12-10).
function(wxm_add_maxima_contract_test name mode input regex)
  cmake_parse_arguments(PARSE_ARGV 4 arg "" "TIMEOUT" "")
  if(NOT arg_TIMEOUT)
    set(arg_TIMEOUT 120)
  endif()
  math(EXPR maxima_timeout "${arg_TIMEOUT} - 20")
  set(dir "${CMAKE_CURRENT_BINARY_DIR}/maxima_contract_tests")
  file(WRITE "${dir}/${name}.mac" "${input}\n")
  file(WRITE "${dir}/${name}.regex" "${regex}")
  if(mode STREQUAL "RAW")
    set(raw ON)
  elseif(mode STREQUAL "WXMATHML")
    set(raw OFF)
  else()
    message(FATAL_ERROR "wxm_add_maxima_contract_test(${name}): mode must be RAW or WXMATHML, not ${mode}")
  endif()
  add_test(
    NAME maxima_contract_${name}
    COMMAND "${CMAKE_COMMAND}"
            "-DMAXIMA=${MAXIMA}"
            "-DWXMATHML_LISP=${CMAKE_SOURCE_DIR}/src/wxMathML.lisp"
            "-DRAW_MAXIMA=${raw}"
            -DMAXIMA_TIMEOUT=${maxima_timeout}
            "-DINPUT_FILE=${dir}/${name}.mac"
            "-DREGEX_FILE=${dir}/${name}.regex"
            -P "${CMAKE_CURRENT_SOURCE_DIR}/check-wxMathML.cmake")
  set_tests_properties(maxima_contract_${name} PROPERTIES
    LABELS maxima_contract
    SKIP_REGULAR_EXPRESSION "CONTRACT-SKIP"
    TIMEOUT ${arg_TIMEOUT})
endfunction()

# Maxima's internal Lisp functions wxMathML.lisp calls or replaces. A missing
# one would only show when the wxMathML.lisp code using it runs -- possibly
# only for one kind of output. The list was taken from every function
# wxMathML.lisp calls without defining it, minus Common Lisp's own; the
# output names the missing ones.
# ensure-readably-printable-string is only used (and only defined) on SBCL.
wxm_add_maxima_contract_test(lisp_functions RAW
  ":lisp (format t \"~&CONTRACT-MISSING-FUNCTIONS:[~{~(~a~)~^ ~}]~%\" (remove-if #'fboundp '(displa retrieve mread meval mfuncall merror mtell mstring nformat fpformat exploden implode stripdollar maybe-invert-string-case mredef-check $load $file_search mmminusp mplusp simplifya checkrat lbp getpid print-directories extract-indices define-symbol get-plot-option-string plot-temp-file maxima-substitute margs mapatom safe-mget safe-$get mget putprop maxima-getenv #+sbcl ensure-readably-printable-string defmfun defmspec defmvar defprop declare-top)))"
  "CONTRACT-MISSING-FUNCTIONS:\\[\\]")

# wxm::LispStringExpression() writes a line break in a string this way, since
# Maxima ends a :lisp command at the end of the line.
wxm_add_maxima_contract_test(lisp_string_with_line_break RAW
  ":lisp (format t \"length:~a~%\" (length (concatenate 'string \"a\\\"\" (string (code-char 10)) \"b\")))"
  "length:4")

# Maxima's variables wxMathML.lisp sets, binds or reports to wxMaxima (the
# directories end up in the configuration and the Troubleshooting dialog;
# *maxima-htmldir* is where wxMaxima looks for the manual).
# Not listed: Lisp's own `linel`, which wxMathML.lisp still binds next to
# $linel but which Maxima's master no longer has -- binding $linel is what
# matters there.
wxm_add_maxima_contract_test(lisp_variables RAW
  ":lisp (format t \"~&CONTRACT-MISSING-VARIABLES:[~{~(~a~)~^ ~}]~%\" (remove-if #'boundp '(*alt-display2d* *prompt-prefix* *prompt-suffix* *maxima-infodir* *maxima-htmldir* *maxima-sharedir* *maxima-demodir* *maxima-topdir* *autoconf-version* *autoconf-host* cl-user::*maxima-build-time* *variable-initial-values* $lmxchar $display2d $linel $maxima_tempdir $maxima_userdir $gnuplot_command $aliases $stringdisp $stardisp $lispdisp $noundisp)))"
  "CONTRACT-MISSING-VARIABLES:\\[\\]")

# wxMathML.lisp walks *variable-initial-values* with maphash.
wxm_add_maxima_contract_test(variable_initial_values_is_a_hash_table RAW
  ":lisp (format t \"~&CONTRACT-HASH:~a~%\" (hash-table-p *variable-initial-values*))"
  "CONTRACT-HASH:T")

# All of wxMaxima's maths output: Maxima calls the function in *alt-display2d*
# instead of its own 2D printer (mydispla), and binding it back to nil inside
# that function reaches the stock ASCII-art printer (wx-ascii-displa,
# set_display('ascii)).
wxm_add_maxima_contract_test(alt_display2d_hook RAW
  ":lisp (setq *alt-display2d* (lambda (x) (princ \"CONTRACT-ALTDISPLAY\") (let ((*alt-display2d* nil)) (displa x))))
x/y;"
  "CONTRACT-ALTDISPLAY.*\\(%o1\\)")

# wxMaxima finds prompts by the <PROMPT> tags wxMathML.lisp puts into
# *prompt-prefix*/*prompt-suffix*, and recognises an input prompt as "(%iN)"
# inside them (MaximaProtocol::IsNumberedInputPrompt()).
wxm_add_maxima_contract_test(prompt_affixes RAW
  ":lisp (setq *prompt-prefix* \"<P>\" *prompt-suffix* \"</P>\")
1;"
  "<P>\\(%i2\\) </P>")

# A question (asksign, an interactive read) is told apart from an input
# prompt only by not being "(%iN)": it must arrive inside the same prompt
# affixes, or wxMaxima never offers an answer field and the evaluation hangs.
wxm_add_maxima_contract_test(question_in_prompt RAW
  ":lisp (setq *prompt-prefix* \"<P>\" *prompt-suffix* \"</P>\")
asksign(x);
positive;"
  "<P>[^<%]+</P>.*\\(%o1\\) +pos")

# wxMathML.lisp wraps retrieve so a background job can't ask a question
# (*wx-in-async-job*); that only works if questions really go through it.
wxm_add_maxima_contract_test(questions_go_through_retrieve RAW
  ":lisp (let ((orig (symbol-function 'retrieve))) (setf (symbol-function 'retrieve) (lambda (&rest args) (princ \"CONTRACT-RETRIEVE\") (apply orig args))))
asksign(y);
positive;"
  "CONTRACT-RETRIEVE.*\\(%o1\\) +pos")

# Every configuration command wxMaxima sends is a :lisp-quiet form, because
# the evaluation queue advances one cell per prompt it sees: a command that
# printed a prompt of its own would silently drop a queued cell
# (m_configCommands, EvaluationQueue::RemoveFirst()).
wxm_add_maxima_contract_test(lisp_quiet_prints_no_prompt RAW
  ":lisp (setq *prompt-prefix* \"<P>\" *prompt-suffix* \"</P>\")
:lisp-quiet (princ \"CONTRACT-QUIET\")
1;"
  "CONTRACT-QUIET *\\(%o1\\) +1")

# wxMaxima evaluates Maxima statements from Lisp this way, e.g. to define
# the wxdirs struct without a prompt (see m_configCommands in AGENTS.md).
wxm_add_maxima_contract_test(mread_meval RAW
  ":lisp-quiet (with-input-from-string (wxst \"wxcontract: 42$\") (meval (caddr (mread wxst 0))))
wxcontract;"
  "\\(%o1\\) +42")

# Maxima's operator symbols, which wxMathML.lisp's wxxml-* functions are
# dispatched on. A renamed one would silently fall back to a generic
# function-call display. The output names the expressions whose operator
# changed, and to what.
wxm_add_maxima_contract_test(operator_symbols RAW
  ":lisp (format t \"~&CONTRACT-OPERATORS:[~{~a~^ ~}]~%\" (loop for (str op) in '((\"'sum(f(k),k,1,n);\" %sum) (\"'product(f(k),k,1,n);\" %product) (\"'lsum(f(i),i,L);\" %lsum) (\"'integrate(f(x),x);\" %integrate) (\"'limit(f(x),x,0);\" %limit) (\"'diff(f(x),x);\" %derivative) (\"'at(f(x),x=1);\" %at) (\"binomial(n,k);\" %binomial) (\"matrix([1,2]);\" $matrix) (\"if a then b else c;\" mcond) (\"x^y;\" mexpt) (\"a+b;\" mplus) (\"a*b;\" mtimes) (\"x=y;\" mequal) (\"[a];\" mlist) (\"a.b;\" mnctimes) (\"x!;\" mfactorial) (\"abs(x);\" mabs) (\"box(x);\" mbox) (\"pochhammer(x,n);\" $pochhammer) (\"lambda([x],x);\" lambda) (\"'(for i thru 3 do x);\" mdo) (\"'(for i in [1] do x);\" mdoin)) for e = (meval (caddr (mread (make-string-input-stream str) nil))) for actual = (if (consp e) (caar e) nil) unless (eq actual op) collect (format nil \"~a=>~(~a~)\" str actual)))"
  "CONTRACT-OPERATORS:\\[\\]")

# The C++ side styles output as an error by the text Maxima prints
# (MaximaResponseReader::ReadMiscText()), which also decides whether
# "abort on error" stops the evaluation queue.
wxm_add_maxima_contract_test(error_message RAW
  "error(\"contract\");"
  "-- an error\\.")
wxm_add_maxima_contract_test(lisp_error_message RAW
  "?car(1);"
  "Maxima encountered a Lisp error")

# GH #289: wxMaxima marks where in a cell a syntax error is by finding
# Maxima's echo of the line it was reading: the message, then the echo, then
# a line with a caret (wxm::SyntaxErrorEcho()). Here those lines are joined
# by spaces.
wxm_add_maxima_contract_test(syntax_error_echo RAW
  "1+;"
  "incorrect syntax:.* 1\\+; +\\^")

# Help in the sidebar or the browser: with output_format_for_help set to
# frontend, describe() hands the matching topics to display-frontend-topics,
# which wxMathML.lisp defines and which reads the topic name as
# (first (second topic)). Maxima 5.46 has no frontend format yet.
wxm_add_maxima_contract_test(describe_calls_frontend WXMATHML
  ":lisp (unless (fboundp 'set-output-format-for-help) (princ \"CONTRACT-SKIP\"))
output_format_for_help: frontend$
describe(\"integrate\");"
  "<html-manual-keywords><keyword>integrate</keyword>")

# SVG plots: plot2d takes a whole gnuplot terminal string, size included, as
# gnuplot_term (wxplot-gnuplot-term), since gnuplot's svg terminal forgets
# options set earlier. Needs gnuplot. The file is deleted first so an old one
# can't pass the test, and polled for, since gnuplot may still be writing it
# when plot2d returns.
wxm_add_maxima_contract_test(gnuplot_term_string RAW
  "wxcontract_svg: sconcat(maxima_tempdir,\"/wxcontract.svg\")$
:lisp-quiet (when (probe-file $wxcontract_svg) (delete-file $wxcontract_svg))
plot2d(x,[x,0,1],[gnuplot_term,\"svg size 321,123\"],[gnuplot_out_file,wxcontract_svg])$
:lisp (format t \"~&CONTRACT-SVG:~a~%\" (loop repeat 100 for text = (and (probe-file $wxcontract_svg) (with-open-file (s $wxcontract_svg) (let ((str (make-string (file-length s)))) (subseq str 0 (read-sequence str s))))) when (and text (search \"</svg>\" text)) return (subseq text 0 (min 600 (length text))) do (sleep 0.1)))"
  "CONTRACT-SVG:.*width=\"321\" height=\"123\"")

# wx-draw-defaults merges wxMaxima's draw defaults into the list
# set_draw_defaults() keeps, which is draw's *user-gr-default-options*.
wxm_add_maxima_contract_test(draw_default_options RAW
  "load(draw)$
set_draw_defaults(color=red)$
:lisp (format t \"~&CONTRACT-DRAW-DEFAULTS:~(~a~)~%\" (mapcar #'cadr *user-gr-default-options*))"
  "CONTRACT-DRAW-DEFAULTS:\\(\\$color\\)"
  TIMEOUT 300)
# Loading draw alone takes 90 s with GCL 2.7 (Ubuntu 26.04's Maxima 5.49,
# compile_latest_and_test: 89 s on main, 2026-12-01) and went over 120 s while
# other tests ran in parallel (PR #2702). The assertion is unchanged; only the
# time it may take is.
