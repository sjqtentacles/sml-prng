(* entry.sml -- runs every suite and exits with a status code. *)

fun runAllSuites () =
  ( Harness.reset ()
  ; StreamTests.run ()
  ; HelperTests.run ()
  ; EdgeTests.run ()
  ; Pcg32Tests.run ()
  ; MatrixTests.run ()
  ; StateTests.run ()
  ; FamilyTests.run ()
  ; Harness.run () )

fun main () =
  OS.Process.exit
    (if runAllSuites () then OS.Process.success else OS.Process.failure)
