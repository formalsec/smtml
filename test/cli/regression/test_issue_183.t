Test solver not installed error message:
  $ smtml run --solver colibri2 - <<EOF > _output 2>&1
  > (let-const x int)
  > (assert (= x 1))
  > (check-sat)
  > EOF
  [1]
  $ sed 's/^Exception log successfully written to: .*/Exception log successfully written to: <log>/' _output
  smtml: [ERROR] -: The Colibri2 solver is not installed. Install it with `opam install colibri2` and rebuild smtml. Installing the solver with your system package manager is not enough.
  Exception log successfully written to: <log>
