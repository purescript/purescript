* Skip an instance in a chain if it could only match with an infinite type

  For example, the compiler now solves `C a (N a)` with the second instance
  here. The first instance would need `a` to be equal to `N a`, so it can never
  match. Before, the compiler reported that it partially overlaps the
  constraint.

  ```purs
  class C a b
  instance C (N a) (N a)
  else instance C a (N a)
  ```
