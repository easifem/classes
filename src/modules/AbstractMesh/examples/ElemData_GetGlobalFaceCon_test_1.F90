!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Vertex numbers of the faces of an element in canonical order
!
! Elemdata_GetGlobalFaceCon returns one column per face. The column starts
! at the smallest vertex and does not depend on the element, so two
! elements that share a face get the same column.
!
! Local faces of the elements, from base:
!
! - Hexahedron8: [1,4,3,2], [5,6,7,8], [1,5,8,4], [2,3,7,6], [1,2,6,5],
!   [3,4,8,7]
! - Tetrahedron4: [1,3,2], [1,2,4], [1,4,3], [2,3,4]
! - Prism6: [1,3,2], [2,3,6,5], [1,2,5,4], [1,4,6,3], [4,5,6]

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE Elemdata_Class, ONLY: Elemdata_
  USE Elemdata_Class, ONLY: Elemdata_GetGlobalFaceCon
  USE Elemdata_Class, ONLY: Elemdata_Set
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: Hexahedron20, Hexahedron8
  USE GlobalData, ONLY: I4B
  USE GlobalData, ONLY: Line2, Prism6, Quadrangle4
  USE GlobalData, ONLY: Tetrahedron10, Tetrahedron4, Triangle6
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  INTEGER(I4B) :: con(4, 6), rot(4, 6), con2(4, 6), ii

  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  ! Test 1: quadrangle faces
  CALL Get(Hexahedron8, [1, 9, 10, 3, 5, 11, 12, 7], con, rot)
  CALL OK(ALL(con(:, 4) .EQ. [9, 10, 12, 11]), "hexahedron: face 4")
  CALL OK(ALL(con(:, 1) .EQ. [1, 3, 10, 9]), "hexahedron: face 1")
  CALL OK(ALL(con(:, 6) .EQ. [3, 7, 12, 10]), "hexahedron: face 6")
  CALL OK(ALL(rot(:, 6) .EQ. [3, 7, 12, 10]), "hexahedron: rotated face 6")
  CALL OK(ALL(con(:, 5) .EQ. [1, 5, 11, 9]), "hexahedron: face 5")
  CALL OK(ALL(rot(:, 5) .EQ. [1, 9, 11, 5]), "hexahedron: rotated face 5")

  ! Test 2: the neighbour on face 4, with other local numbers
  CALL Get(Hexahedron8, [12, 10, 30, 32, 11, 9, 31, 33], con2, rot)
  CALL OK(COUNT([(ALL(con2(:, ii) .EQ. con(:, 4)), ii=1, 6)]) .EQ. 1, &
          "hexahedron: same column for a shared face")

  ! Test 3: triangle faces, row 4 is zero
  CALL Get(Tetrahedron4, [40, 10, 30, 20], con, rot)
  CALL OK(ALL(con(:, 1) .EQ. [10, 30, 40, 0]), "tetrahedron: face 1")
  CALL OK(ALL(rot(:, 1) .EQ. [10, 40, 30, 0]), "tetrahedron: rotated face 1")
  CALL OK(ALL(con(:, 4) .EQ. [10, 20, 30, 0]), "tetrahedron: face 4")

  ! Test 4: triangle and quadrangle faces in one element
  CALL Get(Prism6, [6, 5, 4, 3, 2, 1], con, rot)
  CALL OK(ALL(con(:, 1) .EQ. [4, 5, 6, 0]), "prism: face 1")
  CALL OK(ALL(con(:, 2) .EQ. [1, 2, 5, 4]), "prism: face 2")
  CALL OK(ALL(con(:, 5) .EQ. [1, 2, 3, 0]), "prism: face 5")
  CALL OK(ALL(con(:, 6) .EQ. -1), "prism: column 6 is not changed")

  ! Test 5: higher order gives the faces of the linear element
  CALL Get(Tetrahedron4, [4, 1, 3, 2], con, rot)
  CALL Get(Tetrahedron10, [4, 1, 3, 2, (ii, ii=11, 16)], con2, rot)
  CALL OK(ALL(con .EQ. con2), "tetrahedron of order 2")
  CALL Get(Hexahedron8, [(9 - ii, ii=1, 8)], con, rot)
  CALL Get(Hexahedron20, [(9 - ii, ii=1, 8), (ii, ii=11, 22)], con2, rot)
  CALL OK(ALL(con .EQ. con2), "hexahedron of order 2")

  ! Test 6: surface and line elements
  CALL Get(Triangle6, [7, 9, 8, 21, 22, 23], con, rot)
  CALL OK(ALL(con(1:2, 1:3) .EQ. RESHAPE([7, 9, 8, 9, 7, 8], [2, 3])), &
          "triangle: sides")
  CALL OK(ALL(con(3:4, 1:3) .EQ. 0), "triangle: rows 3 and 4 are zero")
  CALL Get(Quadrangle4, [4, 3, 2, 1], con, rot)
  CALL OK(ALL(con(1:2, 4) .EQ. [1, 4]), "quadrangle: side 4")
  CALL Get(Line2, [8, 5], con, rot)
  CALL OK(ALL(con(:, 1:2) .EQ. RESHAPE([8, 0, 0, 0, 5, 0, 0, 0], [4, 2])), &
          "line: end points")

CONTAINS

!----------------------------------------------------------------------------
!                                                                       Get
!----------------------------------------------------------------------------

! Build an element and get its faces, with and without localFaceCon.

SUBROUTINE Get(name, nodes, con, rot)
  INTEGER(I4B), INTENT(IN) :: name
  !! element type
  INTEGER(I4B), INTENT(IN) :: nodes(:)
  !! global node numbers
  INTEGER(I4B), INTENT(OUT) :: con(4, 6), rot(4, 6)
  !! faces in canonical order, and rotated faces; unused columns are -1

  TYPE(Elemdata_) :: obj
  INTEGER(I4B) :: con0(4, 6)

  con = -1
  rot = -1
  con0 = -1
  CALL Elemdata_Set(obj=obj, globalNodes=nodes, name=name)
  CALL Elemdata_GetGlobalFaceCon(obj, con, rot)
  CALL Elemdata_GetGlobalFaceCon(obj, con0)
  CALL OK(ALL(con .EQ. con0), "same result without localFaceCon")
END SUBROUTINE Get

END PROGRAM main
