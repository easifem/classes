!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import a vector of Gmsh points from a toml file
!
! GmshPointImportFromToml reads the array of tables [[points]] of
! toml/GmshPoint_test.toml. It allocates the vector and each pointer
! when they are not allocated. A missing key gives a vector of size 0.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GmshPoint_Class, ONLY: GmshPointImportFromToml
USE GmshPoint_Class, ONLY: GmshPointPointer_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./toml/GmshPoint_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: three points are read in order
BLOCK
  TYPE(GmshPointPointer_), ALLOCATABLE :: points(:)
  INTEGER(I4B) :: ii
  LOGICAL :: isok
  CALL GmshPointImportFromToml(obj=points, tomlName="points", &
                               filename=filename)
  CALL OK(SIZE(points) .EQ. 3, "size")
  isok = .TRUE.
  DO ii = 1, SIZE(points)
    isok = isok .AND. ASSOCIATED(points(ii)%ptr)
  END DO
  CALL OK(isok, "all pointers associated")
  CALL OK(points(1)%ptr%GetIndx() .EQ. 1, "point 1: id")
  CALL OK(points(3)%ptr%GetIndx() .EQ. 3, "point 3: id")
  CALL OK(ABS(points(2)%ptr%GetX() - 1.0_DFP) .LT. tol, "point 2: x")
  CALL OK(ABS(points(3)%ptr%GetY() - 1.0_DFP) .LT. tol, "point 3: y")
  CALL OK(ABS(points(3)%ptr%GetMeshSize() - 0.25_DFP) .LT. tol, &
          "point 3: meshSize")
  CALL FreePoints(points)
END BLOCK

! Test 2: a missing key gives an empty vector
BLOCK
  TYPE(GmshPointPointer_), ALLOCATABLE :: points(:)
  CALL GmshPointImportFromToml(obj=points, tomlName="noSuchKey", &
                               filename=filename)
  CALL OK(ALLOCATED(points), "missing key: allocated")
  CALL OK(SIZE(points) .EQ. 0, "missing key: size 0")
END BLOCK

CONTAINS

! Deallocate the points and the vector
SUBROUTINE FreePoints(points)
  TYPE(GmshPointPointer_), ALLOCATABLE, INTENT(INOUT) :: points(:)
  INTEGER(I4B) :: ii
  DO ii = 1, SIZE(points)
    IF (ASSOCIATED(points(ii)%ptr)) DEALLOCATE (points(ii)%ptr)
  END DO
  DEALLOCATE (points)
END SUBROUTINE FreePoints

END PROGRAM main
