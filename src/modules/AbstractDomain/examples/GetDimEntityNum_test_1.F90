!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the dimension and the entity of an element
!
! GetDimEntityNum returns [dim, entityNum] of an element. dim is the
! dimension of the mesh that contains it, and entityNum is its
! entity. It returns [0, 0] if no mesh contains the element.
!
! The mesh very_small_quad4_mesh.h5 is the unit square: four
! Quadrangle4 elements (13 to 16) in surface entity 1, eight Line2
! elements (5 to 12) in four curve entities, and four Point elements
! (1 to 4) in four point entities.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = &
  "./meshdata/very_small_quad4_mesh.h5"
TYPE(HDF5File_) :: meshfile
TYPE(FEDomain_) :: obj

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

CALL meshfile%Initiate(filename=filename, mode="READ")
CALL meshfile%OPEN()
CALL obj%Initiate(hdf5=meshfile, group="")

! Test 1: a surface, a line and a point element
BLOCK
  CALL OK(ALL(obj%GetDimEntityNum(15_I4B) .EQ. [2, 1]), "element 15")
  CALL OK(ALL(obj%GetDimEntityNum(6_I4B) .EQ. [1, 1]), "element 6")
  CALL OK(ALL(obj%GetDimEntityNum(2_I4B) .EQ. [0, 2]), "element 2")
END BLOCK

! Test 2: an element that is not in the domain
BLOCK
  CALL OK(ALL(obj%GetDimEntityNum(17_I4B) .EQ. [0, 0]), "element 17")
END BLOCK

CALL obj%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
