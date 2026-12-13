!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the number of elements of a mesh or of an entity
!
! GetTotalElements returns the number of elements of the mesh of
! dimension dim (default nsd). With entityNum it counts the elements
! of one entity. The operator .tElements. calls GetTotalElements.
!
! The mesh very_small_quad4_mesh.h5 is the unit square: one surface
! entity with four Quadrangle4 elements, four curve entities with
! eight Line2 elements, and four point entities.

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

! Test 1: elements of each mesh
BLOCK
  CALL OK(obj%GetTotalElements() .EQ. 4_I4B, "nsd mesh")
  CALL OK(obj%GetTotalElements(dim=1_I4B) .EQ. 8_I4B, "curve mesh")
  CALL OK(obj%GetTotalElements(dim=0_I4B) .EQ. 4_I4B, "point mesh")
END BLOCK

! Test 2: elements of one entity
BLOCK
  CALL OK(obj%GetTotalElements(dim=2_I4B, entityNum=1_I4B) .EQ. &
          4_I4B, "surface entity 1")
END BLOCK

! Test 3: the operator .tElements.
BLOCK
  CALL OK((.tElements.obj) .EQ. 4_I4B, ".tElements. obj")
  CALL OK((obj.tElements.1_I4B) .EQ. 8_I4B, "obj .tElements. dim")
  CALL OK((obj.tElements.[2_I4B, 1_I4B]) .EQ. 4_I4B, &
          "obj .tElements. [dim, entityNum]")
END BLOCK

CALL obj%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
