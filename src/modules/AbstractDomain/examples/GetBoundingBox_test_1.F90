!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the bounding box of the domain or of a mesh
!
! Without dim, GetBoundingBox returns the box of all nodes of the
! domain. With dim, it returns the box of the nodes of the mesh of
! dimension dim.
!
! The mesh very_small_quad4_mesh.h5 is the unit square [0, 1] x [0, 1].
! Its point mesh has the four corner nodes.

PROGRAM main
USE BaseType, ONLY: BoundingBox_
USE BaseType, ONLY: math => TypeMathOpt
USE BoundingBox_Method, ONLY: OPERATOR(.Xmax.)
USE BoundingBox_Method, ONLY: OPERATOR(.Xmin.)
USE BoundingBox_Method, ONLY: OPERATOR(.Ymax.)
USE BoundingBox_Method, ONLY: OPERATOR(.Ymin.)
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = &
  "./meshdata/very_small_quad4_mesh.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
TYPE(HDF5File_) :: meshfile
TYPE(FEDomain_) :: obj

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

CALL meshfile%Initiate(filename=filename, mode="READ")
CALL meshfile%OPEN()
CALL obj%Initiate(hdf5=meshfile, group="")

! Test 1: box of all nodes of the domain
BLOCK
  TYPE(BoundingBox_) :: box
  box = obj%GetBoundingBox()
  CALL OK(ABS(.Xmin.box) .LT. tol, "Xmin")
  CALL OK(ABS((.Xmax.box) - 1.0_DFP) .LT. tol, "Xmax")
  CALL OK(ABS(.Ymin.box) .LT. tol, "Ymin")
  CALL OK(ABS((.Ymax.box) - 1.0_DFP) .LT. tol, "Ymax")
END BLOCK

! Test 2: box of the nodes of the curve and point meshes
BLOCK
  TYPE(BoundingBox_) :: box
  box = obj%GetBoundingBox(dim=1_I4B)
  CALL OK(ABS((.Xmax.box) - 1.0_DFP) .LT. tol, "Xmax of curve mesh")
  box = obj%GetBoundingBox(dim=0_I4B)
  CALL OK(ABS((.Ymax.box) - 1.0_DFP) .LT. tol, "Ymax of point mesh")
END BLOCK

CALL obj%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
