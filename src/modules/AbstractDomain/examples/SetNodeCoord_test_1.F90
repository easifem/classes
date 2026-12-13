!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the node coordinates of the domain
!
! SetNodeCoord sets the node coordinates of the domain. With
! addContribution it adds scale * nodeCoord to them. nodeCoord must
! have the shape of the stored coordinates; the test copies them with
! GetNodeCoordPointer.
!
! The mesh very_small_quad4_mesh.h5 is the unit square with nine
! nodes. Node 4 is at (1, 1).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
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
REAL(DFP), ALLOCATABLE :: xij(:, :)

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

CALL meshfile%Initiate(filename=filename, mode="READ")
CALL meshfile%OPEN()
CALL obj%Initiate(hdf5=meshfile, group="")

! copy of the stored node coordinates
BLOCK
  REAL(DFP), POINTER :: ptr(:, :)
  ptr => obj%GetNodeCoordPointer()
  xij = ptr
  ptr => NULL()
END BLOCK

! Test 1: add 2 * nodeCoord
BLOCK
  REAL(DFP) :: x(3)
  INTEGER(I4B) :: tsize
  CALL obj%SetNodeCoord(nodeCoord=xij, scale=2.0_DFP, &
                        addContribution=math%yes)
  CALL obj%GetNodeCoord(nodeCoord=x, tsize=tsize, globalNode=4_I4B)
  CALL OK(ALL(ABS(x(1:2) - 3.0_DFP) .LT. tol), "add")
END BLOCK

! Test 2: set nodeCoord
BLOCK
  REAL(DFP) :: x(3)
  INTEGER(I4B) :: tsize
  CALL obj%SetNodeCoord(nodeCoord=xij)
  CALL obj%GetNodeCoord(nodeCoord=x, tsize=tsize, globalNode=4_I4B)
  CALL OK(ALL(ABS(x(1:2) - 1.0_DFP) .LT. tol), "set")
END BLOCK

CALL obj%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
