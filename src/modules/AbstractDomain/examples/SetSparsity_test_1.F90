!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the sparsity pattern of a matrix from a domain
!
! SetSparsity sets the sparsity pattern of a matrix from the mesh of
! dimension nsd. Two nodes are connected if an element contains both.
!
! The mesh very_small_quad4_mesh.h5 is the unit square with nine
! nodes and four Quadrangle4 elements. Each corner node has four
! neighbours (itself included), each mid-side node six, and the
! centre node nine, so the matrix has 4 * 4 + 4 * 6 + 9 = 49
! nonzeros.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: DOF_
USE BaseType, ONLY: math => TypeMathOpt
USE CSRMatrix_Method, ONLY: CSRMatrixInitiate => Initiate
USE CSRMatrix_Method, ONLY: GetNNZ
USE DOF_Method, ONLY: DOFInitiate => Initiate
USE DOF_Method, ONLY: DOFSize => Size
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: NODES_FMT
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

! Test 1: one scalar unknown per node
BLOCK
  TYPE(DOF_) :: dofobj
  TYPE(CSRMatrix_) :: mat
  CALL DOFInitiate(obj=dofobj, tNodes=[obj%GetTotalNodes()], &
                   names=["K"], spacecompo=[1_I4B], &
                   timecompo=[1_I4B], storagefmt=NODES_FMT)
  CALL CSRMatrixInitiate(obj=mat, ncol=DOFSize(dofobj), &
                         nrow=DOFSize(dofobj), idof=dofobj, &
                         jdof=dofobj)
  CALL obj%SetSparsity(mat=mat)
  CALL OK(GetNNZ(mat) .EQ. 49_I4B, "number of nonzeros")
END BLOCK

CALL obj%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
