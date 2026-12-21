!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the sparsity pattern of a matrix from a list of domains
!
! AbstractDomainSetSparsity takes one domain per physical variable.
! With one domain it gives the same pattern as SetSparsity of that
! domain.
!
! The mesh very_small_quad4_mesh.h5 is the unit square with nine
! nodes and four Quadrangle4 elements. The matrix has
! 4 * 4 + 4 * 6 + 9 = 49 nonzeros.

PROGRAM main
USE AbstractDomain_Class, ONLY: AbstractDomainPointer_
USE AbstractDomain_Class, ONLY: AbstractDomainSetSparsity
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
USE GlobalData, ONLY: DOF_FMT
USE HDF5File_Class, ONLY: HDF5File_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = &
  "./meshdata/very_small_quad4_mesh.h5"
TYPE(HDF5File_) :: meshfile
TYPE(FEDomain_), TARGET :: obj

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

CALL meshfile%Initiate(filename=filename, mode="READ")
CALL meshfile%OPEN()
CALL obj%Initiate(hdf5=meshfile, group="")

! Test 1: one domain, one scalar unknown per node
BLOCK
  TYPE(DOF_) :: dofobj
  TYPE(CSRMatrix_) :: mat
  TYPE(AbstractDomainPointer_) :: domains(1)
  CALL DOFInitiate(obj=dofobj, tNodes=[obj%GetTotalNodes()], &
                   names=["K"], spacecompo=[1_I4B], &
                   timecompo=[1_I4B], storagefmt=DOF_FMT)
  CALL CSRMatrixInitiate(obj=mat, ncol=DOFSize(dofobj), &
                         nrow=DOFSize(dofobj), idof=dofobj, &
                         jdof=dofobj)
  domains(1)%ptr => obj
  CALL AbstractDomainSetSparsity(domains=domains, mat=mat)
  CALL OK(GetNNZ(mat) .EQ. 49_I4B, "number of nonzeros")
  domains(1)%ptr => NULL()
END BLOCK

! Test 2: a RECTANGLE matrix takes the rows and the columns from two domains
BLOCK
  TYPE(DOF_) :: dofobj
  TYPE(CSRMatrix_) :: mat
  TYPE(AbstractDomainPointer_) :: domains(2)
  CALL DOFInitiate(obj=dofobj, tNodes=[obj%GetTotalNodes()], &
                   names=["K"], spacecompo=[1_I4B], &
                   timecompo=[1_I4B], storagefmt=DOF_FMT)
  CALL CSRMatrixInitiate(obj=mat, ncol=DOFSize(dofobj), &
                         nrow=DOFSize(dofobj), idof=dofobj, &
                         jdof=dofobj, matrixProp="RECTANGLE")
  domains(1)%ptr => obj
  domains(2)%ptr => obj
  CALL AbstractDomainSetSparsity(domains=domains, mat=mat)
  CALL OK(GetNNZ(mat) .EQ. 49_I4B, "RECTANGLE: number of nonzeros")
  domains(1)%ptr => NULL()
  domains(2)%ptr => NULL()
END BLOCK

CALL obj%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
