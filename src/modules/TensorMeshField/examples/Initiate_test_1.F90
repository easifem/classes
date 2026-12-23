!> author: Shion Shimizu
! date: 2026-12-23
! summary: Initiate a field of symmetric tensors
!
! Every element has 3 quadrature points. The field stores the tensor
! type, the Voigt form and the default Voigt type. The parent field is
! a vector field at the quadrature points that varies in space. Each
! block has the shape [6, 3], and all values are zero.

PROGRAM main
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEMesh_Class, ONLY: FEMesh_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: StressTypeVoigt
USE GlobalData, ONLY: SymTensor
USE GlobalData, ONLY: VoigtFormPlaneStrain
USE HDF5File_Class, ONLY: HDF5File_
USE TensorMeshField_Class, ONLY: TensorMeshField_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_tri3_mesh.h5"
INTEGER(I4B), PARAMETER :: nsd = 2, nq = 3

TYPE(HDF5File_) :: meshfile
TYPE(FEMesh_), TARGET :: amesh
TYPE(TensorMeshField_) :: obj
INTEGER(I4B), ALLOCATABLE :: nips(:)
INTEGER(I4B) :: telements

CALL e%SetQuietMode(math%yes)
CALL meshfile%Initiate(fileName=filename, MODE="READ")
CALL meshfile%OPEN()
CALL amesh%Initiate(hdf5=meshfile, dim=nsd)
telements = amesh%GetTotalElements()
ALLOCATE (nips(telements))
nips = nq

CALL obj%Initiate(name="stress", mesh=amesh, nips=nips, &
                  tensorType=SymTensor, voigtForm=VoigtFormPlaneStrain, &
                  engine=engineopt%native_serial)

! Test 1: tensor type, Voigt form and the default Voigt type
CALL OK(obj%GetTensorType() .EQ. SymTensor .AND. &
        obj%GetVoigtForm() .EQ. VoigtFormPlaneStrain .AND. &
        obj%GetVoigtType() .EQ. StressTypeVoigt, &
        "Initiate: tensor type, Voigt form, default Voigt type")
CALL OK(obj%GetTotalComponents() .EQ. 6, "Initiate: 6 rows")

! Test 2: the parent field
CALL OK(obj%IsInitiated() .AND. obj%GetTotalElements() .EQ. telements, &
        "Initiate: one block per element")
CALL OK(obj%GetDefineOn() .EQ. fevaropt%quadrature .AND. &
        obj%GetRank() .EQ. fevaropt%vector .AND. &
        obj%GetVarType() .EQ. fevaropt%space, &
        "Initiate: vector field at the quadrature points, space")

! Test 3: the blocks have the shape [6, nq] and zero values
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :)
  INTEGER(I4B) :: s(fevaropt%maxRank), ssize, nrow, ncol, n

  CALL obj%GetShape(globalElement=telements, islocal=math%yes, ans=s, &
                    tsize=ssize)
  CALL OK(ssize .EQ. 2 .AND. s(1) .EQ. 6 .AND. s(2) .EQ. nq, &
          "Initiate: block shape [6, nips]")

  ALLOCATE (ans(6, nq, telements))
  ans = math%minus_one
  CALL obj%GetElementValue_(ans=ans, nrow=nrow, ncol=ncol, n=n)
  CALL OK(n .EQ. telements .AND. nrow .EQ. 6 .AND. ncol .EQ. nq, &
          "Initiate: n, nrow, ncol of all blocks")
  CALL OK(ALL(ans .EQ. math%zero), "Initiate: all values are zero")
END BLOCK

CALL obj%DEALLOCATE()
CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
