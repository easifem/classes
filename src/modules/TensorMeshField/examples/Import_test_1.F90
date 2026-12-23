!> author: Shion Shimizu
! date: 2026-12-23
! summary: Import a tensor field from a HDF5 file
!
! The test exports a field of general tensors and imports it into a new
! field. The new field has the tensor type, the Voigt form and the Voigt
! type of the original. It also has the same active rows and values.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEMesh_Class, ONLY: FEMesh_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: GeneralTensor
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: StressTypeVoigt
USE GlobalData, ONLY: VoigtFormPlaneStrainFull
USE HDF5File_Class, ONLY: HDF5File_
USE TensorMeshField_Class, ONLY: TensorMeshField_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_tri3_mesh.h5"
CHARACTER(*), PARAMETER :: outfile = "./Import_test_1.h5"
INTEGER(I4B), PARAMETER :: nsd = 2, nq = 3

TYPE(HDF5File_) :: meshfile, hdf5
TYPE(FEMesh_), TARGET :: amesh
TYPE(TensorMeshField_) :: obj, obj2
INTEGER(I4B), ALLOCATABLE :: nips(:)
INTEGER(I4B) :: telements, iel

CALL e%SetQuietMode(math%yes)
CALL meshfile%Initiate(fileName=filename, MODE="READ")
CALL meshfile%OPEN()
CALL amesh%Initiate(hdf5=meshfile, dim=nsd)
telements = amesh%GetTotalElements()
ALLOCATE (nips(telements))
nips = nq

CALL obj%Initiate(name="defGrad", mesh=amesh, nips=nips, &
                  tensorType=GeneralTensor, &
                  voigtForm=VoigtFormPlaneStrainFull, &
                  engine=engineopt%native_serial)
DO iel = 1, telements
  CALL obj%SetElementTensor(globalElement=iel, islocal=math%yes, &
                            val=Values(iel))
END DO

CALL hdf5%Initiate(filename=outfile, mode="NEW")
CALL hdf5%OPEN()
CALL obj%Export(hdf5=hdf5, group="/defGrad")
CALL hdf5%DEALLOCATE()

CALL hdf5%Initiate(filename=outfile, mode="READ")
CALL hdf5%OPEN()
CALL obj2%IMPORT(hdf5=hdf5, group="/defGrad", mesh=amesh)
CALL hdf5%DEALLOCATE()

! Test 1: the tensor type, the Voigt form and the Voigt type
CALL OK(obj2%GetTensorType() .EQ. GeneralTensor .AND. &
        obj2%GetVoigtForm() .EQ. VoigtFormPlaneStrainFull .AND. &
        obj2%GetVoigtType() .EQ. StressTypeVoigt .AND. &
        obj2%GetTotalComponents() .EQ. 9, &
        "IMPORT: tensor type, Voigt form, Voigt type, rows")

! Test 2: the active rows
BLOCK
  INTEGER(I4B) :: a(9), b(9), na, nb

  CALL obj%GetActiveComponents_(ans=a, tsize=na)
  CALL obj2%GetActiveComponents_(ans=b, tsize=nb)
  CALL OK(na .EQ. nb .AND. ALL(a(1:na) .EQ. b(1:nb)), &
          "IMPORT: active rows")
END BLOCK

! Test 3: the values
BLOCK
  REAL(DFP), ALLOCATABLE :: a(:, :, :), b(:, :, :)
  INTEGER(I4B) :: nrow, ncol, n

  ALLOCATE (a(9, nq, telements), b(9, nq, telements))
  CALL obj%GetElementValue_(ans=a, nrow=nrow, ncol=ncol, n=n)
  CALL obj2%GetElementValue_(ans=b, nrow=nrow, ncol=ncol, n=n)
  CALL OK(n .EQ. telements .AND. ALL(a .EQ. b) .AND. &
          ANY(a .NE. math%zero), "IMPORT: values")
END BLOCK

CALL obj2%DEALLOCATE()
CALL obj%DEALLOCATE()
CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()

CONTAINS

!> Tensors of element elem: 100 elem + k at entry k

PURE FUNCTION Values(elem) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: elem
  REAL(DFP) :: ans(9, nq)

  INTEGER(I4B) :: k

  ans = RESHAPE([(REAL(100 * elem + k, DFP), k=1, 9 * nq)], [9, nq])
END FUNCTION Values

END PROGRAM main
