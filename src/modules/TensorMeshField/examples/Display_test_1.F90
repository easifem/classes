!> author: Shion Shimizu
! date: 2026-12-23
! summary: Display a tensor field
!
! Display shows the parent field. Then it shows the tensor type, the
! Voigt form, the Voigt type and the number of rows, one per line. The
! output goes to a scratch file, and the test reads the values back.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEMesh_Class, ONLY: FEMesh_
USE GlobalData, ONLY: GeneralTensor
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: StressTypeVoigt
USE GlobalData, ONLY: VoigtFormPlaneStrainFull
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

CALL obj%Initiate(name="defGrad", mesh=amesh, nips=nips, &
                  tensorType=GeneralTensor, &
                  voigtForm=VoigtFormPlaneStrainFull, &
                  engine=engineopt%native_serial)

! Test 1: the values of the tensor type in the output
BLOCK
  INTEGER(I4B) :: unitNo

  OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", ACTION="READWRITE")
  CALL obj%Display(msg="defGrad: ", unitNo=unitNo)

  CALL OK(ValueAfter(unitNo, "tensorType:") .EQ. GeneralTensor, &
          "Display: tensor type")
  CALL OK(ValueAfter(unitNo, "voigtForm:") .EQ. VoigtFormPlaneStrainFull, &
          "Display: Voigt form")
  CALL OK(ValueAfter(unitNo, "voigtType:") .EQ. StressTypeVoigt, &
          "Display: Voigt type")
  CALL OK(ValueAfter(unitNo, "total components:") .EQ. 9, &
          "Display: number of rows")

  CLOSE (unitNo)
END BLOCK

! Test 2: Display to the screen
CALL obj%Display(msg="defGrad: ")
CALL OK(obj%IsInitiated(), "Display: to the screen")

CALL obj%DEALLOCATE()
CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()

CONTAINS

!> Integer after `label` in the first line of `unitNo` that holds
! `label`, or -999 if no line holds it

FUNCTION ValueAfter(unitNo, label) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: unitNo
  CHARACTER(*), INTENT(IN) :: label
  INTEGER(I4B) :: ans

  CHARACTER(256) :: aline, iomsg
  INTEGER(I4B) :: ios, k, val

  ans = -999
  REWIND (unitNo)
  read_loop: DO
    READ (unitNo, "(A)", IOSTAT=ios, IOMSG=iomsg) aline
    IF (ios .NE. 0) EXIT read_loop
    k = INDEX(aline, label)
    IF (k .EQ. 0) CYCLE read_loop
    READ (aline(k + LEN(label):), *, IOSTAT=ios, IOMSG=iomsg) val
    IF (ios .EQ. 0) ans = val
    EXIT read_loop
  END DO read_loop
END FUNCTION ValueAfter

END PROGRAM main
