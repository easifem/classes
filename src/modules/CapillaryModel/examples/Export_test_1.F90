!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Export and Import of the capillary models
!
! The test writes a Gardner model, a van Genuchten-Mualem model and an
! empty model to Export_test_1.h5. GetCapillaryModelName gives the name of
! the class, CapillaryModelFactory creates the model from it, and Import
! reads the data.

PROGRAM main
USE AbstractCapillaryModel_Class, ONLY: AbstractCapillaryModel_
USE BaseType, ONLY: math => TypeMathOpt
USE CapillaryFactory, ONLY: CapillaryModelFactory
USE CapillaryFactory, ONLY: GetCapillaryModelName
USE ExceptionHandler_Class, ONLY: e
USE GardnerModel_Class, ONLY: GardnerModel_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE Test_Method, ONLY: OK
USE VanGenuchtenMualemModel_Class, ONLY: VanGenuchtenMualemModel_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./Export_test_1.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: p1(4) = [1.0_DFP, 2.0_DFP, 0.1_DFP, 0.9_DFP]
REAL(DFP), PARAMETER :: p2(5) = [2.0_DFP, 1.0_DFP, 0.1_DFP, 0.9_DFP, &
                                 0.5_DFP]
TYPE(HDF5File_) :: hdf5
TYPE(GardnerModel_) :: gardner, empty
TYPE(VanGenuchtenMualemModel_) :: van

CALL e%SetQuietMode(math%yes)
CALL gardner%Initiate(modelName="clay", params=p1, totalParameters=4_I4B)
CALL van%Initiate(modelName="sand", params=p2, totalParameters=5_I4B)

CALL hdf5%Initiate(filename=filename, mode="NEW")
CALL hdf5%OPEN()
CALL gardner%Export(hdf5=hdf5, group="/gardner")
CALL van%Export(hdf5=hdf5, group="/van")
CALL empty%Export(hdf5=hdf5, group="/empty")
CALL hdf5%DEALLOCATE()

CALL hdf5%Initiate(filename=filename, mode="READ")
CALL hdf5%OPEN()

! Test 1: Gardner model
CALL CheckModel(gardner, "/gardner", "clay", p1)

! Test 2: van Genuchten-Mualem model
CALL CheckModel(van, "/van", "sand", p2)

! Test 3: Import of an empty model replaces the old data
CALL gardner%IMPORT(hdf5=hdf5, group="/empty")
CALL OK(gardner%GetTotalParameters() .EQ. 0 .AND. &
        LEN_TRIM(gardner%name) .EQ. 0, "empty model")

CALL hdf5%DEALLOCATE()
CALL gardner%DEALLOCATE()
CALL van%DEALLOCATE()

CONTAINS

! Create a model of the class of obj, import it and check its data
SUBROUTINE CheckModel(obj, group, modelName, params)
  CLASS(AbstractCapillaryModel_), INTENT(IN) :: obj
  !! model that was exported
  CHARACTER(*), INTENT(IN) :: group
  !! group of the model in the file
  CHARACTER(*), INTENT(IN) :: modelName
  !! expected name
  REAL(DFP), INTENT(IN) :: params(:)
  !! expected parameters

  CLASS(AbstractCapillaryModel_), POINTER :: new
  REAL(DFP) :: found(20)
  INTEGER(I4B) :: tsize

  new => CapillaryModelFactory(GetCapillaryModelName(obj))
  CALL OK(SAME_TYPE_AS(new, obj), group//": type")
  CALL new%IMPORT(hdf5=hdf5, group=group)
  CALL new%GetParameters(ans=found, tsize=tsize)
  CALL OK(tsize .EQ. SIZE(params), group//": number of parameters")
  CALL OK(ALL(ABS(found(1:SIZE(params)) - params) .LT. tol), &
          group//": parameters")
  CALL OK(new%name .EQ. modelName, group//": name")
  CALL OK(ALL(new%paramNames(1:tsize) .EQ. obj%paramNames(1:tsize)), &
          group//": names of the parameters")
  CALL new%DEALLOCATE()
  DEALLOCATE (new)
END SUBROUTINE CheckModel

END PROGRAM main
