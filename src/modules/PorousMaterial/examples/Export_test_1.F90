!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Export and Import of a porous material
!
! The test reads the table [porous] of PorousMaterial.toml, writes the
! material to Export_test_1.h5 and reads it into a material that already
! has other models. It checks the property massDensity, the stress-strain
! model (easifem/classes#1293) and the capillary model
! (easifem/classes#1292). A material without models stays without models.

PROGRAM main
USE AbstractCapillaryModel_Class, ONLY: AbstractCapillaryModel_
USE AbstractSolidMechanicsModel_Class, ONLY: AbstractSolidMechanicsModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE LinearPoroElasticModel_Class, ONLY: LinearPoroElasticModel_
USE PorousMaterial_Class, ONLY: PorousMaterial_
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
USE VanGenuchtenMualemModel_Class, ONLY: VanGenuchtenMualemModel_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./Export_test_1.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: params(5) = [2.0_DFP, 1.0_DFP, 0.1_DFP, &
                                     0.9_DFP, 0.5_DFP]
TYPE(PorousMaterial_) :: obj, obj2, plain, plain2
TYPE(HDF5File_) :: hdf5

CALL e%SetQuietMode(math%yes)
CALL obj%ImportFromToml(tomlName="porous", &
                        filename="./PorousMaterial.toml")
CALL plain%Initiate(name="plain")

CALL hdf5%Initiate(filename=filename, mode="NEW")
CALL hdf5%OPEN()
CALL obj%Export(hdf5=hdf5, group="/porous")
CALL plain%Export(hdf5=hdf5, group="/plain")
CALL hdf5%DEALLOCATE()

! both materials have old models, which Import must free
CALL obj2%Initiate(name="old", stressStrainModel="LinearPoroElasticModel", &
                   capillaryModel="Gardner")
CALL plain2%Initiate(name="old", capillaryModel="Gardner", &
                     stressStrainModel="LinearPoroElasticModel")

CALL hdf5%Initiate(filename=filename, mode="READ")
CALL hdf5%OPEN()
CALL obj2%IMPORT(hdf5=hdf5, group="/porous")
CALL plain2%IMPORT(hdf5=hdf5, group="/plain")
CALL hdf5%DEALLOCATE()

! Test 1: property
BLOCK
  TYPE(UserFunction_), POINTER :: ptr
  REAL(DFP) :: val
  CALL OK(obj2%IsMaterialPresent("massDensity"), "massDensity: present")
  ptr => obj2%GetMaterialPointer("massDensity")
  CALL ptr%Get(val=val)
  CALL OK(ABS(val - 2.0_DFP) .LT. tol, "massDensity: 2")
  ptr => NULL()
END BLOCK

! Test 2: stress-strain model
BLOCK
  CLASS(AbstractSolidMechanicsModel_), POINTER :: ptr
  ptr => obj2%GetStressStrainModelPointer()
  CALL OK(ASSOCIATED(ptr), "stress-strain model: present")
  SELECT TYPE (ptr)
  TYPE IS (LinearPoroElasticModel_)
    CALL OK(ptr%GetInputPropName(1_I4B) .EQ. "E" .AND. &
            ptr%GetInputPropName(2_I4B) .EQ. "nu", &
            "stress-strain model: names of the properties")
  CLASS DEFAULT
    CALL OK(math%no, "stress-strain model: type")
  END SELECT
END BLOCK

! Test 3: capillary model
BLOCK
  CLASS(AbstractCapillaryModel_), POINTER :: ptr
  REAL(DFP) :: found(20)
  INTEGER(I4B) :: tsize
  CALL OK(obj2%IsCapillaryModelAssociated(), "capillary model: present")
  ptr => obj2%GetCapillaryModelPointer()
  SELECT TYPE (ptr)
  TYPE IS (VanGenuchtenMualemModel_)
    CALL ptr%GetParameters(ans=found, tsize=tsize)
    CALL OK(tsize .EQ. 5, "capillary model: number of parameters")
    CALL OK(ALL(ABS(found(1:5) - params) .LT. tol), &
            "capillary model: parameters")
  CLASS DEFAULT
    CALL OK(math%no, "capillary model: type")
  END SELECT
END BLOCK

! Test 4: a material without models
CALL OK(.NOT. plain2%IsCapillaryModelAssociated() .AND. &
        .NOT. ASSOCIATED(plain2%GetStressStrainModelPointer()), &
        "no models in the file: no models")

CALL obj%DEALLOCATE()
CALL obj2%DEALLOCATE()
CALL plain%DEALLOCATE()
CALL plain2%DEALLOCATE()
END PROGRAM main
