!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Export and Import of a solid material
!
! The test reads the table [byTable] of toml/material.toml, writes the
! material to Export_test_1.h5 and reads it again. It checks the property
! E and the stress-strain model. The model has no name in the toml file, so
! only the class name in the HDF5 file tells which model to create
! (easifem/classes#1293).

PROGRAM main
USE AbstractSolidMechanicsModel_Class, ONLY: AbstractSolidMechanicsModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./Export_test_1.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(SolidMaterial_) :: obj, obj2, expected
TYPE(HDF5File_) :: hdf5

CALL e%SetQuietMode(math%yes)
CALL obj%ImportFromToml(tomlName="byTable", &
                        filename="./toml/material.toml")
CALL expected%ImportFromToml(tomlName="byTable", &
                             filename="./toml/material.toml")

CALL hdf5%Initiate(filename=filename, mode="NEW")
CALL hdf5%OPEN()
CALL obj%Export(hdf5=hdf5, group="/rubber")
CALL hdf5%DEALLOCATE()

CALL hdf5%Initiate(filename=filename, mode="READ")
CALL hdf5%OPEN()
CALL obj2%IMPORT(hdf5=hdf5, group="/rubber")
CALL hdf5%DEALLOCATE()

! Test 1: property
BLOCK
  TYPE(UserFunction_), POINTER :: ptr
  REAL(DFP) :: val, val2
  ptr => expected%GetMaterialPointer("E")
  CALL ptr%Get(val=val)
  ptr => obj2%GetMaterialPointer("E")
  CALL ptr%Get(val=val2)
  CALL OK(ABS(val - val2) .LT. tol, "property E")
  ptr => NULL()
END BLOCK

! Test 2: stress-strain model
BLOCK
  CLASS(AbstractSolidMechanicsModel_), POINTER :: ptr
  ptr => obj2%GetStressStrainModelPointer()
  CALL OK(ASSOCIATED(ptr), "stress-strain model: present")
  SELECT TYPE (ptr)
  TYPE IS (LinearElasticModel_)
    CALL OK(LEN(ptr%GetName()) .EQ. 0, "stress-strain model: no name")
    CALL OK(ptr%GetInputPropName(1_I4B) .EQ. "E" .AND. &
            ptr%GetInputPropName(2_I4B) .EQ. "nu", &
            "stress-strain model: names of the properties")
  CLASS DEFAULT
    CALL OK(math%no, "stress-strain model: type")
  END SELECT
END BLOCK

CALL obj%DEALLOCATE()
CALL obj2%DEALLOCATE()
CALL expected%DEALLOCATE()
END PROGRAM main
