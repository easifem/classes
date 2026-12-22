!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Export and Import of a solid material with a plastic model
!
! The test reads the table [byName] of toml/material.toml, a steel with a
! von Mises model. It writes the material to Export_test_2.h5 and reads it
! again. It checks the property sy, the type and the name of the model,
! the names of its properties and its elastic model.

PROGRAM main
USE AbstractSolidMechanicsModel_Class, ONLY: AbstractSolidMechanicsModel_
USE AdditiveVonMisesModel_Class, ONLY: AdditiveVonMisesModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./Export_test_2.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(SolidMaterial_) :: obj, obj2
TYPE(HDF5File_) :: hdf5

CALL e%SetQuietMode(math%yes)
CALL obj%ImportFromToml(tomlName="byName", &
                        filename="./toml/material.toml")

CALL hdf5%Initiate(filename=filename, mode="NEW")
CALL hdf5%OPEN()
CALL obj%Export(hdf5=hdf5, group="/steel")
CALL hdf5%DEALLOCATE()

CALL hdf5%Initiate(filename=filename, mode="READ")
CALL hdf5%OPEN()
CALL obj2%IMPORT(hdf5=hdf5, group="/steel")
CALL hdf5%DEALLOCATE()

! Test 1: property
BLOCK
  TYPE(UserFunction_), POINTER :: ptr
  REAL(DFP) :: val
  ptr => obj2%GetMaterialPointer("sy")
  CALL ptr%Get(val=val)
  CALL OK(ABS(val - 0.25_DFP) .LT. tol, "property sy")
  ptr => NULL()
END BLOCK

! Test 2: stress-strain model
BLOCK
  CLASS(AbstractSolidMechanicsModel_), POINTER :: ptr, ptr0
  INTEGER(I4B) :: ii
  LOGICAL(LGT) :: isok
  ptr0 => obj%GetStressStrainModelPointer()
  ptr => obj2%GetStressStrainModelPointer()
  CALL OK(ASSOCIATED(ptr), "stress-strain model: present")
  SELECT TYPE (ptr)
  TYPE IS (AdditiveVonMisesModel_)
    CALL OK(ptr%GetName() .EQ. ptr0%GetName(), "stress-strain model: name")
    CALL OK(ptr%UsesElasticModel() .AND. &
            ptr%GetElasticPropsSize() .EQ. 2_I4B, &
            "stress-strain model: elastic model")
    SELECT TYPE (ptr0)
    TYPE IS (AdditiveVonMisesModel_)
      isok = ptr%GetTotalInputs() .EQ. ptr0%GetTotalInputs()
      DO ii = 1, ptr0%GetTotalInputs()
        isok = isok .AND. &
               ptr%GetInputPropName(ii) .EQ. ptr0%GetInputPropName(ii)
      END DO
      CALL OK(isok, "stress-strain model: names of the properties")
    END SELECT
  CLASS DEFAULT
    CALL OK(math%no, "stress-strain model: type")
  END SELECT
  ptr => NULL()
  ptr0 => NULL()
END BLOCK

CALL obj%DEALLOCATE()
CALL obj2%DEALLOCATE()
END PROGRAM main
