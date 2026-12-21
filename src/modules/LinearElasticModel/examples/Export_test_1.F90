!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Export and Import of the linear elastic model
!
! The test writes three models to Export_test_1.h5 and reads them again:
!
! - an isotropic model with a name, parameters, names of properties and
!   the plane strain flag,
! - a transversely isotropic poroelastic model, which inherits the
!   methods; it is read into a model with other data,
! - an empty model.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE LinearPoroElasticModel_Class, ONLY: LinearPoroElasticModel_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./Export_test_1.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: props(5) = [2.0_DFP, 1.0_DFP, 0.2_DFP, 0.1_DFP, &
                                    0.4_DFP]
TYPE(HDF5File_) :: hdf5
TYPE(LinearElasticModel_) :: iso, iso2, empty, empty2
TYPE(LinearPoroElasticModel_) :: trans, trans2
REAL(DFP) :: found(21), expected(21)
INTEGER(I4B) :: tsize, tsize2
LOGICAL(LGT) :: isok

CALL e%SetQuietMode(math%yes)

CALL iso%SetName("sandstone")
CALL iso%SetElasticParam(youngsModulus=2.6_DFP, poissonRatio=0.3_DFP)
CALL iso%SetInputPropName(indx=1_I4B, name="E")
CALL iso%SetInputPropName(indx=2_I4B, name="nu")
CALL iso%SetPlaneStrain(math%yes)

CALL trans%SetElasticityType( &
  elasticityType=TypeElasticityOpt%transIsotropic, symmetryAxis=3_I4B)
CALL trans%SetDefaultProps(props=props)
CALL trans%SetPlaneStress(math%yes)

CALL hdf5%Initiate(filename=filename, mode="NEW")
CALL hdf5%OPEN()
CALL iso%Export(hdf5=hdf5, group="/iso")
CALL trans%Export(hdf5=hdf5, group="/trans")
CALL empty%Export(hdf5=hdf5, group="/empty")
CALL hdf5%DEALLOCATE()

! trans2 has other data, which Import must replace
CALL trans2%SetName("old")
CALL trans2%SetElasticParam(youngsModulus=1.0_DFP, poissonRatio=0.0_DFP)
CALL trans2%SetPlaneStrain(math%yes)

CALL hdf5%Initiate(filename=filename, mode="READ")
CALL hdf5%OPEN()
CALL iso2%IMPORT(hdf5=hdf5, group="/iso")
CALL trans2%IMPORT(hdf5=hdf5, group="/trans")
CALL empty2%IMPORT(hdf5=hdf5, group="/empty")
CALL hdf5%DEALLOCATE()

! Test 1: isotropic model
CALL OK(iso2%GetName() .EQ. "sandstone", "iso: name")
CALL OK(iso2%GetElasticityType() .EQ. TypeElasticityOpt%isotropic, &
        "iso: elasticity type")
CALL iso%GetDefaultProps_(ans=expected, tsize=tsize)
CALL iso2%GetDefaultProps_(ans=found, tsize=tsize2)
CALL OK(tsize2 .EQ. tsize .AND. tsize .EQ. 2, "iso: size of props")
CALL OK(ALL(ABS(found(1:2) - expected(1:2)) .LT. tol), "iso: props")
CALL OK(iso2%GetInputPropName(1_I4B) .EQ. "E" .AND. &
        iso2%GetInputPropName(2_I4B) .EQ. "nu" .AND. &
        LEN(iso2%GetInputPropName(3_I4B)) .EQ. 0, "iso: input names")
CALL OK(iso2%IsPlaneStrain() .AND. .NOT. iso2%IsPlaneStress(), &
        "iso: plane strain")
CALL OK(iso2%IsInitiated(), "iso: initiated")

! Test 2: transversely isotropic model
CALL OK(LEN(trans2%GetName()) .EQ. 0, "trans: no name")
CALL OK(trans2%GetElasticityType() .EQ. TypeElasticityOpt%transIsotropic, &
        "trans: elasticity type")
CALL trans2%GetDefaultProps_(ans=found, tsize=tsize)
CALL OK(tsize .EQ. 5, "trans: size of props")
CALL OK(ALL(ABS(found(1:5) - props) .LT. tol), "trans: props")
CALL trans2%ValidateModel(isok=isok)
CALL OK(isok, "trans: the axis of symmetry is set")
CALL OK(trans2%IsPlaneStress() .AND. .NOT. trans2%IsPlaneStrain(), &
        "trans: plane stress")
CALL OK(.NOT. trans2%IsInitiated(), "trans: not initiated")

! Test 3: empty model
CALL empty2%GetDefaultProps_(ans=found, tsize=tsize)
CALL OK(tsize .EQ. 0 .AND. LEN(empty2%GetName()) .EQ. 0, "empty model")

CALL iso%DEALLOCATE()
CALL iso2%DEALLOCATE()
CALL trans%DEALLOCATE()
CALL trans2%DEALLOCATE()
CALL empty%DEALLOCATE()
CALL empty2%DEALLOCATE()
END PROGRAM main
