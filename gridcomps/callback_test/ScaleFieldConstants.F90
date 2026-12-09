!------------------------------------------------------------------------------
! mapl_ScaleFieldConstants_mod: names of the scale_field test contract
! (callback_interfaces_scale_field.yaml in this directory), shared by the
! Handler and the Invoker so neither types a name that could drift from
! the YAML.
!------------------------------------------------------------------------------
module mapl_ScaleFieldConstants_mod
   implicit none(type, external)
   private

   public :: SCALE_FIELD_INTERFACE_NAME
   public :: SCALE_FIELD_ARGUMENT_QUANTITY
   public :: SCALE_FIELD_METHOD_APPLY
   public :: SCALE_FIELD_ATTRIBUTE_FACTOR

   character(*), parameter :: SCALE_FIELD_INTERFACE_NAME = 'scale_field'
   character(*), parameter :: SCALE_FIELD_ARGUMENT_QUANTITY = 'quantity'
   character(*), parameter :: SCALE_FIELD_METHOD_APPLY = 'apply'
   character(*), parameter :: SCALE_FIELD_ATTRIBUTE_FACTOR = 'factor'

end module mapl_ScaleFieldConstants_mod
