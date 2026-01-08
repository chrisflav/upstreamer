import Upstreamer

-- These are here for testing purposes.
initialize_repository mathlib "leanprover-community" "mathlib4" "fc44d8a275bdd9a085ef3de95dc57df8bf15ad05"
initialize_repository docgen4 "leanprover" "doc-gen4" "31cc380418e01263dad34aff8c7ae7980c14f427"

@[upstreamed mathlib 12347]
theorem foo : 3 = 3 := rfl

@[upstreamed mathlib 32924]
theorem foo' : 3 = 3 := rfl

@[upstreamed docgen4 340]
theorem foo'' : 3 = 3 := rfl
