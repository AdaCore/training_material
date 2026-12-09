=================
Variant Records
=================

----------------------------
Discriminated Record Types
----------------------------

**A** :dfn:`discriminated record` **uses a special field (**:dfn:`discriminant`**) to specify characteristics of the record**

  * Can determine component bounds or which components are selected
  * Used syntactically like a component

    * ...but follows special rules

  * Must be of a discrete or access type
  * All objects remain the same record type, regardless of discriminant value

  .. code:: ada
    :font-size: footnotesize

    type Discriminated_Record (Discriminant : Natural) is record
       Text : String (1..Discriminant);
    end record;

----------------------
Variant Record Types
----------------------

* Special case of discriminated records
* Discriminant must be used to specify the :dfn:`variant part`

  * :ada:`case` block controls visibility of components
  * Must be a discrete type

* Components listed will only be visible if choice matches discriminant

  * Component names must be unique (even across variants)

.. code:: Ada

  type Person_Group is (Student, Faculty);
  type Person (Group : Person_Group) is
  record
     -- Components common across all discriminants
     -- (must appear before variant part)
     Age : Positive;
     case Group is -- Variant part of record
        when Student => -- 1st variant
           Gpa  : Float range 0.0 .. 4.0;
        when Faculty => -- 2nd variant
           Pubs : Positive;
     end case;
  end record;

.. note::

  * :ada:`case` block must be **last** part of definition

    * Only **one** per record
    * Can have nested case blocks

-----------------------
Constraining a Record
-----------------------

* A record object with *fixed* discriminant values is :dfn:`constrained`

  * Discriminant can be fixed explicitly in an object declaration
  * Discriminant is fixed by initial value assignement

    * if discriminant has no default value

* Discriminant governing a variant part determines which variant is selected

----------------------------
Constrained Variant Record
----------------------------

.. code:: Ada

  type Person_Group is (Student, Faculty);
  type Person (Group : Person_Group) is
  record
    -- Components common across all discriminants
    -- (must appear before variant part)
    Age : Positive;
    case Group is -- Variant part of record
      when Student => -- 1st variant
        Gpa  : Float range 0.0 .. 4.0;
      when Faculty => -- 2nd variant
        Pubs : Positive;
    end case;
  end record;

  Pat : Person (Student);
  Sam : Person := (Faculty, 33, 5);

* :ada:`Pat` is constrained in its declaration by :ada:`Person (Student)`
* :ada:`Sam` is constrained by its initialization :ada:`(Faculty, 33, 5)`

    * :ada:`Person` has no default discriminant

* Each object of :ada:`Person` has three components, but it depends on :ada:`Group`

  * :ada:`Pat` has :ada:`Group`, :ada:`Age`, and :ada:`Gpa`
  * :ada:`Sam` has :ada:`Group`, :ada:`Age`, and :ada:`Pubs`

* Aggregate specifies all components, *including* the discriminant

-----------------------------
Constrained Record Use Case
-----------------------------

* Compiler can detect some problems

  .. code:: Ada
    :font-size: footnotesize

    procedure Do_Something (Param : in out Person) is
    begin
      Param.Age := Param.Age + 1;
      Param.Pubs := Param.Pubs + 1;
    end Do_Something;

* More often clashes are run-time errors

  .. code:: Ada

    Pat.Pubs := 3;

  .. code:: error
    :font-size: footnotesize

    warning: Constraint_Error will be raised at run time

* Compiler knows :ada:`Pubs` is not visible

  .. code:: Ada

    Do_Something (Pat);

  .. code:: error
    :font-size: footnotesize

    raised CONSTRAINT_ERROR : discriminant check failed

  * Only at run-time is the discriminant for :ada:`Param` known

  * :ada:`Pat := Sam;` would be a compiler warning because the constraints do not match

------------------------------------------
Variant Record With Default Discriminant
------------------------------------------

.. code:: Ada
   :font-size: footnotesize

  type Person_Group is (Student, Faculty);
  type Person (Group : Person_Group := Student) is -- default value
  record
     Age : Positive;
     case Group is
        when Student =>
           Gpa  : Float range 0.0 .. 4.0;
        when Faculty =>
           Pubs : Positive;
     end case;
  end record;

* A record *variable* is :dfn:`unconstrained` if **both**

  * Discriminant has a *default value*
  * Object declaration does not specify a discriminant constraint

    * Directly or through a named subtype

--------------------------------------
Unconstrained Variant Record Example
--------------------------------------

.. code:: Ada

  Pat : Person := (Student, 19, 3.9);
  Sam : Person;

* Both :ada:`Pat` and :ada:`Sam` are unconstrained

  * Even though :ada:`Pat` is initialized

* Can change the discriminant of :ada:`Pat` and :ada:`Sam`

  * ...but only via a whole record assignment
  * Direct assignment will still result in an error

.. code:: Ada

  Sam := (Faculty, 28, 20);
  if Pat.Group = Student then
    -- Pat.Group := Faculty; -- ILLEGAL
    Pat := (Faculty, Pat.Age, 1);
  else
    Sam := Pat;
  end if;

--------------------------
Union vs. Variant Record
--------------------------

* Kind of :dfn:`storage overlay`

   + Similar to :C:`union` in C
   + Preserves **type checking**
   + Object size **is related to** discriminant

------
Quiz
------

.. container:: columns

  .. container:: column

    .. container:: latex_environment tiny

      .. code:: Ada
        :number-lines: 2

        type Variant_T (Valid : Integer) is record
            case Valid is
            when Integer'First .. -1 =>
                Value : Integer;
                State : Boolean;
            when others =>
                Number : Natural;
            end case;
        end record;

        Variant_Object : Variant_T (1);

  .. container:: column

    Which component(s) does :ada:`Variant_Object` contain?

    A. :ada:`Variant_Object.Value,`
       :ada:`Variant_Object.State`
    B. :answermono:`Variant_Object.Number`
    C. None: Compilation error
    D. None: Run-time error

.. container:: animate

  **Explanation**

  * Variant block covers all possible values of :ada:`Valid`, so no
    compilation error

  * Discriminant has a value (1) which is in range, so no run-time error

  * :ada:`Valid` is 1, so it enters the :ada:`when others` block on line 7.
    The block only contains component :ada:`Number`.

------
Quiz
------

.. code:: Ada
  :font-size: small

    type Variant_T (Floating : Boolean := False) is record
        case Floating is
            when False =>
                I : Integer;
            when True =>
                F : Float;
        end case;
        Flag : Character;
    end record;

    Variant_Object : Variant_T (True);

Which component does :ada:`Variant_Object` contain?

A. :ada:`Variant_Object.F, Variant_Object.Flag`
B. :ada:`Variant_Object.F`
C. :answer:`None: Compilation error`
D. None: Run-time error

.. container:: animate

    The variant part cannot be followed by a component declaration (:ada:`Flag : Character` here)
