    /************* Explained in the Lambda section of the paper *************/
    CLASS   VARIABLE a b c d e f g h i j k l m n o p q r s t u v w x y z
    CLASS   FORMULA  A B C D E F G H I J K L M N O P Q R S T U V W X Y Z
    SEQUENT IS LIST ⊢ FORMULA
    SUBSTFIX 500000 [ S / s ]

    INITIALISE outerassumptionword "Environment"
    INITIALISE innerassumptionword "Environment"

    CLASS    CONSTANT k
    CONSTANT ✓ . while
    INFIX    40R ;
    INFIX    50T :=
    INFIX    60R ? : ⊗
    INFIX    100T =
    INFIX    200T + -
    PREFIX   1000 ~
    INFIX    1T →
    LEFTFIX  2  ⟦ ⟧
    INFIX 1T  ⟿ 

