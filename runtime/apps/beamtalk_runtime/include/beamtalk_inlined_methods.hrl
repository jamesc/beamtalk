%% AUTO-GENERATED from stdlib/src/*.bt by `beamtalk build-stdlib` — do not edit manually.
%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%% The stdlib instance methods that compiled code runs in place of a send
%% (`crates/beamtalk-codegen/src/core_erlang/inlined_methods.rs`).

-ifndef(BEAMTALK_INLINED_METHODS_HRL).
-define(BEAMTALK_INLINED_METHODS_HRL, true).

-define(BEAMTALK_INLINED_METHODS, #{
    'Array' => [
        'allSatisfy:',
        'anySatisfy:',
        'collect:',
        'count:',
        'detect:',
        'detect:ifNone:',
        'do:separatedBy:',
        'eachWithIndex:',
        'inject:into:',
        'reject:',
        'select:',
        'sort:'
    ],
    'Bag' => [
        'allSatisfy:',
        'anySatisfy:',
        'collect:',
        'count:',
        'detect:',
        'detect:ifNone:',
        'do:separatedBy:',
        'eachWithIndex:',
        'inject:into:',
        'reject:',
        'select:'
    ],
    'Binary' => [
        'allSatisfy:',
        'anySatisfy:',
        'collect:',
        'count:',
        'detect:',
        'detect:ifNone:',
        'do:separatedBy:',
        'eachWithIndex:',
        'inject:into:',
        'reject:',
        'select:'
    ],
    'Block' => [
        'ensure:',
        'on:do:',
        'repeat',
        'value',
        'value:',
        'value:value:',
        'value:value:value:',
        'valueWithArguments:',
        'whileFalse',
        'whileFalse:',
        'whileTrue',
        'whileTrue:'
    ],
    'Boolean' => [
        'and:',
        'or:'
    ],
    'ChangeLog' => [
        'allSatisfy:',
        'anySatisfy:',
        'collect:',
        'count:',
        'detect:',
        'detect:ifNone:',
        'inject:into:',
        'reject:',
        'select:'
    ],
    'Character' => [
        '%',
        '*',
        '**',
        '+',
        '-',
        '/',
        '<',
        '<=',
        '>',
        '>=',
        'timesRepeat:',
        'to:by:do:',
        'to:do:'
    ],
    'Class' => [
        'class'
    ],
    'Collection' => [
        'allSatisfy:',
        'anySatisfy:',
        'collect:',
        'count:',
        'detect:',
        'detect:ifNone:',
        'do:separatedBy:',
        'eachWithIndex:',
        'inject:into:',
        'reject:',
        'select:'
    ],
    'Dictionary' => [
        'allSatisfy:',
        'anySatisfy:',
        'at:ifAbsent:',
        'at:ifPresent:',
        'at:ifPresent:ifAbsent:',
        'collect:',
        'count:',
        'detect:',
        'detect:ifNone:',
        'do:',
        'do:separatedBy:',
        'doWithKey:',
        'eachWithIndex:',
        'inject:into:',
        'keysAndValuesDo:',
        'reject:',
        'select:'
    ],
    'Ets' => [
        'allSatisfy:',
        'anySatisfy:',
        'collect:',
        'count:',
        'detect:',
        'detect:ifNone:',
        'inject:into:',
        'reject:',
        'select:'
    ],
    'False' => [
        'and:',
        'ifFalse:',
        'ifFalse:ifTrue:',
        'ifTrue:',
        'ifTrue:ifFalse:',
        'not',
        'or:'
    ],
    'Float' => [
        '*',
        '**',
        '+',
        '-',
        '/',
        '<',
        '<=',
        '>',
        '>='
    ],
    'Integer' => [
        '%',
        '*',
        '**',
        '+',
        '-',
        '/',
        '<',
        '<=',
        '>',
        '>=',
        'timesRepeat:',
        'to:by:do:',
        'to:do:'
    ],
    'Interval' => [
        'allSatisfy:',
        'anySatisfy:',
        'collect:',
        'count:',
        'detect:',
        'detect:ifNone:',
        'do:separatedBy:',
        'eachWithIndex:',
        'inject:into:',
        'reject:',
        'select:'
    ],
    'List' => [
        '++',
        'allSatisfy:',
        'anySatisfy:',
        'collect:',
        'count:',
        'detect:',
        'detect:ifNone:',
        'do:',
        'do:separatedBy:',
        'dropWhile:',
        'eachWithIndex:',
        'first',
        'flatMap:',
        'groupBy:',
        'inject:into:',
        'isEmpty',
        'partition:',
        'reject:',
        'rest',
        'select:',
        'size',
        'sort:',
        'takeWhile:'
    ],
    'Object' => [
        'clearField:',
        'error:',
        'fieldAt:',
        'fieldAt:put:',
        'hasField:',
        'hash',
        'ifNil:',
        'ifNil:ifNotNil:',
        'ifNotNil:',
        'ifNotNil:ifNil:',
        'isKindOf:',
        'isNil',
        'notNil',
        'perform:',
        'perform:withArguments:',
        'respondsTo:',
        'yourself'
    ],
    'ProtoObject' => [
        '/=',
        '=/=',
        '=:=',
        '==',
        'class',
        'perform:withArguments:',
        'perform:withArguments:timeout:'
    ],
    'Queue' => [
        'allSatisfy:',
        'anySatisfy:',
        'collect:',
        'count:',
        'detect:',
        'detect:ifNone:',
        'do:separatedBy:',
        'eachWithIndex:',
        'inject:into:',
        'reject:',
        'select:'
    ],
    'Set' => [
        'allSatisfy:',
        'anySatisfy:',
        'collect:',
        'count:',
        'detect:',
        'detect:ifNone:',
        'do:separatedBy:',
        'eachWithIndex:',
        'inject:into:',
        'reject:',
        'select:'
    ],
    'Stream' => [
        'allSatisfy:',
        'anySatisfy:',
        'collect:',
        'count:',
        'detect:',
        'detect:ifNone:',
        'inject:into:',
        'reject:',
        'select:'
    ],
    'String' => [
        '++',
        '<',
        '<=',
        '>',
        '>=',
        'allSatisfy:',
        'anySatisfy:',
        'collect:',
        'count:',
        'detect:',
        'detect:ifNone:',
        'do:separatedBy:',
        'eachWithIndex:',
        'inject:into:',
        'reject:',
        'select:'
    ],
    'SupervisionTree' => [
        'allSatisfy:',
        'anySatisfy:',
        'collect:',
        'count:',
        'detect:',
        'detect:ifNone:',
        'inject:into:',
        'reject:',
        'select:'
    ],
    'Symbol' => [
        '<',
        '<=',
        '>',
        '>='
    ],
    'True' => [
        'and:',
        'ifFalse:',
        'ifFalse:ifTrue:',
        'ifTrue:',
        'ifTrue:ifFalse:',
        'not',
        'or:'
    ],
    'Tuple' => [
        'allSatisfy:',
        'anySatisfy:',
        'at:',
        'collect:',
        'count:',
        'detect:',
        'detect:ifNone:',
        'do:separatedBy:',
        'eachWithIndex:',
        'inject:into:',
        'reject:',
        'select:',
        'size'
    ],
    'UndefinedObject' => [
        'ifNil:',
        'ifNil:ifNotNil:',
        'ifNotNil:',
        'ifNotNil:ifNil:',
        'isNil',
        'notNil'
    ]
}).

-endif.
