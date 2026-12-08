#!/usr/bin/env python3
import argparse
import sys
from os.path import basename, splitext
from os import linesep as LINESEP
import csv
from collections.abc import Sequence, Callable
from functools import partial, reduce
from operator import concat
from re import compile
from enum import Enum, Flag, auto
from itertools import filterfalse
import logging
import io

# ESMF_TYPEKIND enum
class TYPEKIND_Type:
    __slots__=('type', 'kind', 'variable_type')
    def __init__(self, ftype: str, kind: str):
        self.type = ftype
        self.kind = kind
        self.variable_type = '{}(kind={})'.format(ftype, kind)
    
class ESMF_Typekind(TYPEKIND_Type, Enum):
    R4 = ('real', 'ESMF_KIND_R4')
    R8 = ('real', 'ESMF_KIND_R8')
    I4 = ('integer', 'ESMF_KIND_I4')
    I8 = ('integer', 'ESMF_KIND_I8')
    ESMF_TYPEKIND_R4 = R4
    ESMF_TYPEKIND_R8 = R8
    ESMF_TYPEKIND_I4 = I4
    ESMF_TYPEKIND_I8 = I8

    def __str__(self):
        return self.variable_type

################################# CONSTANTS ####################################
# str constants internal to script
SUCCESS = 0
ERROR = SUCCESS - 1
DELIMITER = ', '
EMPTY = ''
AMP = '&'
SPACE = " "
SIZE_INDENT = 3
TERMINATOR = '_RC)'
UNIT = ()
INDENT = SPACE * SIZE_INDENT
DIMSTR = ':'
DIMDELIM = ','
DEFAULT_TYPEKIND = 'ESMF_TYPEKIND_R4'

# str flags
#AS = 'as'
#BOOL = 'bool'
#COMPOSE = 'compose'
#FLAGS = 'flags'
#MANDATORY = 'mandatory'

# additional str constants including keys
ARGS = 'args'
BOOL = 'bool'
CONSTANTS = 'constants'
#CONTROL = 'control'
CONTROLS = 'controls'
DEALIASED = 'dealiased'
DECLARE = 'declare'
FLAGS = 'flags'
FROM = 'from'
GC_ARGNAME = 'gridcomp'
GET = 'get'
MAKE_BLOCK = 'make_block'
INTENT_PREFIX = 'ESMF_STATEINTENT_'
INVALID_VALUES = 'invalid_values'
KIND = 'kind'
MAPL_STATEITEM_FIELD = 'MAPL_STATEITEM_FIELD'
MAPL_STATEITEM_VECTOR = 'MAPL_STATEITEM_VECTOR'
MAPL_VERTICAL_STAGGER_CENTER = 'MAPL_VERTICAL_STAGGER_CENTER'
MAPL_VERTICAL_STAGGER_EDGE = 'MAPL_VERTICAL_STAGGER_EDGE'
MAPL_VERTICAL_STAGGER_NONE = 'MAPL_VERTICAL_STAGGER_NONE'
MAPPED = 'mapped' 
MAPPING = 'mapping'
MISSING_MANDATORY = 'missing_mandatory'
NONES = 'nones'
SPEC = 'spec'
SPECIFICATIONS = 'specifications'
SPECS_NOT_FOUND = 'specs_not_found'
SPEC_ALIASES = 'spec_aliases'
#STORE = 'store'
STRING = 'string'
STRLOGICAL = 'strlogical'
TYPE = 'type'
VALUES_NOT_FOUND = 'values_not_found'
WRITE_AS = 'write_as'

# These are column names. A few are "special" column names used internally.
# could be read from YAML list
ADD_TO_EXPORT = 'add_to_export'
ALIAS = 'alias'
ALLOC = 'alloc'
ARRAY = 'array'
CONDITION = 'condition'
DIMS = 'dims'
DIMS_XY = "'xy'"
DIMS_XYZ = "'xyz'"
DIMS_Z = "'z'"
EXPORT_NAME = 'export_name'
FILL_VALUE = 'fill_value'
INTENT_ARG = 'intent_arg'
INTERNAL_NAME = 'internal_name'
ITEMTYPE = 'itemtype'
MANGLED = 'mangled'
STANDARD_NAME_ARG = 'standard_name_arg'
RANK = 'rank'
SHORT_NAME = 'short_name'
SHORT_NAME_ARG = 'short_name_arg'
STANDARD_NAME = 'standard_name'
STATE = 'state'
STATES = 'states'
STATE_ARG = 'state_arg'
STATE_INTENT = 'state_intent'
STRINGVECTOR = 'string_vector'
TYPEKIND = 'typekind'
UNGRIDDED_DIMS = 'ungridded_dim_array'
USE_FIELD_DICTIONARY = 'use_field_dictionary'
VSTAGGER = 'vertical_stagger'
VSTAGGER_ARG = 'vertical_stagger_arg'
RESTART = 'restart_mode'

# command-line option constants
GC_VARIABLE = 'gridcomp_variable'
GC_VARIABLE_DEFAULT = 'gc'
STANDARD_NAME_PREFIX = "standard_name_prefix"

# procedure names
ADDSPEC = "MAPL_GridCompAddSpec"
GETPOINTER = "MAPL_StateGetPointer"
TO_STRING_VECTOR = "toStringVector"

# Fortran keywords
CALL = 'call'

# constants for logicals
FALSE_VALUE = '.false.'
TRUE_VALUE = '.true.'
TRUE_VALUES = {'t', 'true', 'yes', 'y'}

# identity function (id is a builtin function, so this is capitalized.)
ID = lambda u: u

# re
BRACKET_RE = compile('[][]')

##################################### FLAGS ####################################
class OptionFlag(Flag):
    NOFLAG = 0
    AS = auto()
    COMPOSE = auto()
    CONTROL = auto()
    MANDATORY = auto()
    STORE = auto()

#    @property
#    def printable(self):
#        return not (self & (self.STORE | self.CONTROL))

NOFLAG = OptionFlag.NOFLAG
AS = OptionFlag.AS
COMPOSE = OptionFlag.COMPOSE
CONTROL = OptionFlag.CONTROL
MANDATORY = OptionFlag.MANDATORY
STORE = OptionFlag.STORE
NOT_PRINTABLE = STORE | CONTROL

def get_flag(option: dict) -> OptionFlag:
    return option.get(FLAGS, NOFLAG) if isinstance(option, dict) else NOFLAG

#def is_printable(option):
#    if option is None:
#        return False
#    return get_flag(option).printable

#################################### OPTIONS ###################################
""" dict for the possible options in a spec, as well as command-line arguments,
constants, and aliases
options: dict[str, dict[str, *]]
    * can be:
    dict[str,  dict[str, **]]: spec values
        ** can be a simple scalar type or a Sequence, set, or dict
    dict[str, str]: command-line options
    list[str]: constants
    dict[str, str]: aliases
"""
def get_options(args):
    states = ['import', 'export', 'internal']
    intents = [f"{INTENT_PREFIX}{state.upper()}" for state in states]
    options = {}
    # spec columns
    options[SPECIFICATIONS] = {
        DIMS: {FLAGS: MANDATORY, MAPPING: {
            'z': DIMS_Z,
            'xy': DIMS_XY,
            'xyz': DIMS_XYZ,
            'MAPL_DimsVertOnly': DIMS_Z,
            'MAPL_DimsHorzOnly': DIMS_XY,
            'MAPL_DimsHorzVert': DIMS_XYZ}},
        SHORT_NAME: {MAPPING: MANGLED, FLAGS: MANDATORY},
        STATE_INTENT: {FLAGS: MANDATORY},
        STANDARD_NAME: {FLAGS: MANDATORY},
        UNGRIDDED_DIMS: {MAPPING: ARRAY},
        VSTAGGER: {FLAGS: MANDATORY, MAPPING: {
             'C': MAPL_VERTICAL_STAGGER_CENTER,
             'E': MAPL_VERTICAL_STAGGER_EDGE,
             'N': MAPL_VERTICAL_STAGGER_NONE}},
        ALIAS: {FLAGS: STORE},
        ALLOC: {FLAGS: STORE},
        ADD_TO_EXPORT: {MAPPING: STRLOGICAL},
        'attributes' : {MAPPING: STRINGVECTOR},
        CONDITION: {FLAGS: STORE},
        'dependencies': {MAPPING: STRINGVECTOR},
        EXPORT_NAME: {MAPPING: STRING},
        FILL_VALUE: {},
        ITEMTYPE: {MAPPING: {
            'F': MAPL_STATEITEM_FIELD,
            'V': MAPL_STATEITEM_VECTOR}},
        'orientation': {},
        'regrid_method': {},
        'restart_mode': {MAPPING: {
            'OPTIONAL': 'MAPL_RESTART_OPTIONAL',
            'SKIP': 'MAPL_RESTART_SKIP',
            'REQUIRED': 'MAPL_RESTART_REQUIRED',
            'BOOT': 'MAPL_RESTART_BOOT',
            'SKIP_INITIAL': 'MAPL_RESTART_SKIP_INITIAL'}},
        STATE: {FLAGS: MANDATORY | STORE}, 
        TYPEKIND: {MAPPING: { 
            'R4': 'ESMF_TYPEKIND_R4',
            'R8': 'ESMF_TYPEKIND_R8',
            'I4': 'ESMF_TYPEKIND_I4',
            'I8': 'ESMF_TYPEKIND_I8'}},
        'units': {MAPPING: STRING},
        USE_FIELD_DICTIONARY: {MAPPING: (partial(convert_to_logical, none_on_false=True), convert_to_bool), FLAGS: COMPOSE},
        'vector_pair': {MAPPING: STRING}
        }
    # spec column aliases
    options[SPEC_ALIASES] = {
        'ungrid': UNGRIDDED_DIMS,
        'ungridded': UNGRIDDED_DIMS,
        'cond': CONDITION,
        'long name': STANDARD_NAME,
        'long_name': STANDARD_NAME,
        'name': SHORT_NAME,
        'vloc': VSTAGGER,
        'vlocation': VSTAGGER,
        'vstagger': VSTAGGER,
        'restart': RESTART,
        'add2export': ADD_TO_EXPORT,
        'field dictionary': USE_FIELD_DICTIONARY,
        'field_dictionary': USE_FIELD_DICTIONARY,
        'fill': FILL_VALUE
    }

    # flow control
    options[CONTROLS] = {MAKE_BLOCK: {MAPPING: MAKE_BLOCK, FLAGS: CONTROL, FROM: CONDITION}}

    # command line arguments
    options[ARGS] = args

    # mappings from columns to new column
    options[MAPPED] = {
        STANDARD_NAME_ARG: {MAPPING: STANDARD_NAME, FROM: (STANDARD_NAME, STANDARD_NAME_PREFIX), WRITE_AS: STANDARD_NAME},
        INTENT_ARG: {FROM: (STATE_INTENT, STATE), MAPPING: (ID, dict(zip(states, intents))), FLAGS: AS},
        RANK: {MAPPING: RANK, FLAGS: STORE | MANDATORY, FROM: (DIMS, UNGRIDDED_DIMS)},
        STATE_ARG: {FROM: (STATE, STATE_INTENT), MAPPING: (ID, dict(zip(intents, states))), FLAGS: AS},
        VSTAGGER_ARG: {MAPPING: VSTAGGER, FROM: (VSTAGGER, DIMS), WRITE_AS: VSTAGGER},
    }

    # internal constants
    options[CONSTANTS] = {STATES: states}

    return options

def make_specfilter(key=None, default=False, func=bool):
    """Make a filter (bool valued) for spec based on key and a default if key is not found."""
    # key is optional. If it is not present, the function will be called on the entire spec.
    selector = (lambda s: s.get(key)) if key else (lambda s: s)
    def inner(spec):
        value = selector(spec)
        return func(value) if value else default
    return inner

def specfilter(key=None, default=False):
    """ Decorator to build spec filters with optional parameters """
    f = partial(make_specfilter, key, default)
    # wrap the decorated function
    def inner(func):
        return f(func)
    return inner

def make_andfilter(other, func):
    """ Make a spec filter from a logical AND of two filters """
    def inner(spec):
        return func(spec) and other(spec)
    return inner

def andfilter(other):
    """ Decorator to build an AND filter from an existing spec filter and the decorated function. """
    f = partial(make_andfilter, other)
    # wrap the decorated function
    def inner(func):
        return f(func)
    return inner

def make_orfilter(other, func):
    """ Make a spec filter from a logical OR of two filters """
    def inner(spec):
        return func(spec) or other(spec)
    return inner

def orfilter(other):
    """ Decorator to build an OR filter from an existing spec filter and the decorated function. """
    f = partial(make_orfilter, other)
    # wrap the decorated function
    def inner(func):
        return f(func)
    return inner

def notfilter(func):
    """ Decorator to build a NOT filter from an existing spec filter. """
    def inner(spec):
        return not func(spec)
    return inner

@specfilter(key=ITEMTYPE, default=True)
def field_filter(value):
    return value is None or value == MAPL_STATEITEM_FIELD

def make_state_filter(*states):
    @specfilter(key=STATE)
    def inner(value):
        return value in states
    return inner

def state_filter(states=None):
    """Create a filter on state."""
    match states:
        case str() as state:
            return lambda s: s[STATE] == state
        case list() | tuple():
            return lambda s: s[STATE] in states
        case _:
            return lambda s: True

def emit_specs(specs, options, states=None):
    """Emit an Iteranble of spec (dict) instances."""
    f = state_filter(states)
    #return [(spec[STATE], emit_spec(spec, flatten_options(options))) for spec in specs if f(spec)]
    return [(spec[STATE], emit_spec(spec, options)) for spec in specs if f(spec)]

def emit_spec(spec, options):
    """Emit individual spec (dict) instance."""
    # grab function to put call in if-then-else block if applicable; otherwise identity function
    f = spec[MAKE_BLOCK]
    # apply function
    return f(emit_args(spec, options))

def emit_args(values, options):
    """Emit the arguments from a spec into a subroutine call (str)."""
    # argument lines
    lines = [f"{INDENT}& {c}={v}{DELIMITER}&" for c, v in values.items() if c in options]
#    lines = [f"{INDENT}& {c}={v}{DELIMITER}&"
#             for c, v in values.items() if c in options and get_flag(options[c]).printable]
    # create subroutine call
    return [f"{CALL} {ADDSPEC}({GC_ARGNAME}={options[GC_VARIABLE]}, &",
            *lines, f"{INDENT}& {TERMINATOR}"]


def make_field_state_filter(states):
    @andfilter(other=field_filter)
    @specfilter(key=STATE)
    def inner(value):
        return value.lower() in states
    return inner

def emit_declare_pointers(specs, states=None):
    """Emit pointer declarations from Iterable of spec instances."""
    def declaration(spec):
        declaration = None
        try:
            return 0, emit_declare_pointer(spec)
        except RuntimeError as ex:
            return ex, spec

    f = make_field_state_filter(states)

    pairs = [declaration(spec) for spec in specs if f(spec)]
    declarations = [d for r, d in pairs if r == 0]
    errors = [(spec, ex) for r, s in pairs if r != 0]
    if errors:
        raise RuntimeError(f'Error pointer claration for:{linesep}' +
            linesep.join(f'spec {spec} => {str(ex)}' for spec, ex in error))
    return DECLARE, declarations
        
def emit_declare_pointer(spec):
    """Emit individual pointer declartion."""
    # get fortran type and kind of pointer
    typekind = spec.get(TYPEKIND, DEFAULT_TYPEKIND)
    if not hasattr(ESMF_Typekind, typekind):
        raise RuntimeError(f'Unsupported typekind: {typekind}')
    ftypekind = "{}, pointer".format(str(ESMF_Typekind[typekind]))
    # pointer variable
    var = f'{spec[INTERNAL_NAME]}({DIMDELIM.join(DIMSTR*spec[RANK])})'
    return f'{ftypekind} :: {var}'

def emit_get_pointers(specs, states=None):
    """Emit pointer get statements from an Iterable of spec instances."""
    f = make_field_state_filter(states)

    return GET, reduce(concat, (emit_get_pointer(spec) for spec in specs if f(spec)), [])

def emit_get_pointer(spec):
    """Emit individual pointer statement from a spec instance."""
    # grab function to put call in if-then-else block if applicable; otherwise identity function
    f = spec[MAKE_BLOCK]
    # subroutine call parts
    parts = [f'{CALL} {GETPOINTER}({spec[STATE]}', spec[INTERNAL_NAME], spec[SHORT_NAME], TERMINATOR]
    if alloc := convert_to_bool(spec.get(ALLOC)):
        parts.insert(-1, f'{ALLOC}={convert_to_logical(alloc)}')
    # apply function
    return f(DELIMITER.join(parts), make_else_block(spec[INTERNAL_NAME]))

def get_args():
    """Parse command line arguments."""
    description = ['generate fieldspecs',
                   'pointer declarations',
                   'and get_pointer calls for mapl gridded component']
    parser = argparse.ArgumentParser(description=", ".join(description))
    parser.add_argument("input", action='store', help="input filename")
    parser.add_argument("-n", "--name", action="store", dest="name",
                    help="override default grid component name derived from input filename")
    parser.add_argument("-i", "--import-specs", "--import_specs", action="store",
                    nargs='?', dest="import", default=argparse.SUPPRESS, const=None,
                    help="override default output filename for AddImportSpec() code")
    parser.add_argument("-x", "--export-specs", "--export_specs", action="store",
                    nargs='?', dest="export", default=argparse.SUPPRESS, const=None,
                    help="override default output filename for AddExternalSpec() code")
    parser.add_argument("-p", "--internal-specs", "--internal_specs", action="store",
                    nargs='?', dest="internal", default=argparse.SUPPRESS, const=None,
                    help="override default output filename for AddImportSpec() code")
    parser.add_argument("-g", "--get-pointers", "--get_pointers", action="store", nargs='?',
                    dest="get", default=argparse.SUPPRESS, const=None,
                    help="override default output filename for get_pointer() code")
    parser.add_argument("-d", "--declare-pointers", "--declare_pointers", action="store",
                    nargs='?', dest="declare", const=None,
                    default=argparse.SUPPRESS,
                    help="override default output filename for pointer declaration code")
    parser.add_argument("--standard-name-prefix", "--standard_name_prefix",
                    "--longname-glob-prefix", "--longname_glob_prefix",
                    action="store", nargs='?', default=None, dest=STANDARD_NAME_PREFIX,
                    help="alternative prefix for long_name substitution")
    parser.add_argument(f"--{GC_VARIABLE}", dest=GC_VARIABLE, action="store",
                    nargs='?', default=GC_VARIABLE_DEFAULT, help="ESMF_GridComp variable name")
    return parser.parse_args()

def read_specs(specs_filename):
    """Read specs from a state specs file (.acg/.rc)."""
    """Returns dict of (state_intent: list of dict of (option name: option value) """
    def csv_record_reader(csv_reader):
        """ Read a csv reader iterator until a blank line is found. """
        prev_row_blank = True
        for row in csv_reader:
            if not (len(row) == 0):
                if row[0].startswith('#'):
                    continue
                yield [cell.strip() for cell in row]
                prev_row_blank = False
            elif not prev_row_blank:
                return

    def dataframe(reader, columns):
        """ Read a reader iterator and return a list of dictionaries, each including column name and value. """
        df = []
        for row in reader:
            df.append(dict(zip(columns, row)))
        return df

    def add_state(d, state):
        """Add state key/value to dictionary."""
        d[STATE] = state
        return d

# Python is case sensitive, so dict lookups are case sensitive.
# The column names are Fortran identifiers, which are case insensitive.
# So all lookups in the dict below should be converted to lowercase.
    specs = {}
    with open(specs_filename, 'r') as specs_file:
        # Use '|' as delimiter instead of ','
        specs_reader = csv.reader(specs_file, skipinitialspace=True,delimiter='|')
        gen = csv_record_reader(specs_reader)
        schema_version = next(gen)[0].split(' ')[1]
        component = next(gen)[0].split(' ')[1]
        while True:
            try:
                gen = csv_record_reader(specs_reader)
                # Get state.
                _, state = next(gen)[0].lower().split()
                # Read first line of column names.
                columns = [c.strip().lower() for c in next(gen)]
                # Read data rows.
                df = dataframe(gen, columns)
                # Add specs for the current state.
                specs[state] = [add_state(d, state) for d in df]
            except StopIteration:
                break

    return specs

def get_from_keys(option):
    """Get the FROM keys for an Option for mapping."""
    match option.get(FROM):
        case str() as k:
            return (k,)
        case tuple() | list() as s:
            return s

def get_from_values(keys, values, args):
    """Get values of FROM options."""
    get_from_value = lambda k: values.get(k, args.get(k))
    match keys:
        case str() as key:
            value = get_from_value(key)
            return (value,)
        case tuple():
            return tuple(get_from_value(key) for key in keys)
        case _:
            raise RuntimeError('Option is not a supported type')

def digest_spec(spec, options):
    """Process an individual spec."""
    # Get the key/value pairs that have a matching option key and a value that evaluates True.
    tuples = [(k, spec[k]) for k, v in spec.items() if k in options and spec[k]]
    # Get the options corresponding to the spec keys.
    spec_options = [options[k] for k, _ in tuples]
    # Get the mapping functions for spec_options.
    mapping_functions = [fetch_mapping_function(so) for so in spec_options]
    # Applying mappings to obtain the values.
    values = dict((n, f(v)) for (n, v), f in zip(tuples, mapping_functions) if f(v))
    # Return values and the spec keys not found in options or with False values.
    return values, set(spec).difference(values)

def map_spec_values(values, options):
    """Process those options that apply mappings to existing values."""
    # Get the relevant options.
    value_options = reduce(lambda a, t: a | options[t], {MAPPED, CONTROLS}, {})
    # Iterate over value options.
    for option_name, option in filter(lambda t: isinstance(t[1], dict), value_options.items()):
        # Get mapping.
        m = fetch_mapping_function(option)
        # Get the FROM keys.
        (first, *tail) = get_from_keys(option)
        # Adjust name if applicable.
        name = option.get(WRITE_AS, first if (get_flag(option) & AS) else option_name)
        # Apply mappings. The empty list is for future troubleshooting.
        values[name] = m(*get_from_values((first, *tail), values, options[ARGS]))
    return values, []

def get_mandatory_option_keys(options):
    """Get keys for MANDATORY options."""
    keys = []
    for tname, toptions in options.items():
        # Skip aliases and constants which are not mandatory.
        if tname in {SPEC_ALIASES, CONSTANTS}:
            continue
        for key, option in toptions.items():
            if get_flag(option) & MANDATORY:
                keys.append(key)
    return keys

def get_internal_name(spec):
    """Get the internal name of the pointer variable."""
    if spec is None:
        return None
    # Get the variable name if an alias exists. This is not the same as column aliases.
    alias = spec.get(ALIAS, EMPTY).strip()
    return alias if alias else spec.get(SHORT_NAME, EMPTY).replace('*', EMPTY)

def get_values(specs, options):
    """Get values from specs including values computed from prior values."""
    all_values = []
    results = []
    aliases = options[SPEC_ALIASES]
    # The specs are flattened to remove top-level of dict.
    flat_specs = flatten_specs(specs)
    for spec in flat_specs:
        # Dealias column names.
        dealiased = dict((aliases.get(k, k), v) for k, v in spec.items())
        internal_name = get_internal_name(dealiased)
        # Get values from spec.
        spec_values, specs_not_found = digest_spec(dealiased, options[SPECIFICATIONS])
        # Get values mapped from other values.
        values, values_not_found = map_spec_values(spec_values, options)
        # Eliminate any None values.
        nones = [k for k, v in values.items() if v is None]
        for key in nones:
            del values[key]
        # Because the internal name is used in declare and get_pointer, it is singled out here.
        values[INTERNAL_NAME] = internal_name
        all_values.append(values)
        mandatory_keys = get_mandatory_option_keys(options)
        # Get any mandatory keys missing from the values.
        missing_mandatory = set(mandatory_keys).difference(values.keys())
        # Get dict of information regarding processing for troubleshooting.
        result = {SPEC: spec,
                  DEALIASED: dealiased,
                  SPECS_NOT_FOUND: specs_not_found,
                  VALUES_NOT_FOUND: values_not_found,
                  MISSING_MANDATORY: missing_mandatory,
                  INVALID_VALUES: validate_values(values),
                  NONES: nones}
        results.append(result)
    return all_values, results

def flatten_specs(specs):
    """If specs is a dict, remove top level (without keys). Otherwise, make a list from specs. """
    match specs:
        case Sequence():
            flat_specs = list(specs)
        case dict():
            flat_specs = reduce(concat, specs.values(), [])
    return flat_specs

def flatten_options(o):
    """Remove top level of o dict."""
    flat = {}
    for v in o.values():
        flat.update(v)
    return flat

def open_file(component, filename, name, suffix=''):
    """Construct filename from component, name, suffix if filename is not present. Then open output file."""
    fname = filename if filename else f"{component}_{name.capitalize()}{suffix.capitalize()}___.h"
    return open_with_header(fname)

def pointer_filename(component, filename, name, state=None):
    """Construct a combined or state-specific pointer header filename."""
    if state is None:
        return filename if filename else f'{component}_{name.capitalize()}Pointer___.h'
    if filename:
        base, extension = splitext(filename)
        return f'{base}_{state.capitalize()}{extension}'
    return f'{component}_{name.capitalize()}Pointer_{state.capitalize()}___.h'

def open_pointer_file(component, filename, name, state=None):
    """Open a pointer header, optionally adding a state-specific suffix."""
    return open_with_header(pointer_filename(component, filename, name, state))

def emit_values(specs, options):
    """Emit spec results using options."""

    add_newlines = lambda lines: (f"{line.rstrip()}{LINESEP}" for line in lines)
    # Get command line arguments.
    args = options[ARGS]
    # Get states found in args.
    states = set(args).intersection(options[CONSTANTS][STATES])

    component = args.get('name')
    # Construct component name if necessary.
    if component is None:
        component = splitext(basename(args['input']))[0].replace('_Registry','').replace('_StateSpecs','')

    # Emit relevant specs for AddSpec subroutines based on state.
    printables = {k: v for k, v in flatten_options(options).items() if not (get_flag(v) & NOT_PRINTABLE)}
    emitted_specs = emit_specs(specs, printables, states)
    for state in states:
        # Write specs to state-specific file.
        with open_file(component, args[state], state) as f:
            # Filter for the specs for the current state.
            filtered = [spec for s, spec in emitted_specs if s == state]
            f.writelines(add_newlines(reduce(concat, filtered, [])))

    # Emit all get_pointer calls and pointer declartions.
    emitters = {DECLARE: emit_declare_pointers, GET: emit_get_pointers}
    for key in set(emitters) & set(args):
        try:
            _, emitted = emitters[key](specs, states)
        except Exception as ex:
            raise RuntimeError
        with open_pointer_file(component, args[key], key) as f:
            f.writelines(add_newlines(emitted))
        for state in states:
            _, emitted = emitters[key](specs, {state})
            with open_pointer_file(component, args[key], key, state) as f:
                f.writelines(add_newlines(emitted))

    return SUCCESS

############################### HELPER FUNCTIONS ###############################
def add_quotes(s):
    """If s is None, return None. Otherwise, remove quotes and then wrap in single quotes(')."""
    if s is None:
        return None
    return f"'{rm_quotes(s)}'"
mk_array = lambda s: '[ ' + str(s).strip().strip('[]') + ']' if s else None
rm_quotes = lambda s: s.replace('"', '').replace("'", '') if s else None
def rm_brackets(s):
    """Remove (square) brackets from str."""
    return BRACKET_RE.sub(EMPTY, s)
count_true = lambda it, pred: sum(map(pred, it))
split_bracketed = lambda s, d: (p.strip() for p in s.strip().strip('][').split(d))
count_by_delim = lambda s, d: s.count(d)+1
count_not_empty = lambda s, d: count_true(split_bracketed(s, d), lambda p: len(p) > 0)
construct_string_vector = lambda value: f"{TO_STRING_VECTOR}({add_quotes(value)})" if value else None

# Convert str representing a Fortran logical to a python bool.
convert_to_bool = lambda s: (s.strip().strip('.').lower() in TRUE_VALUES) if s else None
def convert_to_logical(b, none_on_false=False):
    """Convert python bool to str for Fortran logical. If none_on_false is False, convert False values to None."""
    if_false = None if none_on_false else FALSE_VALUE
    return TRUE_VALUE if b else if_false

def compute_rank(dims, ungridded):
    """Compute Fortran rank based on the dims and ungridded values."""
    stripped_len = lambda s: len(s.strip())
    base_rank = {"'z'": 1, "'xy'": 2, "'xyz'": 3}.get(dims)
    if base_rank is None:
        return None
    extra_rank = 0
    if ungridded:
        r0 = count_by_delim(ungridded, DIMDELIM)
        r1 = count_not_empty(ungridded, DIMDELIM)
        if r0 != r1:
            return None
        extra_rank = r0
    return base_rank + extra_rank

def default_vstagger(vstagger, dims):
    """Default the vertical stagger for horizontal-only (2D) variables to NONE."""
    if vstagger:
        return vstagger
    return MAPL_VERTICAL_STAGGER_NONE if dims == DIMS_XY else None

def validate_vstagger(values):
    """Check the vertical stagger against dims. Return an error message or None."""
    dims = values.get(DIMS)
    vstagger = values.get(VSTAGGER)
    if dims == DIMS_XY and vstagger != MAPL_VERTICAL_STAGGER_NONE:
        return f"{VSTAGGER} must be N or blank when {DIMS} is xy, not {vstagger}"
    if dims == DIMS_XYZ and vstagger == MAPL_VERTICAL_STAGGER_NONE:
        return f"{VSTAGGER} must be C or E when {DIMS} is xyz"
    return None

# Validators check a spec for consistency between columns. Each is called with
# the values digested from one spec and returns an error message or None.
VALIDATORS = (validate_vstagger,)

def validate_values(values):
    """Run the validators against a spec's values and return the error messages."""
    return [message for message in (v(values) for v in VALIDATORS) if message]

def header():
    """
    Returns a standard warning that can be placed at the top of each
    generated _Fortran_ include file.
    """

    return """
!                          -------------------
!                          W  A  R  N  I  N  G
!                          -------------------
!
!   This code fragment is automatically generated by MAPL_GridCompSpecs_ACG.
!   Please DO NOT edit it. Any modification made in here will be overwritten
!   next time this file is auto-generated. Instead, enter your additions
!   or deletions in the .rc file in the src tree.
!
"""

def open_with_header(filename):
    """Open file for output writing header to the top."""
    f = open(filename,'w')
    f.write(header())
    return f

def mangle_standard_name(name, prefix):
    """Mangle standard name for AddSpec subroutine."""
    if name is None:
        return None
    if name.startswith('*'):
        prefix_ = prefix if prefix else 'comp_name'
        name_ = add_quotes(name[1:])
        return f"trim({prefix_})//{name_}"
    return add_quotes(name)

def mkiterable(o, exclude_string = True):
    """Make o iterable. If exclude_string is True and o is a str, do not make Iterable of characters."""
    return o if isiterable(o, exclude_string=exclude_string) else [o]

def isiterable(o, exclude_string = True):
    """Check if o is Iterable. If exclude_string is True, treat str as not iterable."""
    if o is None or exclude_string and isinstance(o, str):
        return False
    try:
        iter(o)
    except TypeError:
        return False
    else:
        return True

def make_block(condition, text, else_block=[]):
    """Create an if-then-else block if there is a Fortran logical-valued condition. Add else block if present."""
    t = mkiterable(text)
    # If there is no condition, do not put text in if-then-else block.
    if condition is None:
        return t
    # Lines for the if-then block with else_block
    lines = [f"{INDENT}{l}" for l in t] + else_block
    # Add condition and end if.
    return [f"if ({condition}) then", *lines, f"end if"]

def make_else_block(name=None):
    """Make else block to nullify a pointer variable."""
    lines = []
    if name:
        lines.extend([f'else', f'{INDENT}nullify({name})'])
    return lines

######################### WRITERS for writing AddSpecs #########################
# dict[str, function] of mappings
NAMED_MAPPINGS = {
        STRING: lambda value: add_quotes(value),
        STRINGVECTOR: lambda value: construct_string_vector(value),
        ARRAY: lambda value: mk_array(value),
        MANGLED: lambda name: f''' '{rm_quotes(name).replace("*", "'//trim(comp_name)//'")}' ''' if name else None,
        STANDARD_NAME: mangle_standard_name,
        RANK: compute_rank,
        VSTAGGER: default_vstagger,
        MAKE_BLOCK: lambda value: partial(make_block, value),
        BOOL: convert_to_bool,
        STRLOGICAL: lambda s: convert_to_logical(convert_to_bool(s))
        }

def fetch_mapping_function(o, func_dict=NAMED_MAPPINGS):
    """Get the mapping function for option o."""
    m = o.get(MAPPING)
    # Get option flags to make the mapping.
    flags = o.get(FLAGS, UNIT)
    return make_mapping(m, func_dict=(func_dict if func_dict else NAMED_MAPPINGS), flags=flags)

def valid_index(seq, n):
    """Check if n is a valid index for seq."""
    if isinstance(seq, Sequence) and isinstance(n, int):
        return n >= 0 and n < len(seq)
    return False

def make_mapping(m, func_sequence=None, func_dict=None, flags=NOFLAG):
    """Make a mapping using flags."""
    # Default case: identity map
    if m is None or m is UNIT:
        return ID
    f = m
    # Otherwise
    match f:
        # Retrieve mapping by key if there is a func_dict.
        case str() if func_dict:
            f = func_dict.get(m)
        # Make a function from a dict.
        case dict():
            f = lambda k: m.get(k, k if k in m.values() else None)
        # Fetch mapping based on index if there is a sequence of functions.
        case int() if valid_index(func_sequence, m):
            f = func_sequence[n]
        # Return None if m is empty list or tuple.
        case list() | tuple() if len(m) == 0:
            return None
        # Return a composition of functions for a single value.
        case tuple() | list() if COMPOSE & flags:
            # Since a composition of functions is applied right to left, reverse the order.
            funcs = tuple(make_mapping(sm, func_sequence=func_sequence, func_dict=func_dict, flags=flags) for sm in m[::-1])
            def inner(*args):
                return reduce(lambda a, c: c(a), funcs, *args)
            f = inner
        # Return a mapping of multiple values with a sequence of functions. The number of args should match the number of mappings.
        case tuple() | list():
            funcs = tuple(make_mapping(sm, func_sequence=None, func_dict=None, flags=flags) for sm in m)
            def inner(*args):
                for f, arg in zip(funcs, args):
                    if arg is None:
                        continue
                    return f(arg)
                return None
            f = inner
    return f

# Main Procedure (Added to facilitate testing.)
def main(logger):
    exit_code = ERROR

# Process command line arguments
    args = vars(get_args())

# Get options
    # Make sure all the option types are present. This is an internal check.
    required_keys = {SPECIFICATIONS, SPEC_ALIASES, CONTROLS, ARGS, MAPPED}
    options = get_options(args)
    missing_keys = required_keys.difference(options)
    intersection = required_keys.intersection(options)
    if missing_keys:
        raise RuntimeError(f"Some option types are missing: {missing_keys}")

# Process blocked CSV input file
    parsed_specs = read_specs(args['input'])

    values, results = get_values(parsed_specs, options)
    exit_code = SUCCESS
    # Make sure mandatory keys are present in specs.
    missing = [(r[SPEC], r[MISSING_MANDATORY]) for r in results if r[MISSING_MANDATORY]]
    if missing:
        for s, n in missing:
            print(f"value for {n} is missing in spec {s}")
        exit_code = ERROR
    # Make sure the values within each spec are mutually consistent.
    invalid = [(r[SPEC], r[INVALID_VALUES]) for r in results if r[INVALID_VALUES]]
    if invalid:
        for s, messages in invalid:
            for message in messages:
                print(f"{message} in spec {s}")
        exit_code = ERROR
    # Do not emit anything if any spec is bad.
    if exit_code != SUCCESS:
        sys.exit(exit_code)

# Emit values
    sys.exit(emit_values(values, options))

#############################################
# MAIN program begins here
#############################################

if __name__ == "__main__":
    logger = logging.getLogger(__name__)
    logger.setLevel(logging.WARNING)
    log_stream = io.StringIO()
    streamHandler = logging.StreamHandler(log_stream)
    logger.addHandler(streamHandler)
    main(logger)
    messages = log_stream.getvalue().splitlines()
# FIN
    sys.exit(SUCCESS)
