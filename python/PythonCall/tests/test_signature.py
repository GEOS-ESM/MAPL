"""pytest for MAPL_PythonCall.signature (no Fortran needed)."""

import pytest

from MAPL_PythonCall import ArgumentError, arg, mapl_function
from MAPL_PythonCall import dtypes
from MAPL_PythonCall.signature import ArgInfo, signature_of


@mapl_function(
    u=arg("f32", ("x", "y", "z")),
    dtdt=arg("f32", ("x", "y", "z"), intent="out"),
    ps=arg("f64", ("x", "y")),
    path=arg(str),
    n=arg(int),
)
def run(u, dtdt, ps, path, n, comm=None):
    pass


def good_infos(nz=72):
    return [
        ArgInfo("u", dtypes.REAL32, (360, 181, 72)),
        ArgInfo("dtdt", dtypes.REAL32, (360, 181, nz)),
        ArgInfo("ps", dtypes.REAL64, (360, 181)),
        ArgInfo("path", dtypes.STRING, ()),
        ArgInfo("n", dtypes.INT64, ()),
    ]


def test_function_is_unchanged():
    assert run.__name__ == "run"
    assert run(None, None, None, None, None) is None


def test_good_arguments_pass():
    signature_of(run).check("run", good_infos())


def test_intent():
    s = signature_of(run)
    assert not s.writable("u")
    assert s.writable("dtdt")


def test_missing_name():
    infos = good_infos()[:-1]
    with pytest.raises(ArgumentError, match="missing argument.*n"):
        signature_of(run).check("run", infos)


def test_undeclared_name():
    infos = good_infos() + [ArgInfo("extra", dtypes.REAL32, (1,))]
    with pytest.raises(ArgumentError, match="undeclared argument.*extra"):
        signature_of(run).check("run", infos)


def test_wrong_dtype():
    infos = good_infos()
    infos[0] = ArgInfo("u", dtypes.REAL64, (360, 181, 72))
    with pytest.raises(ArgumentError, match="u has dtype f64, expected f32"):
        signature_of(run).check("run", infos)


def test_scalar_accepts_either_kind():
    infos = good_infos()
    infos[4] = ArgInfo("n", dtypes.INT32, ())
    signature_of(run).check("run", infos)
    infos[4] = ArgInfo("n", dtypes.REAL64, ())
    with pytest.raises(ArgumentError, match="n has dtype f64, expected i32 or i64"):
        signature_of(run).check("run", infos)


def test_wrong_rank():
    infos = good_infos()
    infos[2] = ArgInfo("ps", dtypes.REAL64, (360, 181, 1))
    with pytest.raises(ArgumentError, match="ps has rank 3, expected 2"):
        signature_of(run).check("run", infos)


def test_inconsistent_size():
    with pytest.raises(ArgumentError, match=r"dtdt has shape \(360,181,71\), expected \(x,y,z\) = \(360,181,72\)"):
        signature_of(run).check("run", good_infos(nz=71))


def test_literal_size():
    @mapl_function(x=arg("i32", (3, "n")))
    def f(x):
        pass

    signature_of(f).check("f", [ArgInfo("x", dtypes.INT32, (3, 5))])
    with pytest.raises(ArgumentError, match=r"x has shape \(4,5\), expected \(3,n\) = \(3,5\)"):
        signature_of(f).check("f", [ArgInfo("x", dtypes.INT32, (4, 5))])


def test_check_is_cached():
    s = signature_of(run)
    infos = good_infos()
    s.check("run", infos)
    assert tuple(infos) in s._checked


def test_failed_check_is_not_cached():
    s = signature_of(run)
    infos = good_infos(nz=70)
    with pytest.raises(ArgumentError):
        s.check("run", infos)
    assert tuple(infos) not in s._checked


@pytest.mark.parametrize(
    "make",
    [
        lambda: arg("f16", ("x",)),
        lambda: arg(float, ("x",)),
        lambda: arg("f32", ("x",), intent="io"),
        lambda: arg(int, intent="out"),
        lambda: arg("f32", ("a", "b", "c", "d", "e")),
        lambda: arg("f32", (1.5,)),
        lambda: arg("str"),
    ],
)
def test_bad_declarations(make):
    with pytest.raises(ValueError):
        make()


def test_comm_cannot_be_declared():
    with pytest.raises(ValueError):
        mapl_function(comm=arg(int))


def test_declared_name_must_be_a_parameter():
    with pytest.raises(ValueError, match="not parameters"):
        @mapl_function(x=arg(int))
        def f(y):
            pass


def test_kwargs_function_accepts_any_declaration():
    @mapl_function(x=arg(int))
    def f(**kwargs):
        pass

    assert signature_of(f) is not None


def test_undeclared_function_has_no_signature():
    def f(x):
        pass

    assert signature_of(f) is None
