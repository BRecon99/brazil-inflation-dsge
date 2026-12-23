"""Verify 10.1–10.5 from the repo root without overwriting tracked outputs."""
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import numpy as np
import pandas as pd

inputs = [
    "data/processed/mfhola_monetary_financing_1960_1980.csv",
    "data/processed/monetary_aggregates_monthly_1960_1980.csv",
    "data/processed/script013/monetary_policy_quarterly.csv",
    "data/raw/historical_domestic_debt/bcb_federal_assets.csv",
    "data/raw/historical_monetary_financing/10c_sources.csv",
    "data/raw/historical_monetary_financing/10d_annual.csv",
    "output/estimates/script08/rp5_annual.csv",
    "output/estimates/script09/federal_cash_effects.csv",
    "output/estimates/seigniorage_derived_measures.csv",
    "data/raw/historical_monetary_financing/10e_registered_fx.csv"
]
scripts = [
    "R/10a_price_bridge.py",
    "R/10b_fiscal_financing.py",
    "R/10c_monetary_counterparts.py",
    "R/10d_fx_liquidity.py",
    "R/10e_deposit_bridge.py"
]
results = [
    "output/estimates/script10/counterparts.csv",
    "output/estimates/script10/deposit_bridge.csv",
    "output/estimates/script10/deposit_cases.csv",
    "output/estimates/script10/fiscal_financing.csv",
    "output/estimates/script10/fx_liquidity.csv",
    "output/estimates/script10/offset_tests.csv",
    "output/estimates/script10/price_bridge.csv"
]

def main():
    if not __debug__:
        raise RuntimeError("Run without Python optimization to enable all checks")
    with tempfile.TemporaryDirectory() as tmp:
        work = Path(tmp)
        for path in inputs:
            target = work / path
            target.parent.mkdir(parents=True, exist_ok=True)
            shutil.copyfile(path, target)
        for script in scripts:
            subprocess.run([sys.executable, str(Path(script).resolve())],
                           cwd=work, check=True, stdout=subprocess.DEVNULL)
            print("PASS", script)
        generated = sorted(str(p.relative_to(work).as_posix())
                           for p in (work/'output/estimates/script10').glob('*.csv'))
        assert generated == sorted(results)
        for path in results:
            expected = pd.read_csv(path)
            actual = pd.read_csv(work / path)
            pd.testing.assert_frame_equal(actual, expected, check_exact=False,
                                          rtol=1e-9, atol=1e-9)
            print("PASS", path, len(actual))

    a = pd.read_csv(inputs[0], index_col='year')
    y = a.loc[1960:1972, 'real_gdp']
    assert y.index.tolist() == list(range(1960, 1973))
    gamma = np.exp(np.polyfit(np.arange(len(y)), np.log(y), 1)[0]/4)
    m = a.loc[1968:1972]
    mbar = 4*(m.mfhola_monetary_base_r_million/(m.price_index_eop*m.real_gdp)).mean()
    reg = pd.read_csv('docs/parameter_registry.csv').set_index('dynare_name')
    params = pd.read_csv('output/estimates/money_parameters.csv').set_index('dynare_name')
    for name, value in [('mbar', mbar), ('GammaY_ss', gamma)]:
        assert reg.index.tolist().count(name) == params.index.tolist().count(name) == 1
        np.testing.assert_allclose([reg.at[name,'research_value'], params.at[name,'estimate']],
                                   value, rtol=1e-10, atol=0)
        print('PASS', name, value)
    print('PASS Script 10 research audit. Structural selection remains open.')

if __name__ == '__main__':
    main()
