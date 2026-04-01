import pandas as pd


def dataframe_from_dict(data: dict) -> pd.DataFrame:
    """Create a DataFrame from a dictionary with tuple keys and Series values.

    Args:
        data: Dictionary where keys are tuples of strings and values are
              pandas Series sharing the same index.

    Returns:
        DataFrame with columns derived from tuple elements plus Series values,
        indexed by the Series index.

    Example:
        >>> idx = pd.Index([2020, 2021, 2022], name="year")
        >>> data = {
        ...     ("US", "revenue"): pd.Series([100, 200, 300], index=idx),
        ...     ("UK", "revenue"): pd.Series([50, 80, 120], index=idx),
        ... }
        >>> df = dataframe_from_dict(data)
        >>> print(df)
              US_revenue  UK_revenue
        year
        2020         100          50
        2021         200          80
        2022         300         120
    """
    if not data:
        return pd.DataFrame()

    columns = []
    series_list = []

    for key, series in data.items():
        col_name = "_".join(key)
        columns.append(col_name)
        series_list.append(series.rename(col_name))

    return pd.concat(series_list, axis=1)
