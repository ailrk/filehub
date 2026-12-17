/* Observable containers */
export function createObservableCell(init, onChange) {
    let cell = init;
    return {
        get() {
            onChange(cell);
            return cell;
        },
        set(value) {
            cell = value;
            onChange(cell);
        },
        __brand: 'ObservableCell'
    };
}
