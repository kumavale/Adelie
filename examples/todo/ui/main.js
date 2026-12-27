const { invoke } = window.adelie;

const form = document.querySelector("#form");
const title = document.querySelector("#title");
const error = document.querySelector("#error");
const list = document.querySelector("#todos");

// Calls a command of `main.ad`, and shows the list that it returns
async function update(command, args) {
    try {
        show(await invoke(command, args));
        error.textContent = "";
    } catch (e) {
        error.textContent = e.message;
    }
}

function show(todos) {
    list.replaceChildren(...todos.map((todo, index) => {
        const checkbox = document.createElement("input");
        checkbox.type = "checkbox";
        checkbox.checked = todo.is_done;
        checkbox.addEventListener("change", () => update("toggle", index));

        // `textContent` does not treat the text as HTML
        const label = document.createElement("label");
        const text = document.createElement("span");
        text.textContent = todo.title;
        label.append(checkbox, text);

        const remove = document.createElement("button");
        remove.textContent = "Remove";
        remove.addEventListener("click", () => update("remove", index));

        const item = document.createElement("li");
        item.append(label, remove);
        return item;
    }));
}

form.addEventListener("submit", async event => {
    event.preventDefault();
    await update("add", title.value);
    title.value = "";
    title.focus();
});

await update("load");
