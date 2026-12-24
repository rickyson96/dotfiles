"""React TypeScript + Tailwind CSS preset."""

def servers():
    return [
        ['typescript-language-server', '--stdio'],
        ['tailwindcss-language-server', '--stdio']
    ]
