<p align="center">
  <img width="180" src="Res/chatgptfmx/154.png" alt="ChatGPT">
  <h1 align="center">ChatGPT</h1>
  <p align="center">ChatGPT Desktop Application (Windows, Mac, iOS, Android and Linux)</p>
</p>

![Preview](https://github.com/HemulGM/ChatGPT/blob/main/preview.png?raw=true)

### This is NOT a web page, this is a native application with its own interface!

## ⚒️ Builds

|Platform|Available||
|--------|---------|--|
|<p><img width="24" height="24" align="left" src="https://img.icons8.com/nolan/64/windows-10.png" alt="windows"> Windows 32 </p>|✔|[Download](https://github.com/HemulGM/ChatGPT/releases/latest)|
|<p><img width="24" height="24" align="left" src="https://img.icons8.com/nolan/64/windows-10.png" alt="windows"> Windows 64 </p>|✔|[Download](https://github.com/HemulGM/ChatGPT/releases/latest)|
|<p><img width="24" height="24" align="left" src="https://img.icons8.com/nolan/64/android-os.png" alt="android"> Android 32 </p>|✔|[Download](https://github.com/HemulGM/ChatGPT/releases/latest)|
|<p><img width="24" height="24" align="left" src="https://img.icons8.com/nolan/64/android-os.png" alt="android"> Android 64 </p>|✔|[Download](https://github.com/HemulGM/ChatGPT/releases/latest)|
|<p><img width="24" height="24" align="left" src="https://img.icons8.com/nolan/64/1A6DFF/C822FF/linux--v2.png" alt="linux"> Linux 64 </p>|✔|[Download](https://github.com/HemulGM/ChatGPT/releases/latest)|
|<p><img width="24" height="24" align="left" src="https://img.icons8.com/nolan/64/mac-logo.png" alt="mac"> MacOS arm64 </p>|✔|[Download](https://github.com/HemulGM/ChatGPT/releases/latest)|
|<p><img width="24" height="24" align="left" src="https://img.icons8.com/nolan/64/mac-logo.png" alt="mac"> MacOS Intel64 </p>|✔|[Download](https://github.com/HemulGM/ChatGPT/releases/latest)|
|<p><img width="24" height="24" align="left" src="https://img.icons8.com/nolan/64/ios-logo.png" alt="ios"> iOS </p>|❌| |

## ⚡ Features
- Access to gpt-3 and gpt-4
- Image generation with DALL-E
- Sound recognition and use of this context with GPT
- Separate settings for each chat
- SVG display
- Ability to edit chat
- All model settings
- Custom headers for third party APIs
- Send message as assistant, user or system
- Doesn't require a VPN (*Now required!*)
- GPT functions (external load from "funcs" folder)
- Syntax highlighting (pascal, python, json, sql, markdown)

## 🙌 List of planned features
- Display of mathematical formulas
- Support MarkDown
- Syntax highlighting for Linux
- Additional functions OpenAI (such as: text correction, customizing your model via Fine-tunes, quick commands)

## Dependencies

❗ Build requires Delphi 12 or newer

Skia - https://github.com/skia4delphi/skia4delphi

SVGImageList - https://github.com/EtheaDev/SVGIconImageList

Markdown4D is included as a Git submodule and renders chat messages in FMX.

### Local settings and plugins

On Windows, saved API credentials, the proxy password and custom HTTP headers are
protected with DPAPI for the current Windows account. Other platforms keep these
values in memory for the session. Existing plaintext credential fields are
removed when settings are saved.

To enable external functions, create a UTF-8 `plugins.txt` next to
`settings.json` in the application data folder. Put one trusted library's
absolute path on each line, then restart the app and enable functions in the
chat settings. The weather plugin reads its key from `OPENWEATHER_API_KEY`.
Automatic execution is limited to the weather function. Imported chats keep the
receiving chat's execution settings.


<hr>
<p align="center">
<img src="https://dtffvb2501i0o.cloudfront.net/images/logos/delphi-logo-128.webp" alt="Delphi">
</p>
<h5 align="center">
Made with :heart: on Delphi
</h5>
